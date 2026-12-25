from __future__ import annotations

from dataclasses import dataclass

import numpy as np
import polars as pl

from ..formula import listwise_deletion
from .reserved import drop_stale_outputs, restore_rowid

_POSITION = "marginaleffects__position"


@dataclass(frozen=True)
class RowOrigin:
    """Where the rows of an evaluated grid come from.

    Rows are identified by position, never by a column of the data. ``data``
    holds the rows supplied by the user and ``positions`` their place in the
    original ``newdata``. ``rows`` is the row of ``data`` behind each row of the
    grid, which repeats them when `predictions(variables=...)` assigns values.
    A counterfactual grid also records the data which it copies, and the columns
    which it overwrites. ``observed`` marks the model data itself, whose
    positions need no verification, and ``unidentified`` columns which cannot
    show that a row belongs to the model data.
    """

    data: pl.DataFrame
    positions: np.ndarray
    rows: np.ndarray
    overwritten: tuple[str, ...] = ()
    counterfactual_source: pl.DataFrame | None = None
    observed: bool = False
    unidentified: tuple[str, ...] = ()


def _is_renumbered(newdata) -> bool:
    """Are the rows of a pandas data frame numbered from zero?

    `ingest()` converts the index to a column. In a subset, such numbers usually
    come from `reset_index()`, and not from the rows of the original data.
    """
    index = getattr(newdata, "index", None)
    if index is None or not hasattr(index, "names"):
        return False
    return list(index.names) == [None] and np.array_equal(index, np.arange(len(index)))


def _uses_rowid(model, by, wts) -> bool:
    if wts == "rowid" or (isinstance(by, list) and "rowid" in by):
        return True
    predictors = model.find_predictors()
    return predictors is not None and "rowid" in predictors


def sanitize_newdata(model, newdata, wts, by=None, offset_columns=()):
    # Local imports keep data construction out of the sanitization module graph.
    from ..classes import MarginaleffectsResult
    from ..datagrid import datagrid
    from ..utils import ingest, upcast

    modeldata = model.get_modeldata()

    rowid_name = None
    if isinstance(newdata, MarginaleffectsResult):
        rowid_name = newdata._meta.rowid_name
        newdata = newdata.to_polars()
    observed = newdata is None
    unidentified = ()
    if newdata is None:
        out = modeldata
        newdata = modeldata

    if isinstance(newdata, pl.DataFrame):
        predictors = model.find_predictors()
        # sklearn without known predictor names
        if predictors is not None:
            predictors = newdata.select(predictors)
            any_missing = any(predictors.select(pl.all().is_null().any()).row(0))
            if any_missing:
                raise ValueError(
                    "Please supply a data frame with no missing value to the `newdata` argument."
                )

    # if newdata is a string, then we need to treat `by` as unique entries.
    args = {"model": model}
    if isinstance(by, list) and len(by) > 0:
        for col in by:
            if isinstance(col, str) and col in modeldata.columns:
                args[col] = modeldata[col].unique()

    if isinstance(newdata, str) and newdata == "mean":
        out = datagrid(**args)

    elif isinstance(newdata, str) and newdata == "median":
        args["FUN_numeric"] = lambda x: x.median()
        args["newdata"] = modeldata
        out = datagrid(**args)

    elif isinstance(newdata, str) and newdata == "balanced":
        args["FUN_other"] = lambda x: np.unique(x)
        args["grid_type"] = "balanced"
        newdata_columns = model.find_variables()
        # Columns named by `offset` and `exposure` are often not in the formula.
        extra = [*offset_columns, *getattr(model, "get_offset_columns", tuple)()]
        extra = [x for x in extra if x in modeldata.columns]
        newdata_columns = np.unique([*newdata_columns, *extra])
        args["newdata"] = modeldata.select(newdata_columns)
        out = datagrid(**args)

    else:
        out = ingest(newdata)
        if _is_renumbered(newdata) and out.height != modeldata.height:
            # The index becomes `index`, or `level_0` next to a column `index`.
            unidentified = tuple(x for x in out.columns if x not in newdata.columns)
        out = restore_rowid(out, rowid_name, used=_uses_rowid(model, by, wts))

    out = drop_stale_outputs(out, modeldata)
    out = out.with_columns(pl.Series(_POSITION, np.arange(out.height)))

    # user-supplied newdata may include missing values
    if model is not None and isinstance(out, pl.DataFrame):
        out = listwise_deletion(model.get_formula(), out)

    if isinstance(by, list) and len(by) > 0:
        by = [x for x in by if x in out.columns]
        if len(by) > 0:
            out = out.sort(by, maintain_order=True)

    positions = out[_POSITION].to_numpy()
    out = out.drop(_POSITION)

    if wts is not None and (not isinstance(wts, str) or wts not in out.columns):
        raise ValueError(f"`newdata` does not have a column named '{wts}'.")

    if any(isinstance(out[x], pl.Categorical) for x in out.columns):
        raise ValueError("Categorical type columns are not supported in `newdata`.")

    # ensure all enum levels are in modeldata
    for c in out.columns:
        if c in modeldata.columns and modeldata[c].dtype in [pl.Categorical, pl.Enum]:
            try:
                cat_modeldata = modeldata[c].unique()
                cat_out = out[c].unique()
                cat_out = [x for x in cat_out if x not in cat_modeldata]
                if len(cat_out) > 0:
                    raise ValueError(
                        f"Column `{c}` in `newdata` has levels not in the model data: {', '.join(cat_out)}"
                    )
            except pl.exceptions.InvalidOperationError:
                # Skip validation for columns that don't support unique() operation
                continue

    out = upcast(out, modeldata)

    explicit = getattr(newdata, "datagrid_explicit", None)
    if explicit is not None:
        out.datagrid_explicit = explicit
    out.origin = RowOrigin(
        data=out,
        positions=positions,
        rows=np.arange(out.height),
        overwritten=tuple(explicit or ()),
        counterfactual_source=getattr(newdata, "counterfactual_source", None),
        observed=observed,
        unidentified=unidentified,
    )
    return out
