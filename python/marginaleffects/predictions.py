from dataclasses import replace

import numpy as np
import polars as pl

from .classes import MarginaleffectsResult
from .docstrings import doc
from .inference import attach_standard_errors
from .planning.build import EvaluationGrid, build_plan
from .planning.offset import (
    check_offset_request,
    grid_offsets,
    offset_columns,
    pop_offset_request,
    warn_fixed_offset,
)
from .sanitize import handle_deprecated_hypotheses_argument
from .sanitize.utils import get_offset_type, get_type_dictionary
from .sanitize.variables import check_focal_variables
from .utils import call_avg, finalize_result, prepare_base_inputs

_ROW = "marginaleffects__row"


def _fivenum(x):
    """Tukey's five numbers, as in R's `fivenum()`."""
    x = np.sort(np.asarray(x, dtype=float))
    n = len(x)
    hinge = ((n + 3) // 2) / 2
    depth = np.array([1, hinge, (n + 1) / 2, n + 1 - hinge, n])
    lower, upper = np.floor(depth).astype(int), np.ceil(depth).astype(int)
    return (x[lower - 1] + x[upper - 1]) / 2


_NUMERIC_SHORTCUTS = {
    "iqr": lambda x: np.percentile(x, [25, 75]),
    "minmax": lambda x: [x.min(), x.max()],
    "sd": lambda x: [x.mean() - x.std() / 2, x.mean() + x.std() / 2],
    "2sd": lambda x: [x.mean() - x.std(), x.mean() + x.std()],
    "threenum": lambda x: [x.mean() - x.std(), x.mean(), x.mean() + x.std()],
    "fivenum": _fivenum,
}


def _focal_values(model, modeldata, variable, spec):
    """Values assigned to one of the ``variables``, as a list or series.

    Defaults and shortcuts summarize the model data, not ``newdata``, so that the
    grid does not depend on the rows over which predictions are averaged.
    """
    if variable not in modeldata.columns:
        raise ValueError(f"There is no `{variable}` variable in the model data.")
    observed = modeldata[variable].drop_nulls()
    # Model adapters are not required to classify their variables.
    if hasattr(model, "get_variable_type"):
        vartype = model.get_variable_type(variable)
        if not isinstance(vartype, str):
            # Only in `newdata`: a column named by `offset` or `exposure`.
            vartype = get_offset_type(modeldata, variable)
    else:
        vartype = get_type_dictionary(None, modeldata.select(variable))[variable]
    if callable(spec):
        spec = spec(observed)
    elif spec is None and vartype == "binary":
        spec = [0, 1]
    elif spec is None:
        spec = observed.unique()
        if vartype in ("numeric", "integer") and len(spec) > 5:
            spec = "fivenum"

    if isinstance(spec, str) and observed.dtype.is_numeric():
        if spec not in _NUMERIC_SHORTCUTS:
            raise ValueError(
                f"`{variable}` is a numeric variable. The shortcuts supported by the "
                f"`variables` argument are: {', '.join(_NUMERIC_SHORTCUTS)}."
            )
        spec = _NUMERIC_SHORTCUTS[spec](observed)
    if isinstance(spec, str) or not isinstance(
        spec, (list, tuple, range, np.ndarray, pl.Series)
    ):
        spec = [spec]
    if vartype == "binary" and not all(x in (0, 1) for x in spec):
        raise ValueError(
            f"The `{variable}` variable is binary. The corresponding entry in the "
            "`variables` argument must be 0 or 1."
        )
    spec = pl.Series(variable, list(spec)) if not isinstance(spec, pl.Series) else spec

    if observed.dtype in (pl.String, pl.Categorical, pl.Enum):
        levels = observed.cast(pl.String).unique().to_list()
        if isinstance(observed.dtype, pl.Enum):
            levels += observed.dtype.categories.to_list()
        unknown = [str(x) for x in spec if str(x) not in levels]
        if unknown:
            raise ValueError(
                f"These values of the `{variable}` variable are not in the model data: "
                f"{', '.join(unknown)}. Shortcuts such as 'pairwise' are only supported "
                "by the `variables` argument of `comparisons()`."
            )
        spec = spec.cast(observed.dtype)
    return spec


def _focal_variables(variables) -> dict:
    """Normalize ``variables`` to a dictionary of names and requested values."""
    if not variables:
        return {}
    if isinstance(variables, str):
        return {variables: None}
    if isinstance(variables, (list, tuple)):
        if not all(isinstance(v, str) for v in variables):
            raise TypeError("All entries in the `variables` list must be strings.")
        return dict.fromkeys(variables)
    if isinstance(variables, dict):
        return variables
    raise TypeError("`variables` must be a string, a list of strings, or a dictionary.")


def _prepare_newdata(model, newdata, modeldata, variables, offset_columns=()):
    """Assign values to the focal ``variables``, repeating each row."""
    variables = _focal_variables(variables)
    if not variables:
        return newdata

    origin = newdata.origin
    supplied = newdata
    newdata = newdata.with_columns(pl.Series(_ROW, np.arange(newdata.height)))
    if "rowidcf" not in newdata.columns:
        newdata = newdata.with_columns(pl.col(_ROW).alias("rowidcf"))

    for variable, spec in variables.items():
        source = modeldata
        if variable in offset_columns and variable not in modeldata.columns:
            source = supplied
        values = _focal_values(model, source, variable, spec).alias(variable)
        newdata = newdata.drop(variable, strict=False)
        newdata = newdata.join(values.to_frame(), how="cross")
    newdata = newdata.sort(list(variables), maintain_order=True)

    rows = newdata[_ROW].to_numpy()
    newdata = newdata.drop(_ROW)
    newdata.datagrid_explicit = list(variables)
    newdata.origin = replace(origin, rows=origin.rows[rows])
    return newdata


@doc("""
# `predictions()`

`predictions()` and `avg_predictions()` predict outcomes using a fitted model on a specified scale for given combinations of values of predictor variables, such as their observed values, means, or factor levels (reference grid).

- `predictions()`: unit-level (conditional) estimates.
- `avg_predictions()`: average (marginal) estimates.

See the package website and vignette for examples:

- https://marginaleffects.com/chapters/predictions.html
- https://marginaleffects.com

## Parameters

{param_model}

{param_variables_prediction}

{param_newdata_prediction}

{param_by}

{param_transform}

{param_hypothesis}

{param_wts}

{param_vcov}

{param_equivalence}

{param_conf_level}

{param_eps_vcov}

{param_offset}

{returns}

## Examples
```py
from marginaleffects import *

import statsmodels.api as sm
import statsmodels.formula.api as smf
data = get_dataset("thornton")

mod = smf.ols("outcome ~ incentive + distance", data).fit()

predictions(mod)

avg_predictions(mod)

predictions(mod, by = "village")

avg_predictions(mod, by = "village")

avg_predictions(mod, variables = "incentive")

avg_predictions(mod, variables = {{"distance": [1, 2]}})

predictions(mod, hypothesis = 3)

avg_predictions(mod, hypothesis = 3)
```

## Details
{details_tost}

{details_order_of_operations}""")
def predictions(
    model,
    variables=None,
    conf_level=0.95,
    vcov=True,
    by=False,
    newdata=None,
    hypothesis=None,
    equivalence=None,
    transform=None,
    wts=None,
    eps_vcov=None,
    **kwargs,
) -> MarginaleffectsResult:
    hypothesis = handle_deprecated_hypotheses_argument(hypothesis, kwargs, stacklevel=2)
    request = pop_offset_request(kwargs)
    if kwargs:
        unexpected = ", ".join(sorted(kwargs.keys()))
        raise TypeError(
            f"predictions() got unexpected keyword argument(s): {unexpected}"
        )
    (
        model,
        by,
        V,
        newdata,
        hypothesis_null,
        modeldata,
    ) = prepare_base_inputs(
        model=model,
        vcov=vcov,
        by=by,
        newdata=newdata,
        wts=wts,
        hypothesis=hypothesis,
        offset_columns=offset_columns(request),
    )

    check_offset_request(model, request, "predictions")
    focal = list(_focal_variables(variables))
    if getattr(model, "fitted_offsets", None):
        # A variable outside the formula may be the source of the offset, which
        # does not follow it.
        check_focal_variables(focal, model, newdata, offset_columns(request))
    warn_fixed_offset(model, focal, newdata.origin, request)
    newdata = _prepare_newdata(
        model, newdata, modeldata, variables, offset_columns(request)
    )
    offsets = grid_offsets(model, {"pred": newdata}, newdata.origin, request)
    out, plan, by = build_plan(
        model,
        EvaluationGrid(
            inputs={"pred": model.get_exog(newdata)}, data=newdata, offsets=offsets
        ),
        by=by,
        wts=wts,
        hypothesis=hypothesis,
        newdata=newdata,
    )

    out, inference = attach_standard_errors(
        out, plan=plan, model=model, V=V, newdata=newdata, eps_vcov=eps_vcov
    )

    return finalize_result(
        out,
        model=model,
        by=by,
        transform=transform,
        equivalence=equivalence,
        newdata=newdata,
        conf_level=conf_level,
        inference=inference,
        rowid_name=plan.rowid_name,
        hypothesis_null=hypothesis_null,
    )


def avg_predictions(
    model,
    variables=None,
    conf_level=0.95,
    vcov=True,
    by=True,
    newdata=None,
    hypothesis=None,
    equivalence=None,
    transform=None,
    wts=None,
    **kwargs,
) -> MarginaleffectsResult:
    # One average per value of the focal variables, unless `by` says otherwise.
    if by is True and variables:
        by = list(_focal_variables(variables))
    return call_avg(
        predictions,
        model=model,
        newdata=newdata,
        variables=variables,
        conf_level=conf_level,
        vcov=vcov,
        by=by,
        hypothesis=hypothesis,
        equivalence=equivalence,
        transform=transform,
        wts=wts,
        **kwargs,
    )


avg_predictions.__doc__ = predictions.__doc__
