"""Compile a sanitized request into an estimation plan.

Predictions and comparisons share every step: evaluate the model on each grid,
map predictions to the rows of the data, group them, aggregate, and compile the
hypothesis. Comparisons add one stage, between predictions and aggregation.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Any

import numpy as np
import polars as pl

from ..by import aggregate_rows, attach_by_labels, group_rows, sort_groups
from ..comparison_registry import COMPARISONS, check_comparison_domain
from ..hypothesis_compile import hypothesis_compile
from ..sanitize.by import by_frame_keys, by_is_frame, by_maps_predictors
from ..sanitize.reserved import rowid_display_name
from .core import (
    CompGroup,
    EstimationPlan,
    apply_plan_aggregation,
    compile_agg_blocks,
    evaluate_comparison,
    prediction_layout,
)
from .offset import offset_kwargs

__all__ = ["Comparison", "EvaluationGrid", "build_plan"]


@dataclass(frozen=True)
class Comparison:
    """The comparison applied to one intervention.

    ``fun_key`` names a built-in comparison and ``fun`` is a user function; only
    one is used. ``x`` is the variable passed to elasticities, if any.
    """

    fun: Any
    fun_key: str | None
    eps: float | None = None
    x: str | None = None


@dataclass(frozen=True)
class EvaluationGrid:
    """Designs at which the model is evaluated, with the data behind them.

    ``data`` holds one row per row of each design. ``rows`` is the position of
    each of them in the evaluated ``newdata`` (``None`` when they coincide).
    ``labels`` names the columns which identify interventions, such as ``term``
    and ``contrast``, and ``comparisons`` the comparison of each intervention,
    in blocks of equal size. ``offsets`` holds the offset of each row of each
    design, for models which take one when predicting.
    """

    inputs: dict[str, Any]
    data: pl.DataFrame
    rows: np.ndarray | None = None
    labels: tuple[str, ...] = ()
    comparisons: tuple[Comparison, ...] = ()
    offsets: dict[str, np.ndarray] | None = None


_DISPLAY = {"hi": "predicted_hi", "lo": "predicted_lo", "or": "predicted"}


def _predict_grids(model, inputs, height, offsets=None):
    """Predict on every grid, and check that they share one row layout."""
    coefs = np.asarray(model.get_coef())
    layout, values = None, {}
    for name, design in inputs.items():
        # Formula engines drop rows which they cannot evaluate. The remaining
        # predictions would be attributed to the wrong rows of the data.
        if design.shape[0] != height:
            raise ValueError(
                f"The model could evaluate only {design.shape[0]} of the {height} "
                "rows of data needed to compute the estimates. This can happen when a "
                "variable is outside the domain of a function in the model formula, "
                "such as the square root of a negative number. Please remove these "
                "rows from `newdata`, or change the values of `variables`."
            )
        out = model.get_predict(
            params=coefs, newdata=design, **offset_kwargs(offsets, name)
        )
        if layout is None:
            layout = prediction_layout(out, design.shape[0])
        else:
            layout.check(out)
        # The displayed estimates keep the precision of the model's backend.
        value = out["estimate"].to_numpy().reshape(-1)
        values[name] = value if layout.align is None else value[layout.align]
    return layout, values


def _prediction_table(grid, layout, values):
    """One row per prediction: its data, outcome level, and baseline values."""
    rows = layout.rows
    whole = rows.size == grid.data.height and np.array_equal(rows, np.arange(rows.size))
    data = grid.data if whole else grid.data[rows]
    engine = []
    if layout.group is not None:
        engine.append(layout.group.alias("group"))
    if "pred" in values:
        engine.append(pl.Series("estimate", values["pred"]))
    else:
        engine.extend(
            pl.Series(_DISPLAY[k], values[k]) for k in ("or", "lo", "hi") if k in values
        )
    names = [x.name for x in engine]
    keep = [x for x in data.columns if x not in names]
    return pl.DataFrame(engine).hstack(data.select(keep))


def _grouping_keys(by, table, labels):
    """Columns which define the groups: outcome levels, interventions, `by`."""
    keys = [x for x in ("group", *labels) if x in table.columns]
    if by_is_frame(by):
        if not labels:
            return ["by"]
        # A label replaces the columns which it maps.
        mapped = by_frame_keys(by)
        keys = [x for x in keys if x not in mapped or x == "term"] + ["by"]
    elif isinstance(by, (list, tuple)):
        missing = [x for x in by if x not in table.columns and x != "group"]
        if missing:
            raise ValueError(
                "These `by` columns are not available in `newdata` or in the "
                f"estimates: {', '.join(missing)}."
            )
        keys = keys + [x for x in by if x in table.columns]
    return list(dict.fromkeys(keys))


def _validate_comparison(value, n, custom):
    if custom and (value.size not in (1, n) or np.isnan(value).any()):
        raise ValueError(
            "The function supplied to the `comparison` argument must accept two "
            f"vectors of predictions of length {n}, and return a single numeric "
            f"value or a vector of length {n}, with no missing value."
        )


def _grid_weights(grid, rows, wts):
    if wts is None:
        return None
    return grid.data[wts].gather(rows).cast(pl.Float64).to_numpy()


def _record_comparisons(table, keys, grid, rows, values, blocks, aggregated, wts):
    """Evaluate each comparison once, and record the rows which it reads.

    ``blocks`` is the intervention of each row of ``table``, and ``rows`` its
    position in the grid. Weights and values of the focal variable come from the
    grid, because the columns of predictions can hide theirs in ``table``.
    """
    # Both operands decide missingness: a finite `lo` with a missing `hi` is as
    # uncomputable as the reverse.
    missing = np.isnan(values["hi"].astype(float)) | np.isnan(
        values["lo"].astype(float)
    )
    available = np.flatnonzero(~missing)
    if available.size == 0:
        raise ValueError(
            "All the comparisons are missing. This can happen when the model cannot "
            "compute predictions for the counterfactual data."
        )
    if available.size < table.height:
        labels, members = group_rows(table[available], keys)
        members = [available[r] for r in members]
    else:
        labels, members = group_rows(table, keys)

    weights = _grid_weights(grid, rows, wts)
    hi, lo, y = (np.asarray(values[k], dtype=float) for k in ("hi", "lo", "or"))
    groups, estimates = [], []
    start = 0
    for idx in members:
        spec = grid.comparisons[blocks[idx[0]]]
        builtin = COMPARISONS.get(spec.fun_key)
        reads_x = spec.x is not None and (builtin is None or builtin.uses_x)
        group = CompGroup(
            idx=idx,
            out_idx=np.empty(0, dtype=int),
            scalar=False,
            fun=spec.fun,
            fun_key=spec.fun_key,
            x=grid.data[spec.x].gather(rows[idx]).to_numpy() if reads_x else None,
            w=None if weights is None else weights[idx],
            uses_y=(
                builtin.uses_y
                if builtin is not None
                else bool(getattr(spec.fun, "_marginaleffects_uses_y", True))
            ),
            eps=spec.eps,
        )
        h, lw, yi = hi[idx], lo[idx], y[idx]
        if builtin is not None:
            check_comparison_domain(spec.fun_key, h, lw, yi, group.w)
        value = evaluate_comparison(group, h, lw, yi if group.uses_y else None)
        _validate_comparison(value, idx.size, custom=builtin is None)
        # A single value for a single row is a unit-level estimate, unless the
        # call asked for averages.
        group.scalar = value.size == 1 and (
            aggregated or idx.size > 1 or (builtin is not None and builtin.averaged)
        )
        group.out_idx = np.arange(start, start + value.size)
        start += value.size
        groups.append(group)
        estimates.append(value)
    return labels, groups, np.concatenate(estimates)


def _aggregate_comparisons(groups, estimate, members):
    """Average comparisons, recording which of them feed each output row.

    ``members`` holds the positions in ``groups`` behind each output row.
    """
    if len(members) == len(groups) and all(len(g.out_idx) == 1 for g in groups):
        return None, estimate
    n = estimate.size
    weighted = any(group.w is not None for group in groups)
    weights = np.ones(n) if weighted else None
    if weighted:
        for group in groups:
            if group.w is not None:
                weights[group.out_idx] = group.w.sum() if group.scalar else group.w
    agg = compile_agg_blocks(
        aggregate_rows(
            [np.concatenate([groups[i].out_idx for i in idx]) for idx in members],
            weights,
        )
    )
    return agg, apply_plan_aggregation(agg, estimate)


def _label_estimates(labels, estimate):
    estimate = pl.Series("estimate", estimate)
    # A grand mean has no label.
    return labels.with_columns(estimate) if labels.width else estimate.to_frame()


def _display_rowid(table, rows, name):
    """Identify unit-level estimates by their position in `newdata`.

    An input column called `rowid` is ordinary data: it is displayed under
    another ``name``, and never identifies a row.
    """
    if name is not None:
        table = table.rename({"rowid": name})
    return table.insert_column(0, pl.Series("rowid", rows, dtype=pl.Int32))


def build_plan(model, grid: EvaluationGrid, *, by, wts, hypothesis, newdata=None):
    """Compute estimates and the plan which replays them.

    Returns ``(estimates, plan, by)``, where ``by`` holds the names of the
    columns which label the groups.
    """
    comparing = "hi" in grid.inputs
    layout, values = _predict_grids(model, grid.inputs, grid.data.height, grid.offsets)
    table = _prediction_table(grid, layout, values)
    rows = layout.rows
    blocks = None
    if comparing:
        blocks = rows // (grid.data.height // len(grid.comparisons))
    align = layout.align

    if by_is_frame(by):
        table, keep = attach_by_labels(table, by)
        if not keep.all():
            keep = np.flatnonzero(keep.to_numpy())
            table, rows = table[keep], rows[keep]
            blocks = None if blocks is None else blocks[keep]
            values = {k: v[keep] for k, v in values.items()}
            align = keep if align is None else align[keep]

    aggregated = by is not False and by is not None
    keys = _grouping_keys(by, table, grid.labels)
    groups = agg = unit_rows = None
    if comparing:
        # Contrasts which share a label are compared separately, then averaged.
        cells = keys
        if by_is_frame(by) and not by_maps_predictors(by, newdata.columns):
            engine = [x for x in ("group", *grid.labels) if x in table.columns]
            cells = list(dict.fromkeys([*engine, *keys]))
        labels, groups, estimate = _record_comparisons(
            table, cells, grid, rows, values, blocks, aggregated, wts
        )
        if not aggregated and not any(group.scalar for group in groups):
            unit_rows = np.concatenate([group.idx for group in groups])
            out = table[unit_rows].with_columns(pl.Series("estimate", estimate))
        else:
            members = [np.array([i]) for i in range(len(groups))]
            if cells != keys:
                labels, members = group_rows(labels, keys)
            agg, estimate = _aggregate_comparisons(groups, estimate, members)
            out = _label_estimates(labels, estimate)
    elif aggregated:
        labels, members = sort_groups(*group_rows(table, keys))
        weights = _grid_weights(grid, rows, wts)
        agg = compile_agg_blocks(aggregate_rows(members, weights))
        estimate = apply_plan_aggregation(agg, values["pred"])
        out = _label_estimates(labels, estimate)
    else:
        unit_rows = np.arange(table.height)
        out = table

    # The label table has done its work; downstream only sees its labels.
    by = ["by"] if by_is_frame(by) else by
    # A function supplied to `hypothesis` receives no generated identifier.
    tested, hyp = hypothesis_compile(out, hypothesis=hypothesis, by=by, newdata=newdata)
    rowid_name = None
    if hyp is None and unit_rows is not None:
        evaluated = rows if grid.rows is None else grid.rows[rows]
        if "rowid" in tested.columns:
            rowid_name = rowid_display_name(tested.columns)
        tested = _display_rowid(tested, evaluated[unit_rows], rowid_name)

    inputs = dict(grid.inputs)
    offsets = None if grid.offsets is None else dict(grid.offsets)
    if comparing and not any(group.uses_y for group in groups):
        # Only displayed: no comparison reads the reference prediction.
        inputs.pop("or")
        if offsets is not None:
            offsets.pop("or")
    plan = EstimationPlan(
        inputs=inputs,
        n_pred=layout.n_pred,
        n_out=tested.height,
        groups=groups,
        align=align,
        agg=agg,
        hyp=hyp,
        layout=layout,
        baseline={k: np.asarray(v, dtype=float) for k, v in values.items()},
        source_rows=rows if grid.rows is None else grid.rows[rows],
        rowid_name=rowid_name,
        offsets=offsets,
    )
    return tested, plan, by
