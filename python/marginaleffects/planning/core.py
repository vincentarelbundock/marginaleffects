"""One estimation plan for predictions and comparisons.

Every estimand is the same pipeline:

    coefficients -> predictions -> comparison -> aggregation -> hypothesis

A plan records that pipeline once, on the fitted coefficients. Point estimates,
numerical derivatives, exact derivatives, and unconditional variance all read
the same record, so they cannot drift apart. Predictions are the special case
with a single grid and no comparison stage.
"""

from __future__ import annotations

from collections.abc import Callable
from dataclasses import dataclass
from typing import Any

import numpy as np
import polars as pl

from ..comparison_registry import comparison_value

__all__ = [
    "AggBlock",
    "AggGroup",
    "AggPlan",
    "CompGroup",
    "EstimationPlan",
    "Hyp",
    "PredictionLayout",
    "Stages",
    "apply_plan_aggregation",
    "compile_agg_blocks",
    "evaluate_comparison",
    "plan_apply",
    "plan_predict",
    "plan_replay",
    "plan_values_allclose",
    "prediction_layout",
]


@dataclass
class AggGroup:
    """One aggregate row: the source rows it averages, and their weights."""

    idx: np.ndarray
    w: np.ndarray | None


@dataclass(frozen=True)
class AggBlock:
    """Equal-length aggregate rows stacked column-wise for vectorized replay.

    `idx` and `w` are (group_length, n_groups) matrices, so a whole block is
    reduced with one column-wise sum instead of a Python loop per group.
    """

    cols: np.ndarray
    idx: np.ndarray
    w: np.ndarray | None


@dataclass(frozen=True)
class AggPlan:
    """Recorded aggregation stage: which source rows feed which output row."""

    blocks: tuple[AggBlock, ...]
    n: int
    weighted: bool


def compile_agg_blocks(groups) -> AggPlan | None:
    """Stack equal-length aggregate rows so replay avoids ragged padding."""
    if groups is None:
        return None
    if isinstance(groups, AggPlan):
        return groups
    groups = list(groups)
    if not groups:
        return None

    weighted = any(group.w is not None for group in groups)
    lengths = np.asarray([np.asarray(group.idx).size for group in groups])

    def make_block(cols):
        length = int(lengths[cols[0]])
        idx = np.stack(
            [np.asarray(groups[col].idx, dtype=int).reshape(-1) for col in cols],
            axis=1,
        )
        w = None
        if weighted:
            w = np.stack(
                [
                    (
                        np.ones(length, dtype=float)
                        if groups[col].w is None
                        else np.asarray(groups[col].w, dtype=float).reshape(-1)
                    )
                    for col in cols
                ],
                axis=1,
            )
        return AggBlock(cols=np.asarray(cols, dtype=int), idx=idx, w=w)

    order = np.arange(len(groups))
    if np.unique(lengths).size == 1:
        blocks = (make_block(order),)
    else:
        blocks = tuple(
            make_block(order[lengths == length]) for length in np.unique(lengths)
        )
    return AggPlan(blocks=blocks, n=len(groups), weighted=weighted)


def apply_plan_aggregation(agg, est) -> np.ndarray:
    """Replay a recorded aggregation stage on a vector of estimates.

    Missing-value handling mirrors the R implementation: an unweighted mean
    drops missing entries, a weighted mean zeroes both the estimate and its
    weight wherever the estimate is missing, and a missing weight propagates
    to the aggregate rather than silently dropping the row it belongs to.
    """
    agg = compile_agg_blocks(agg)
    if agg is None:
        return _as_float_array(est)

    est = _as_float_array(est)
    out = np.empty(agg.n, dtype=float)
    for block in agg.blocks:
        e = est[block.idx]
        if agg.weighted:
            w = np.array(block.w, dtype=float)
            missing = np.isnan(e)
            e = np.where(missing, 0.0, e)
            w = np.where(missing, 0.0, w)
            # 0 * Inf is NaN, so a zero weight must blank the estimate it
            # multiplies rather than poisoning the whole group.
            e = np.where(~np.isnan(w) & (w == 0), 0.0, e)
            with np.errstate(invalid="ignore", divide="ignore"):
                out[block.cols] = (e * w).sum(axis=0) / w.sum(axis=0)
        else:
            keep = ~np.isnan(e)
            counts = keep.sum(axis=0)
            totals = np.where(keep, e, 0.0).sum(axis=0)
            out[block.cols] = np.divide(
                totals,
                counts,
                out=np.full(counts.shape, np.nan, dtype=float),
                where=counts > 0,
            )
    return out


class Hyp:
    """A compiled hypothesis stage: a map of the estimates, and its derivative.

    ``kind="matrix"`` marks an affine map, ``estimate @ H + offset``. Its
    derivative is ``H`` alone, so a large constant ("b1 + 1e8 = 0") can never
    cancel a numerical probe step. ``pullback(J)`` applies that derivative to a
    matrix of Jacobian rows without forming ``H``, which would be dense for
    contrasts such as deviations from the mean.
    """

    def __init__(self, kind, apply, H=None, offset=0.0, pullback=None, n=None):
        self.kind = kind
        self.apply = apply
        self.offset = offset
        self._H = None if H is None else np.asarray(H, dtype=float)
        self._pullback = pullback
        self._n = n

    @property
    def H(self) -> np.ndarray | None:
        if self._H is None and self._pullback is not None:
            self._H = np.asarray(self._pullback(np.eye(self._n)), dtype=float).T
        return self._H

    @property
    def exact(self) -> bool:
        return self.kind == "matrix"

    def pullback(self, J) -> np.ndarray | None:
        """Derivative of the hypothesis applied to ``J``, else ``None``."""
        if not self.exact:
            return None
        if self._pullback is not None:
            return np.asarray(self._pullback(J), dtype=float)
        if self._H is None or self._H.ndim != 2 or self._H.shape[0] != J.shape[0]:
            return None
        return self._H.T @ J


@dataclass(frozen=True)
class Stages:
    """Estimates before and after the hypothesis stage."""

    pre: np.ndarray
    post: np.ndarray


@dataclass
class CompGroup:
    """One call of a comparison function: the prediction rows it reads."""

    idx: np.ndarray
    out_idx: np.ndarray
    scalar: bool
    fun: Callable
    fun_key: str | None
    x: np.ndarray | None
    w: np.ndarray | None
    uses_y: bool = False
    # Per-variable step, as in R: 1e-4 times the finite range of the variable
    # unless the user supplied a scalar `eps`.
    eps: float | None = None


@dataclass(frozen=True)
class PredictionLayout:
    """How the rows returned by ``get_predict()`` map to its input grid.

    ``align`` orders the predictions by input row, then outcome level (``None``
    when they already are). ``rows`` is the input row of each aligned
    prediction, and ``group`` its outcome level.
    """

    n_pred: int
    align: np.ndarray | None
    rows: np.ndarray
    group: pl.Series | None
    raw_group: pl.Series | None = None
    raw_rows: np.ndarray | None = None

    def check(self, out: pl.DataFrame) -> None:
        """Predictions must keep the recorded rows and outcome levels."""
        group = out["group"] if "group" in out.columns else None
        same = out.height == self.n_pred and (group is None) == (self.raw_group is None)
        if same and group is not None:
            same = group.cast(pl.String).equals(self.raw_group)
        if same:
            # Without identifiers, the predictions are in the order of the input.
            rows = _returned_rows(out)
            rows = np.arange(out.height) if rows is None else rows
            same = np.array_equal(rows, self.raw_rows)
        if not same:
            raise ValueError(
                "The rows or outcome levels returned by the model's "
                "`get_predict()` method changed between two sets of predictions "
                "of the same estimation plan."
            )


def _returned_rows(out: pl.DataFrame) -> np.ndarray | None:
    """Input row of each prediction according to the model, if it says so."""
    if "rowid" not in out.columns or not out["rowid"].dtype.is_integer():
        return None
    return out["rowid"].to_numpy()


def _is_permutation(x, n) -> bool:
    """Does ``x`` hold each of the integers from 0 to ``n - 1`` exactly once?"""
    return x.size == n and bool((np.bincount(x, minlength=n) == 1).all())


def prediction_layout(out: pl.DataFrame, n_input: int) -> PredictionLayout:
    """Record the row layout of a ``get_predict()`` frame."""
    group = out["group"] if "group" in out.columns else None
    rowid = returned = _returned_rows(out)
    positions = np.arange(out.height)
    if (
        rowid is not None
        and out.height
        and not (rowid.min() >= 0 and rowid.max() < n_input)
    ):
        raise ValueError(
            "Could not align predictions with the data: the `rowid` column returned "
            f"by the model must hold positions between 0 and {n_input - 1}."
        )
    if rowid is None:
        # One prediction per input row, in order, needs no identifier.
        if out.height != n_input:
            raise ValueError(
                "Could not align predictions with the data: the model returned "
                f"{out.height} prediction rows for {n_input} input rows, without "
                "a `rowid` column holding the position of each input row."
            )
        rowid = positions
    elif group is None and out.height != n_input:
        raise ValueError(
            "Could not align predictions with the data: the model returned "
            f"{out.height} prediction rows for {n_input} input rows and did not "
            "provide a `group` column."
        )

    if group is None:
        if not _is_permutation(rowid, out.height):
            raise ValueError(
                "Could not align predictions with the data: the `rowid` column "
                "returned by the model repeats some input rows."
            )
        order = np.argsort(rowid, kind="stable")
    else:
        levels = group.cast(pl.String)
        unique = levels.unique(maintain_order=True)
        codes = levels.replace_strict(unique, range(len(unique))).to_numpy()
        order = np.lexsort((codes, rowid))
        cells = rowid.astype(int) * len(unique) + codes
        if not _is_permutation(cells, n_input * len(unique)):
            raise ValueError(
                "Could not align predictions with the data: the model must return "
                "exactly one prediction for each input row and outcome level."
            )
    align = None if np.array_equal(order, positions) else order
    return PredictionLayout(
        n_pred=out.height,
        align=align,
        rows=np.asarray(rowid, dtype=int)[order],
        group=None if group is None else group.gather(order),
        raw_group=None if group is None else group.cast(pl.String),
        raw_rows=positions if returned is None else returned,
    )


@dataclass
class EstimationPlan:
    """Record of a coefficient-to-estimate computation.

    ``inputs`` holds the design of each grid at which the model is evaluated:
    ``{"pred"}`` for predictions, ``{"hi", "lo"}`` for comparisons, with the
    unmodified grid ``"or"`` when a comparison reads the reference prediction.
    ``baseline`` holds the aligned predictions at the fitted coefficients.
    ``offsets`` holds the offset of each row of each grid, passed to
    ``get_predict()`` with its design.
    """

    inputs: dict[str, Any]
    n_pred: int
    n_out: int
    groups: list[CompGroup] | None = None
    n_comp: int | None = None
    align: np.ndarray | None = None
    agg: AggPlan | None = None
    hyp: Hyp | None = None
    layout: PredictionLayout | None = None
    baseline: dict[str, np.ndarray] | None = None
    # Row of the evaluated grid behind each aligned prediction.
    source_rows: np.ndarray | None = None
    # Name under which an input column called `rowid` is displayed.
    rowid_name: str | None = None
    offsets: dict[str, np.ndarray] | None = None

    def __post_init__(self):
        self.agg = compile_agg_blocks(self.agg)
        if self.groups is not None and self.n_comp is None:
            self.n_comp = sum(len(group.out_idx) for group in self.groups)

    @property
    def kind(self) -> str:
        return "predictions" if self.groups is None else "comparisons"


def _as_float_array(x) -> np.ndarray:
    return np.asarray(x, dtype=float).reshape(-1)


def _series(x, name: str) -> pl.Series | None:
    return None if x is None else pl.Series(name, np.asarray(x).reshape(-1))


def evaluate_comparison(group: CompGroup, hi, lo, y=None, *, keep=None) -> np.ndarray:
    """Evaluate one comparison group on its slice of the predictions.

    ``keep`` selects some of the group's rows, e.g. to delete one at a time.
    """
    x, w = group.x, group.w
    if keep is not None:
        hi, lo = hi[keep], lo[keep]
        x = None if x is None else x[keep]
        w = None if w is None else w[keep]
        y = None if y is None else y[keep]
    if group.fun_key is not None:
        return comparison_value(group.fun_key, hi, lo, eps=group.eps, x=x, y=y, w=w)
    out = group.fun(
        hi=_series(hi, "predicted_hi"),
        lo=_series(lo, "predicted_lo"),
        eps=group.eps,
        x=_series(x, "x"),
        y=_series(y, "predicted"),
        w=_series(w, "w"),
    )
    if isinstance(out, pl.Series):
        out = out.to_numpy()
    return _as_float_array(out)


def plan_values_allclose(replay, target) -> bool:
    """Compare plan replay values to baseline values at backend precision."""
    replay = np.asarray(replay)
    target = np.asarray(target)
    tol = 1e-8
    if any(
        np.issubdtype(x.dtype, np.floating) and x.dtype.itemsize <= 4
        for x in (replay, target)
    ):
        tol = 1e-6
    if replay.shape != target.shape:
        return False
    return np.allclose(replay, target, rtol=tol, atol=tol, equal_nan=True)


def plan_predict(plan: EstimationPlan, model, coefs) -> dict[str, np.ndarray]:
    """Aligned predictions on every grid of the plan."""
    coefs = np.asarray(coefs)
    out = {}
    for name, grid in plan.inputs.items():
        kwargs = {} if plan.offsets is None else {"offset": plan.offsets[name]}
        pred = model.get_predict(params=coefs, newdata=grid, **kwargs)
        if plan.layout is not None:
            plan.layout.check(pred)
        value = _as_float_array(pred["estimate"].to_numpy())
        out[name] = value if plan.align is None else value[plan.align]
    return out


def plan_apply(plan: EstimationPlan, pred: dict[str, np.ndarray]) -> Stages:
    """Replay every stage downstream of the aligned predictions."""
    if plan.groups is None:
        est = _as_float_array(pred["pred"])
    else:
        hi, lo, y = pred["hi"], pred["lo"], pred.get("or")
        est = np.empty(plan.n_comp, dtype=float)
        for group in plan.groups:
            value = evaluate_comparison(
                group,
                hi[group.idx],
                lo[group.idx],
                y[group.idx] if group.uses_y and y is not None else None,
            )
            if value.size != len(group.out_idx):
                raise RuntimeError(
                    "marginaleffects internal error: comparison plan group changed shape"
                )
            est[group.out_idx] = value

    if plan.agg is not None:
        est = apply_plan_aggregation(plan.agg, est)
    pre = est
    if plan.hyp is not None:
        est = _as_float_array(plan.hyp.apply(est))
    if est.shape[0] != plan.n_out:
        raise RuntimeError(
            "marginaleffects internal error: estimation plan replay changed shape"
        )
    return Stages(pre=pre, post=est)


def plan_replay(plan: EstimationPlan, model, coefs) -> Stages:
    """Estimates of the plan at ``coefs``."""
    return plan_apply(plan, plan_predict(plan, model, coefs))
