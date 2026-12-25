"""Exact Jacobians of the stages between coefficients and estimates.

The expensive stage maps coefficients to predictions: it is the only one which
touches the model and the full data. When the design matrix and link function
are known, that stage and every built-in comparison have exact derivatives, and
the Jacobian of the estimates is the product of the Jacobians of the stages.
"""

from dataclasses import dataclass

import numpy as np

from ..comparison_registry import COMPARISONS, comparison_gradient
from ..planning import plan_apply, plan_values_allclose
from .stage import hypothesis_jacobian


@dataclass(frozen=True)
class JacobianResult:
    """A Jacobian with one row per estimate, and how it was obtained."""

    jacobian: np.ndarray
    method: str


def _model_stage(model, value, n_pred, offset=None):
    coefnames = model.get_coefnames()
    if coefnames is None:
        return None
    coefnames = [str(name) for name in np.asarray(coefnames).reshape(-1)]
    if len(coefnames) != len(set(coefnames)):
        return None

    columns = model.get_exog_names(value)
    if columns is None:
        return None
    columns = [str(name) for name in columns]
    if len(columns) != len(set(columns)) or set(columns) != set(coefnames):
        return None

    try:
        X = np.asarray(value, dtype=float)
        beta = np.asarray(model.get_coef(), dtype=float).reshape(-1)
    except (TypeError, ValueError):
        return None
    if X.ndim != 2 or X.shape != (n_pred, beta.size) or not np.isfinite(X).all():
        return None
    X = X[:, [columns.index(name) for name in coefnames]]
    offset = 0.0 if offset is None else np.asarray(offset, dtype=float)
    args = model.get_analytic_args()
    if isinstance(args, dict) and args.get("model_type") == "linear":
        return X, X @ beta + offset, None
    functions = model.get_link_functions()
    if functions is None:
        return None
    linkinv, mu_eta = functions
    try:
        eta = X @ beta + offset
        pred = np.asarray(linkinv(eta), dtype=float).reshape(-1)
        deriv = np.asarray(mu_eta(eta), dtype=float).reshape(-1)
    except Exception:  # noqa: BLE001 -- adapters must fail closed
        return None
    if pred.shape != (n_pred,) or deriv.shape != (n_pred,):
        return None
    if not np.isfinite(pred).all() or not np.isfinite(deriv).all():
        return None
    return X, pred, deriv


def _offset(plan, name):
    return None if plan.offsets is None else plan.offsets[name]


def _aggregate_rows(X, agg):
    """Apply the recorded aggregation stage to a matrix of Jacobian rows.

    Aggregation is linear in the estimates, so the stage contributes exactly
    the weight matrix its estimate replay uses. Blocks of equal-length groups
    contract in one einsum instead of a Python loop per output row.
    """
    if agg is None:
        return X
    out = np.zeros((agg.n, X.shape[1]), dtype=float)
    for block in agg.blocks:
        if agg.weighted:
            w = np.asarray(block.w, dtype=float)
            denominator = w.sum(axis=0)
            # A missing weight makes the whole aggregate undefined, exactly as
            # it does in the estimate replay; fall back rather than quietly
            # differentiating a different estimand than the one reported.
            if not np.all(np.isfinite(denominator)) or np.any(denominator == 0):
                return None
            factors = w / denominator
        else:
            factors = np.full(block.idx.shape, 1.0 / block.idx.shape[0])
        out[block.cols] = np.einsum("lc,lcp->cp", factors, X[block.idx])
    return out


def _predictions_stage(plan, model):
    """Predictions at the fitted coefficients, and their Jacobian rows."""
    stage = _model_stage(model, plan.inputs["pred"], plan.n_pred, _offset(plan, "pred"))
    if stage is None:
        return None
    X, pred, deriv = stage
    J = X if deriv is None else X * deriv[:, None]
    if plan.align is not None:
        J, pred = J[plan.align], pred[plan.align]
    return {"pred": pred}, J


def _comparisons_stage(plan, model):
    """Predictions at the fitted coefficients, and Jacobian rows of comparisons."""
    if any(group.fun_key not in COMPARISONS for group in plan.groups):
        return None
    sides = ["hi", "lo"]
    if any(group.uses_y for group in plan.groups):
        sides.append("or")
    pred, design, deriv = {}, {}, {}
    for side in sides:
        stage = _model_stage(model, plan.inputs[side], plan.n_pred, _offset(plan, side))
        if stage is None:
            return None
        if plan.align is not None:
            stage = [None if v is None else v[plan.align] for v in stage]
        design[side], pred[side], deriv[side] = stage

    J = np.empty((plan.n_comp, design["hi"].shape[1]), dtype=float)
    for group in plan.groups:
        idx = group.idx
        gradient = comparison_gradient(
            group.fun_key,
            pred["hi"][idx],
            pred["lo"][idx],
            eps=group.eps,
            x=group.x,
            y=pred["or"][idx] if group.uses_y else None,
            w=group.w,
        )
        if gradient is None:
            return None
        rows = 0.0
        for side, grad in zip(sides, gradient):
            if deriv[side] is not None:
                grad = grad * deriv[side][idx]
            X = design[side][idx]
            averaged = COMPARISONS[group.fun_key].averaged
            rows = rows + (grad @ X if averaged else X * grad[:, None])
        J[group.out_idx] = rows
    return pred, J


def analytic_jacobian(plan, model, estimate) -> JacobianResult | None:
    """Compose exact upstream stages with the derivative of the hypothesis.

    Fails closed: ``None`` unless replaying the plan from the design matrix
    reproduces the displayed estimates, which shows that the differentiated
    function is the one that was evaluated.
    """
    build = _predictions_stage if plan.groups is None else _comparisons_stage
    built = build(plan, model)
    if built is None:
        return None
    pred, J = built
    J = _aggregate_rows(J, plan.agg)
    if J is None:
        return None
    replay = plan_apply(plan, pred)
    if not plan_values_allclose(replay.post, np.asarray(estimate).reshape(-1)):
        return None
    composed = hypothesis_jacobian(plan.hyp, J, replay.pre)
    if composed is None:
        return None
    J, numeric_stage = composed
    method = "analytic+numeric_stage" if numeric_stage else "analytic"
    return JacobianResult(J, method) if np.isfinite(J).all() else None
