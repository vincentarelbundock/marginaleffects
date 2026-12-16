"""Unconditional (influence-function) variance for averaged effects.

Standard delta-method errors treat the covariate distribution as fixed and
propagate only coefficient uncertainty. An average effect is also a sample
average, so it inherits sampling variation from the empirical distribution it
averages over. This module implements the two-part influence function

    IF_i(theta) = empirical_i(theta) + J_beta(theta) IF_i(beta)

and forms the covariance from the *sum*, which keeps the cross-covariance
between the two sources rather than discarding it.

The port follows the R implementation in `r/R/vcov_unconditional.R`. It fails
closed: anything it cannot linearize exactly raises instead of silently
returning a delta-method number under an unconditional label.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np
import polars as pl

from ..comparison_registry import COMPARISONS, comparison_influence
from ..planning import apply_plan_aggregation, evaluate_comparison
from .jacobian import compute_plan_jacobian
from .stage import hypothesis_jacobian

SUPPORTED_TYPES = ("HC0", "HC1")


@dataclass(frozen=True)
class VcovUnconditional:
    """A request for unconditional variance, passed as `vcov=`."""

    type: str = "HC0"
    cluster: str | None = None


def vcovUnconditional(type: str = "HC0", cluster: str | None = None):
    """EXPERIMENTAL: request unconditional variance in a marginaleffects call.

    Parameters
    ----------
    type : str
        Finite-sample adjustment, `"HC0"` (no model degrees-of-freedom factor)
        or `"HC1"` (the conventional `n / (n - k)` factor).
    cluster : str, optional
        Name of a column in the model data identifying clusters for one-way
        cluster-robust inference. As in `sandwich::vcovCL()`, clustered
        estimates carry the `G / (G - 1)` cluster-count adjustment.

    Returns
    -------
    VcovUnconditional
        Pass to the `vcov` argument of `avg_predictions()`,
        `avg_comparisons()`, or `avg_slopes()`.
    """
    if isinstance(type, str) and type.upper() in SUPPORTED_TYPES:
        type = type.upper()
    else:
        raise ValueError(
            f"`type` must be one of {', '.join(SUPPORTED_TYPES)}. "
            "HC2 through HC5 are not available because their regression-leverage "
            "adjustments are not defined for this combined influence function."
        )
    if cluster is not None:
        if not isinstance(cluster, str):
            raise ValueError(
                "`cluster` must be the name of a single column in the model data."
            )
        cluster = cluster.removeprefix("~").strip()
    return VcovUnconditional(type=type, cluster=cluster)


def is_unconditional(vcov) -> bool:
    """True for a `vcovUnconditional()` request, or the bare function itself."""
    return isinstance(vcov, VcovUnconditional) or vcov is vcovUnconditional


def as_unconditional(vcov) -> VcovUnconditional:
    return VcovUnconditional() if vcov is vcovUnconditional else vcov


# --- model-coefficient influence -------------------------------------------


# statsmodels classes without `score_obs()` whose estimating function is the
# (weighted) least-squares score. Other classes without `score_obs()`, such as
# QuantReg and RLM, solve different estimating equations.
LEAST_SQUARES_CLASSES = ("OLS", "WLS", "GLS")


def _score_obs(model, params):
    """Observation-level scores on the same scale as the model's covariance."""
    fitted = model.get_fitted_model()
    inner = getattr(fitted, "model", None)
    score_obs = getattr(inner, "score_obs", None)
    if callable(score_obs):
        try:
            out = np.asarray(score_obs(np.asarray(params, dtype=float)), dtype=float)
        except (ValueError, TypeError, AttributeError, NotImplementedError):
            out = None
        if out is not None and out.ndim == 2:
            return out

    # Linear models have no `score_obs`. Their estimating function is the
    # residual-weighted design matrix, whose scale cancels against the
    # covariance it is multiplied by below. The whitened design and residuals
    # carry the weights of WLS and the diagonal `sigma` of GLS; for OLS they
    # are the design and residuals themselves.
    if type(inner).__name__ not in LEAST_SQUARES_CLASSES:
        return None
    exog = getattr(inner, "wexog", None)
    resid = getattr(fitted, "wresid", None)
    if exog is None or resid is None:
        return None
    exog = np.asarray(exog, dtype=float)
    resid = np.asarray(resid, dtype=float).reshape(-1)
    if exog.ndim != 2 or exog.shape[0] != resid.shape[0]:
        return None
    scale = float(getattr(fitted, "scale", 1.0) or 1.0)
    return exog * (resid / scale)[:, None]


def _nonrobust_vcov(model):
    """The model's non-robust (model-based) covariance, used as the bread.

    `get_vcov(True)` returns whatever covariance the fitted results carry,
    which is a sandwich when the user fit with `cov_type="HC1"`,
    `"cluster"`, etc. Using that as the bread would wrap a second sandwich
    around the scores and inflate the standard errors. statsmodels keeps the
    model-based matrix in `normalized_cov_params`, scaled by `scale`, whatever
    `cov_type` was requested: `(X'X)^-1 * sigma^2` for OLS/WLS, the inverse
    Fisher information times the dispersion for GLM, and the inverse negative
    Hessian (with `scale == 1`) for discrete MLE models such as Logit.
    """
    fitted = model.get_fitted_model()
    normalized = getattr(fitted, "normalized_cov_params", None)
    scale = getattr(fitted, "scale", None)
    if normalized is not None and scale is not None:
        return np.asarray(normalized, dtype=float) * float(scale)
    # Without the model-based matrix, `get_vcov(True)` is safe only when the
    # fit is known to be non-robust.
    cov_type = getattr(fitted, "cov_type", None)
    if cov_type != "nonrobust":
        raise ValueError(
            "`vcov=vcovUnconditional()` needs the model's non-robust "
            "covariance, which this model does not expose. Refit the model "
            "with the default covariance; `vcovUnconditional()` computes its "
            "own robust variance."
        )
    V0 = model.get_vcov(True)
    if V0 is None:
        raise ValueError(
            "`vcov=vcovUnconditional()` requires a model covariance matrix."
        )
    return np.asarray(V0, dtype=float)


def beta_influence(model):
    """Observation-level influence function of the coefficients, IF_i(beta).

    Under the sandwich convention this is `scores @ bread`. Using the model's
    own non-robust covariance as the bread (times `n`) keeps whatever scale
    convention the fitting library chose, because the same scale appears in
    the scores and cancels. The bread ignores any robust `cov_type` the model
    was fit with (see `_nonrobust_vcov`).
    """
    # Multinomial coefficients are a matrix with one column per outcome level.
    # Scores, covariance, and Jacobian all stack its columns.
    params = np.asarray(model.get_coef(), dtype=float).reshape(-1, order="F")
    if not np.isfinite(params).all():
        raise ValueError(
            "`vcov=vcovUnconditional()` does not support models with aliased "
            "or missing coefficients."
        )
    scores = _score_obs(model, params)
    if scores is None:
        raise ValueError(
            "`vcov=vcovUnconditional()` could not extract observation-level "
            "scores for this model."
        )
    V0 = _nonrobust_vcov(model)
    if scores.shape[1] != V0.shape[0] or V0.shape[0] != V0.shape[1]:
        raise ValueError(
            "`vcov=vcovUnconditional()` could not align the model score matrix "
            f"({scores.shape[1]} columns) with its covariance "
            f"({V0.shape[0]} rows)."
        )
    n = scores.shape[0]
    return n * scores @ V0, scores.shape[1]


# --- empirical-distribution influence --------------------------------------


def _rowsum(values, group, n):
    """Accumulate contributions that map to the same original observation."""
    out = np.zeros(n, dtype=float)
    np.add.at(out, np.asarray(group, dtype=int), np.asarray(values, dtype=float))
    return out


def _check_row_local(group):
    """Reject custom comparisons that return one value per row.

    Issue #1803: unit-level influence assumes each output depends only on its
    own row. Built-in comparisons satisfy this, but we cannot verify it for a
    custom function such as ``hi - lo - mean(hi - lo)``, so custom functions
    must return a single summary value per group, as in R.
    """
    if group.fun_key is not None or len(group.idx) < 2:
        return
    raise ValueError(
        "`vcov=vcovUnconditional()` requires a custom `comparison` function "
        "to return a single value per group, not one value per row. Return a "
        "single summary value instead (e.g., `lambda hi, lo: (hi - lo).mean()`), "
        "or use a bootstrap method."
    )


def _jackknife_influence(group, hi, lo, y):
    """Delete-one pseudo-values for a scalar comparison with no closed form.

    Exact for group means and a first-order approximation otherwise, which is
    the only generic option for a user-supplied callable. As for built-in
    comparisons, each value includes the row's share of the group.
    """
    ng = hi.size
    if ng <= 1:
        return np.zeros(ng)
    theta_minus = np.empty(ng, dtype=float)
    for j in range(ng):
        value = evaluate_comparison(group, hi, lo, y, keep=np.arange(ng) != j)
        if value.size != 1 or not np.isfinite(value[0]):
            raise ValueError(
                "`vcov=vcovUnconditional()` could not linearize a scalar "
                "comparison function because a delete-one estimate was not finite."
            )
        theta_minus[j] = value[0]

    # Centre at the mean delete-one estimate: for a nonlinear statistic the
    # full-sample estimate need not equal that mean, and centring there would
    # leave influence values that do not sum to zero.
    return (ng - 1) / ng * (theta_minus.mean() - theta_minus)


def _base_influence(plan, rowid, n):
    """Estimates at fixed coefficients, the observation behind each of them,
    and the influence and composition of those which already average several rows.

    Unit-level estimates are linearized later by the aggregation stage. Scalar
    comparisons have already collapsed several rows, so their influence must be
    built here while the rows are still known. When a weighted aggregation
    follows, each counts for the total weight of its rows, and the composition
    holds the share of each observation in that total. Both are ``None`` when
    unused, rather than large matrices of zeros.
    """
    if plan.groups is None:
        return plan.baseline["pred"], rowid, None, None

    hi, lo, y = (plan.baseline[k] for k in ("hi", "lo", "or"))
    est = np.empty(plan.n_comp, dtype=float)
    est_rowid = np.full(plan.n_comp, -1, dtype=int)
    phi = shares = None
    reweighted = plan.agg is not None and plan.agg.weighted
    for group in plan.groups:
        idx = group.idx
        h, lw, yi = hi[idx], lo[idx], y[idx] if group.uses_y else None
        value = evaluate_comparison(group, h, lw, yi)
        est[group.out_idx] = value
        # A completed average of a single row has no influence of its own, but a
        # unit-level comparison belongs to its row.
        spec = COMPARISONS.get(group.fun_key)
        completed = group.scalar and (idx.size > 1 or spec is None or spec.averaged)
        if not completed or (idx.size == 1 and plan.agg is None):
            _check_row_local(group)
            est_rowid[group.out_idx] = rowid[idx]
            continue
        unit = comparison_influence(
            group.fun_key, h, lw, eps=group.eps, x=group.x, y=yi, w=group.w
        )
        if unit is None:
            unit = _jackknife_influence(group, h, lw, yi)
        if phi is None:
            phi = np.zeros((n, plan.n_comp), dtype=float)
        phi[:, group.out_idx[0]] = _rowsum(n * unit, rowid[idx], n)
        if reweighted and group.w is not None and group.w.sum() != 0:
            if shares is None:
                shares = np.zeros((n, plan.n_comp), dtype=float)
            share = group.w / group.w.sum()
            shares[:, group.out_idx[0]] = _rowsum(share, rowid[idx], n)
    return est, est_rowid, phi, shares


def _aggregate_phi(agg, base_est, rowid, n, base_phi, shares):
    """Push empirical influence through the recorded aggregation stage.

    For an unweighted subgroup the direct term is `n/m * (estimate_i - mean)`;
    `base_phi` carries influence a scalar comparison already produced through
    this second stage, and `shares` the effect of its rows on its weight.
    """
    if agg is None:
        return base_phi

    out = np.zeros((n, agg.n), dtype=float)
    for block in agg.blocks:
        e = base_est[block.idx]
        rid = rowid[block.idx]
        w = block.w if agg.weighted else np.ones(block.idx.shape, dtype=float)
        for j, col in enumerate(block.cols):
            idx, ej, rj, wj = block.idx[:, j], e[:, j], rid[:, j], w[:, j]
            ok = ~np.isnan(ej) & ~np.isnan(wj) & (wj != 0)
            if not ok.any():
                continue
            # theta and alpha replay the displayed (possibly weighted) mean.
            alpha = np.where(ok, wj, 0.0) / wj[ok].sum()
            theta = float(ej[ok] @ alpha[ok])
            if base_phi is not None:
                out[:, col] += base_phi[:, idx] @ alpha
            if shares is not None:
                gap = np.where(ok, alpha * (ej - theta), 0.0)
                out[:, col] += n * (shares[:, idx] @ gap)
            direct = ok & (rj >= 0)
            if direct.any():
                contrib = n * alpha[direct] * (ej[direct] - theta)
                out[:, col] += _rowsum(contrib, rj[direct], n)
    return out


def empirical_influence(plan, rowid, n):
    """Influence of the covariate distribution on the displayed estimates."""
    base_est, base_rowid, base_phi, shares = _base_influence(plan, rowid, n)
    phi = _aggregate_phi(plan.agg, base_est, base_rowid, n, base_phi, shares)
    if plan.hyp is None:
        return phi
    theta = base_est
    if plan.agg is not None:
        theta = apply_plan_aggregation(plan.agg, base_est)
    # Delta method through the hypothesis: IF(h) = H' IF.
    # Nothing else can differentiate this stage, whatever the number of estimates.
    composed = hypothesis_jacobian(plan.hyp, phi.T, theta, max_dim=np.inf)
    if composed is None:
        raise ValueError(
            "`vcov=vcovUnconditional()` could not differentiate the `hypothesis` "
            "function at the estimates."
        )
    return composed[0].T


# --- validation ------------------------------------------------------------

SUPPORTED_MODEL_CLASSES = ("ModelStatsmodels",)


def validate_model(model):
    """Only explicitly validated model families are allowed, as in R."""
    name = type(model).__name__
    if name not in SUPPORTED_MODEL_CLASSES:
        raise ValueError(
            f"`vcov=vcovUnconditional()` is not currently supported for "
            f"models handled by `{name}`: only explicitly validated model "
            "classes are supported. Use a bootstrap method instead."
        )
    fitted = getattr(model.get_fitted_model(), "model", None)
    forbidden = ("PHReg", "Tobit", "SurvfuncRight")
    if type(fitted).__name__ in forbidden:
        raise ValueError(
            "`vcov=vcovUnconditional()` is not supported for censored or "
            f'survival models of class "{type(fitted).__name__}". These are '
            "outside the validated conditional-mean setup and can require "
            "additional nuisance-parameter influence functions. Use a "
            "bootstrap method instead."
        )
    if not callable(getattr(fitted, "score_obs", None)):
        if type(fitted).__name__ not in LEAST_SQUARES_CLASSES:
            raise ValueError(
                "`vcov=vcovUnconditional()` is not supported for models of class "
                f'"{type(fitted).__name__}", which do not expose observation-level '
                "scores. Use a bootstrap method instead."
            )
        sigma = getattr(fitted, "sigma", None)
        if sigma is not None and np.ndim(sigma) == 2:
            sigma = np.asarray(sigma, dtype=float)
            if np.count_nonzero(sigma - np.diag(np.diagonal(sigma))) > 0:
                raise ValueError(
                    "`vcov=vcovUnconditional()` is not supported for GLS models "
                    "with correlated errors (a non-diagonal `sigma`), because "
                    "observations do not contribute independent scores. Use a "
                    "bootstrap method instead."
                )


def validate_target(plan):
    """Reject unit-level effects: the empirical influence is not identified."""
    scalar_comparison = any(
        group.scalar and group.idx.size > 1 for group in plan.groups or []
    )
    if plan.agg is not None or scalar_comparison:
        return
    if plan.hyp is not None:
        raise ValueError(
            "`vcov=vcovUnconditional()` does not support `hypothesis` applied "
            "directly to unit-level effects. Use an `avg_*()` function, a `by` "
            "argument, or a scalar comparison before `hypothesis`."
        )
    raise ValueError(
        "`vcov=vcovUnconditional()` is only supported for averaged or "
        "aggregated effects. Use an `avg_*()` function, a `by` argument, or a "
        "scalar comparison."
    )


def _columns_agree(source, modeldata, common, candidate) -> bool:
    """Do the evaluation rows really hold the model data at `candidate`?"""
    for column in common:
        left = _missing_as_null(source[column])
        right = _missing_as_null(modeldata[column].gather(candidate))
        # Exact equality (issue #1803): a relative tolerance treats distinct
        # large values (e.g., Unix timestamps seconds apart) as equal, and so
        # does a detour through doubles for integers beyond 2**53 (NumPy holds
        # a nullable integer column as doubles). Columns of different types
        # are equal only if converting one to the other loses nothing.
        try:
            if left.dtype != right.dtype:
                converted = left.cast(right.dtype, strict=True)
                restored = converted.cast(left.dtype, strict=True)
                if not restored.eq_missing(left).all():
                    return False
                left = converted
            if not left.eq_missing(right).all():
                return False
        except pl.exceptions.PolarsError:
            return False
    return True


def _missing_as_null(series):
    return series.fill_nan(None) if series.dtype.is_float() else series


def _missing_as_null_frame(frame):
    return frame.with_columns(
        [_missing_as_null(frame[column]) for column in frame.columns]
    )


def _match_source(source, modeldata, common):
    """Recover the row mapping by matching evaluation rows to model-data rows."""
    if not common:
        return None
    # NaN and null are both missing, as in _columns_agree()
    source = _missing_as_null_frame(source.select(common))
    modeldata = _missing_as_null_frame(modeldata.select(common))
    # Counterfactual frames upcast the treatment column, so the join keys can
    # disagree on dtype with the model data they came from. Align them on the
    # model data's own types. Rows with a column that will not convert are not
    # rows of the model data (issue #1803).
    casts = []
    for column in common:
        target = modeldata[column].dtype
        if source[column].dtype == target:
            continue
        try:
            source.select(pl.col(column).cast(target, strict=True))
        except pl.exceptions.PolarsError:
            return None
        casts.append(pl.col(column).cast(target, strict=True))
    # Issue #1803: duplicates elsewhere in the model data do not matter; only
    # a requested row that matches several model rows is ambiguous (the join
    # then returns more rows than the source, which is rejected below).
    keys = modeldata.select(common)
    keys = keys.with_columns(
        pl.Series("_unconditional_rowid", range(keys.height), dtype=pl.Int64)
    )
    matched = (
        source.select(common)
        .with_columns(casts)
        .join(keys, on=common, how="left", nulls_equal=True)
    )
    if matched.height != source.height:
        return None
    out = matched["_unconditional_rowid"]
    if out.null_count() > 0:
        return None
    out = out.to_numpy().astype(int)
    # a cast above can lose information (2.5 becomes 2): compare the rows
    if not _columns_agree(source, modeldata, common, out):
        return None
    return out


def _match_columns(source, modeldata, overwritten=()):
    """Columns which identify a row: shared, and not set to a chosen value."""
    return [
        x for x in source.columns if x in modeldata.columns and x not in overwritten
    ]


def resolve_model_rows(origin, modeldata):
    """Map each evaluated row of `newdata` to the model-data row it came from.

    A position is only trusted once the row is shown to hold the values of that
    model-data row. Otherwise the rows are matched by value, and anything still
    unresolved is an error: a wrong mapping would attribute influence to the
    wrong sampling unit.
    """
    data, positions = origin.data, origin.positions

    if "rowidcf" in data.columns:
        # Assigned values look like observed ones in a counterfactual grid, so
        # its rows are never matched by value. Only a grid which recorded the
        # data that it copies can identify them.
        source = origin.counterfactual_source
        if source is None and "rowidcf" not in modeldata.columns:
            raise ValueError(
                "The counterfactual grid has lost its original rows, which "
                "`vcov=vcovUnconditional()` requires. Pass the grid returned by "
                "`datagrid()` directly, and subset the data before creating it."
            )
        ids = data["rowidcf"]
        if source is not None and ids.dtype.is_integer() and ids.null_count() == 0:
            ids = ids.to_numpy().astype(int)
            if ids.size and ids.min() >= 0 and ids.max() < source.height:
                common = _match_columns(data, source, origin.overwritten)
                if _columns_agree(data, source, common, ids):
                    found = _model_positions(
                        source, np.arange(source.height), modeldata
                    )
                    if found is not None:
                        return found[ids]
    else:
        found = _model_positions(
            data, positions, modeldata, origin.observed, origin.unidentified
        )
        if found is not None:
            return found

    raise ValueError(
        "`vcov=vcovUnconditional()` requires each row of `newdata` to identify a "
        "unique row of the original model data: use original model-data rows, a "
        "subset of them, or a counterfactual grid built from them by "
        "`datagrid()` (which carries its row IDs). Otherwise, rows "
        "are matched by value: supply full rows (including the response) when "
        'units share predictor values. Synthetic grids such as `newdata="mean"` '
        "are not supported."
    )


def _model_positions(data, positions, modeldata, observed=False, ignored=()):
    """Positions of the rows of ``data`` in the model data, else ``None``.

    Their own positions are trusted for the model data itself, a copy of all its
    rows, or rows which agree on every column. The first rows of the model data
    can otherwise share their predictors with the rows of another subset, which
    must be recognized by their values.
    """
    common = _match_columns(data, modeldata, ignored)
    trusted = (
        observed
        or data.height == modeldata.height
        or len(common) == len(set(modeldata.columns) - set(ignored))
    )
    if not trusted:
        return _match_source(data, modeldata, common)
    in_range = positions.size > 0 and positions.max() < modeldata.height
    if common and in_range and _columns_agree(data, modeldata, common, positions):
        return positions
    return _match_source(data, modeldata, common)


def resolve_cluster(request, modeldata, n):
    if request.cluster is None:
        return None
    if request.cluster not in modeldata.columns:
        raise ValueError(
            f'Cluster variable "{request.cluster}" was not found in the model data.'
        )
    column = modeldata[request.cluster]
    if column.null_count() > 0:
        raise ValueError(
            f'Cluster variable "{request.cluster}" contains missing values.'
        )
    codes = (
        column.to_frame()
        .with_columns(
            pl.col(request.cluster).rank("dense").cast(pl.Int64).alias("_code")
        )["_code"]
        .to_numpy()
        - 1
    )
    if codes.shape[0] != n:
        raise ValueError(
            "`vcov=vcovUnconditional()` requires one cluster value per model-data row."
        )
    if np.unique(codes).size < 2:
        raise ValueError(
            "Cluster-robust unconditional variance requires at least two clusters."
        )
    return codes


# --- covariance assembly ---------------------------------------------------


def _correction(request, n, k, cluster):
    adjustment = 1.0
    if cluster is not None:
        G = int(np.unique(cluster).size)
        adjustment = G / (G - 1)
    if request.type == "HC0":
        return adjustment
    if n <= k:
        raise ValueError(
            "`vcov=vcovUnconditional()` requires more observations than model "
            'estimating functions for `type="HC1"`. Use '
            '`vcovUnconditional(type="HC0")` to omit the model '
            "degrees-of-freedom correction."
        )
    if cluster is not None:
        return adjustment * ((n - 1) / (n - k))
    return n / (n - k)


def unconditional_vcov(Phi, request, n, k, cluster):
    """Covariance of the sample estimator from its influence matrix."""
    correction = _correction(request, n, k, cluster)
    if cluster is not None:
        S = np.zeros((int(cluster.max()) + 1, Phi.shape[1]), dtype=float)
        np.add.at(S, cluster, Phi)
        return S.T @ S / n**2 * correction
    return Phi.T @ Phi / n**2 * correction


# --- entry point -----------------------------------------------------------


def unconditional_result(*, plan, model, request, origin, estimate, eps_vcov=None):
    """Jacobian and unconditional covariance of a plan's estimates.

    The Jacobian is the one which the delta method uses. What differs is what it
    is combined with: the empirical influence of averaging over the observed
    covariates, added *before* the cross-product so their covariance survives.
    """
    request = as_unconditional(request)
    # Validate before the Jacobian: an unsupported model should be reported as
    # such, not as whatever the derivative machinery trips over first.
    validate_model(model)
    validate_target(plan)
    modeldata = model.get_modeldata()
    n = modeldata.height
    rowid = resolve_model_rows(origin, modeldata)[origin.rows[plan.source_rows]]

    found = compute_plan_jacobian(plan, model, estimate, eps_vcov)
    empirical = empirical_influence(plan, rowid, n)
    beta_dot, score_dimension = beta_influence(model)
    if beta_dot.shape[0] != n:
        raise ValueError(
            "`vcov=vcovUnconditional()` requires one score row per model-data row."
        )

    # Sum before squaring: expanding this square keeps the two cross-covariance
    # terms that a component-wise variance would drop.
    Phi = empirical + beta_dot @ found.jacobian.T
    cluster = resolve_cluster(request, modeldata, n)
    V = unconditional_vcov(Phi, request, n, score_dimension, cluster)
    label = "unconditional" if request.cluster is None else "unconditional_clustered"
    return found.jacobian, f"{label}+{found.method}", V
