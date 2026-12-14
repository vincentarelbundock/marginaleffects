# Unconditional variance for averaged predictions and comparisons
#
# This file implements influence-function variance estimates that account for
# two sources of uncertainty: estimation of the model coefficients and sampling
# variation in the empirical distribution of the covariates over which results
# are averaged. At a high level, the implementation:
#
# 1. records and replays the prediction or comparison plan;
# 2. differentiates the final estimand with respect to model coefficients;
# 3. constructs its empirical-distribution influence component for population
#    or subgroup averages, including supported scalar contrasts;
# 4. obtains each coefficient's observation-level influence function and
#    combines the two components after aggregation and hypotheses; and
# 5. forms a robust or one-way cluster-robust covariance matrix from their sum.
#
# `vcovUnconditional()` creates the user-facing variance request. The
# `plan_unconditional_se()` path coordinates the calculation; the remaining
# helpers linearize predictions, comparisons, transformations, and model
# coefficients. Request validation and row-to-model-data matching live in
# `vcov_unconditional_sanitization.R`.


# User-facing request -------------------------------------------------------

#' EXPERIMENTAL: Request unconditional variance in marginaleffects calls
#'
#' @param type Character string specifying the finite-sample adjustment. The
#'   available types are `"HC0"` and `"HC1"`. `"HC0"` uses the raw plug-in
#'   covariance, while `"HC1"` multiplies the complete unconditional covariance
#'   by a conventional model degrees-of-freedom factor analogous to the one
#'   used by the `sandwich` package.
#' @param cluster An optional one-sided formula such as `~id` identifying the
#'   variable used for one-way clustered inference. The right-hand side must be
#'   a bare variable name; transformations and multiple variables are not
#'   supported. As in the default behavior of [sandwich::vcovCL()], clustered
#'   estimates include the cluster-count adjustment `G / (G - 1)`. Cannot be
#'   supplied with [survey::svyglm()] models, for which the survey design
#'   already identifies the clusters.
#'
#' @return An object which can be supplied to the `vcov` argument of
#'   [avg_predictions()], [avg_comparisons()], or [avg_slopes()].
#'
#' @details
#' The bare function form `vcov = vcovUnconditional` is equivalent to
#' `vcov = vcovUnconditional()`.
#'
#' Without clustering, HC0 applies no finite-sample multiplier and HC1 applies
#' `n / (n - k)`. With clustering, HC0 applies `G / (G - 1)` and HC1 applies
#' `G / (G - 1) * (n - 1) / (n - k)`, where `k` is the dimension of the model's
#' estimating-function system and `G` is the number of clusters. These
#' multipliers match the corresponding `sandwich` adjustments. They are applied
#' after the coefficient-estimation and empirical-distribution influence
#' components have been combined. HC1 therefore scales the variance of both
#' components and their cross-covariance; it does not correct only the
#' first-stage model-score contribution. HC0 is the plug-in estimator derived by
#' Hansen and Overgaard. Applying the HC1 multiplier to the complete
#' unconditional influence function is a documented convention, not a
#' target-level correction derived in that paper, and it is not generally an
#' unbiased finite-sample correction. Because its factor depends on `k`, HC1 can
#' differ across model specifications even when they produce the same averaged
#' estimand. The `df` argument of the calling
#' `marginaleffects` function controls the reference distribution for inference
#' separately and does not determine these covariance multipliers.
#'
#' Unconditional variance is available for effects evaluated over original
#' model-data rows, subsets of those rows, or counterfactual grids built on
#' either. Each evaluation row must correspond to a row of the model data,
#' either because it was derived from the model data, as with
#' `newdata = subset(...)`, `filter(...)`, or `datagrid(model = model)`, or
#' because its values match exactly one model-data row. For
#' example, `newdata = subset(treat == 1)` targets the treated units, as for the
#' average treatment effect in the treated. The
#' effect must be averaged or aggregated with `avg_*()` or `by`, or it must be a
#' scalar comparison. Hypotheses applied directly to unit-level effects are
#' rejected because the empirical-distribution influence function is not
#' identifiable from an arbitrary post-hoc hypothesis function. Synthetic grids
#' such as `newdata = "mean"` are rejected because the current implementation
#' cannot generally infer how those grid values vary with the empirical
#' covariate distribution. Models must provide compatible score and bread
#' matrices through `sandwich::estfun()`/`sandwich::bread()` or model-specific
#' equivalents. Supported model classes are validated through an allow-list.
#' Survey-weighted linear and generalized linear models fitted by
#' [survey::svyglm()] are supported using their observation-level coefficient
#' influence functions. For these models, the combined influence values are
#' passed to the variance estimator of the survey design (Binder, 1983), so the
#' standard errors account for clustering, stratification, finite population
#' corrections, and calibration in the same way as [survey::svytotal()]. With
#' `type = "HC1"`, the multiplier `n / (n - k)` is applied to this design-based
#' variance. For these models, `wts` must be supplied explicitly: use
#' `wts = TRUE` or `wts = "(weights)"` to average with the survey weights.
#' Other weights are accepted, but on calibrated, post-stratified, or raked
#' designs the standard errors are only valid when `wts` are the survey
#' weights, because the design's calibration adjustment is applied to the
#' whole linearization.
#' Propensity-score-weighted models fitted by
#' `WeightIt::glm_weightit()`, `WeightIt::lm_weightit()`,
#' `WeightIt::multinom_weightit()`, or `WeightIt::ordinal_weightit()` are
#' supported because their `estfun()` and `bread()` methods already account for
#' estimation of the weights; `coxph_weightit` models are not supported.
#' The correction follows the variance chosen when the model was fitted: it is
#' included with WeightIt's default `vcov = "asympt"`, and the weights are
#' treated as fixed with `vcov = "HC0"`, which is the default when `weights`
#' are supplied directly. A `cluster` given to the WeightIt fitting function
#' is not read from the model; supply it again with
#' `vcovUnconditional(cluster = )`.
#' Multinomial and ordinal models fitted by `nnet::multinom()` and
#' `MASS::polr()` are also supported, with one standard error per outcome
#' level. Some of their options give scores or a bread which do not describe
#' the estimator which was fitted, and raise an error: `multinom()` with a
#' matrix response, `decay`, `summ`, an offset, non-default `contrasts`, or
#' `na.action = na.exclude`, and `polr()` with `method = "loglog"` or
#' `model = FALSE`. Weights are sampling or balancing weights: each row of the
#' model data is a unit, rows with zero weight included, so the standard errors
#' do not depend on the scale of the weights.
#' For multiple-imputation objects, unconditional variance is estimated in each
#' completed dataset and the results are pooled using Rubin's rules. Prediction
#' methods that return posterior draws, censored and survival models such as
#' `tobit`, `survreg`, and `coxph`, average
#' predictions from `fixest` models with fixed effects, and nonlinear `fixest`
#' models with fixed effects are rejected explicitly. For `feols` models with
#' fixed effects, unconditional inference is available for additive differences
#' and `dydx`/`dyex` slopes when the
#' counterfactual data leave every fixed-effect and varying-slope variable
#' unchanged. The combined influence function retains the covariance between
#' coefficient estimation and
#' the empirical covariate distribution, which is one ingredient of robustness
#' to conditional-mean misspecification. That robustness also requires the
#' model's score and bread methods to represent the derivative of its full
#' estimating equations; this is not guaranteed for every supported model and
#' link under misspecification. HC2 through HC5 are not available because their
#' regression-leverage adjustments are not defined for this combined influence
#' function.
#'
#' @references
#' Binder, D. A. (1983). On the variances of asymptotically normal estimators
#' from complex surveys. *International Statistical Review*, 51(3), 279–292.
#' \doi{10.2307/1402588}
#'
#' @export
vcovUnconditional <- function(type = "HC0", cluster = NULL) {
    structure(
        list(type = type, cluster = cluster),
        class = "marginaleffects_vcov_unconditional"
    )
}


# Main influence-function calculation --------------------------------------

# Coordinate the complete unconditional-SE calculation for a recorded plan.
# This is the main bridge between the generic predictions/comparisons pipeline
# and the mathematical decomposition in equation (5) of the paper:
#
#   IF_i(theta) = empirical_i(theta) + J_beta(theta) IF_i(beta).
#
# The helpers below construct the two terms separately. Keeping them at the
# observation level until the end retains their covariance, which is one term
# needed for robustness to conditional-mean model misspecification. Full
# robustness also depends on the supplied score and bread representing the
# derivative of the model's estimating equations.
plan_unconditional_se <- function(
    built,
    mfx,
    estimates,
    type,
    unconditional,
    dots = list(),
    contrast_data = NULL,
    variables = NULL,
    numderiv = NULL) {

    if (!is.null(mfx) && !is.null(mfx@draws)) {
        stop_sprintf(
            "`vcov = \"unconditional\"` is not supported for models or prediction methods that return posterior draws."
        )
    }

    inference_cols <- intersect(
        c("std.error", "statistic", "p.value", "s.value", "conf.low", "conf.high", "df"),
        colnames(estimates)
    )
    if (length(inference_cols) > 0) {
        estimates[inference_cols] <- NULL
    }

    plan <- built$plan
    kind <- plan$kind
    if (!isTRUE(kind %in% c("predictions", "comparisons"))) {
        stop_sprintf("Unknown plan kind: %s", kind %||% "NULL")
    }

    model <- mfx@model
    validate_unconditional_model_support(model, kind)
    modeldata <- data.table::as.data.table(mfx@modeldata)
    n <- nrow(modeldata)
    # Counterfactual values: grid variables, and the `variables` of
    # predictions(). The focal variables of comparisons keep their observed
    # values in the original rows, so they identify rows too.
    allow_mismatch <- get_unconditional_allow_mismatch(
        mfx, if (identical(kind, "predictions")) variables)
    numderiv <- tryCatch(mfx@numderiv, error = function(e) numderiv) %||% list("fdforward")

    rowid <- sanitize_unconditional_plan(
        plan = plan,
        model = model,
        modeldata = modeldata,
        n = n,
        n_estimates = nrow(estimates),
        allow_mismatch = allow_mismatch
    )

    # Derivative of every final estimand with respect to beta. This includes
    # comparisons, aggregation, and hypotheses recorded in the plan.
    J <- get_unconditional_plan_jacobian(
        plan = plan,
        mfx = mfx,
        estimates = estimates,
        type = type,
        dots = dots,
        kind = kind,
        contrast_data = contrast_data,
        variables = variables,
        numderiv = numderiv
    )

    # Empirical component: variation from averaging over the observed
    # covariate distribution, holding beta fixed.
    empirical_phi <- get_unconditional_empirical_phi(
        plan = plan,
        model = model,
        n = n,
        rowid = rowid,
        numderiv = numderiv
    )

    if (ncol(empirical_phi) != nrow(J)) {
        stop_sprintf(
            "Internal error: empirical unconditional influence has %d columns, but the Jacobian has %d rows.",
            ncol(empirical_phi), nrow(J)
        )
    }

    # Equation (22)/(25): one row per observation, one column per coefficient.
    beta_dot <- get_unconditional_beta_dot(model)
    if (nrow(beta_dot) != n) {
        stop_sprintf(
            "`vcov = \"unconditional\"` requires one score row per model-data row."
        )
    }
    if (is.null(colnames(J)) || anyNA(colnames(J)) || any(colnames(J) == "")) {
        stop_sprintf("The unconditional effect Jacobian must have named coefficient columns.")
    }
    missing_beta <- setdiff(colnames(J), colnames(beta_dot))
    missing_jacobian <- setdiff(colnames(beta_dot), colnames(J))
    if (length(missing_beta) > 0 || length(missing_jacobian) > 0) {
        missing <- unique(c(missing_beta, missing_jacobian))
        stop_sprintf(
            "The unconditional score matrix does not match the effect Jacobian. Missing columns: %s.",
            paste(missing, collapse = ", ")
        )
    }
    cols <- colnames(J)
    # Coefficient component in equations (5), (8), (14), and (17):
    # IF_i(beta)' J_beta(theta), for every observation and estimand.
    beta_phi <- beta_dot[, cols, drop = FALSE] %*% t(J[, cols, drop = FALSE])

    # Sum before taking cross-products. Expanding this square preserves the two
    # cross-covariance terms omitted by the simplified variance estimator in
    # equation (18); the result corresponds to the complete estimator in (17).
    Phi <- empirical_phi + beta_phi
    inputs <- list(
        n = n,
        k = attr(beta_dot, "score_dimension", exact = TRUE),
        vcov = unconditional$vcov,
        design = if (inherits(model, "svyglm")) model[["survey.design"]],
        na_action = if (inherits(model, "svyglm")) model[["na.action"]]
    )
    # Phi contains influence values, not per-estimate score contributions.
    # get_unconditional_vcov() therefore applies the n^-2 scaling required for
    # the covariance of the sample estimator.
    V <- get_unconditional_vcov(Phi, inputs)
    se <- sqrt(diag(V))
    se[se == 0] <- NA_real_

    estimates$std.error <- as.vector(se)
    if (unconditional_df_has_finite(mfx@df)) {
        estimates$df <- mfx@df
    }

    mfx@vcov_model <- V
    mfx@vcov_type <- if (!is.null(unconditional$vcov$cluster)) {
        sprintf("Unconditional (clustered by %s)", unconditional$vcov$cluster_var)
    } else {
        "Unconditional"
    }
    mfx@jacobian <- diag(nrow(V))
    # provenance of the effect Jacobian J, not of the identity stored above
    mfx@jacobian_method <- attr(J, "marginaleffects_jacobian_method", exact = TRUE)

    list(mfx = mfx, estimates = estimates)
}


# Estimand Jacobian ---------------------------------------------------------

# Differentiate the complete recorded estimand with respect to model
# coefficients. Replaying the plan ensures J describes exactly what is shown
# to the user, including nonlinear comparisons, averages, and hypotheses.
get_unconditional_plan_jacobian <- function(
    plan,
    mfx,
    estimates,
    type,
    dots,
    kind,
    contrast_data = NULL,
    variables = NULL,
    numderiv = NULL) {

    # This path combines the derivative with observation-level influence
    # functions instead of a coefficient covariance matrix, so the resolver is
    # asked for the Jacobian alone and no covariance is ever propagated here.
    # The effect Jacobian is the same derivative the delta method uses, so the
    # analytic path applies whenever the estimand is eligible.
    jac <- compute_plan_jacobian(
        plan = plan,
        mfx = mfx,
        estimates = estimates,
        type = type,
        kind = kind,
        dots = dots,
        contrast_data = contrast_data,
        variables = variables,
        numderiv = numderiv
    )

    J <- jac$jacobian
    if (!isTRUE(checkmate::check_matrix(J, mode = "numeric", nrows = nrow(estimates)))) {
        stop_sprintf("Unable to compute the unconditional effect Jacobian.")
    }
    attr(J, "marginaleffects_jacobian_method") <- jac$method %||% "numeric"
    J
}


# Empirical-distribution linearization -------------------------------------

# Construct the empirical influence component from a common base representation:
# estimates, source-row IDs, and any influence values already created by a
# scalar comparison. At this stage model coefficients are fixed; coefficient
# uncertainty is added once, centrally, in plan_unconditional_se().
get_unconditional_empirical_phi <- function(
    plan,
    model,
    n,
    rowid,
    numderiv = list("fdforward")) {

    if (identical(plan$kind, "predictions")) {
        estimate <- prediction_plan_predict(plan, model)
        if (!is.null(plan$keep)) {
            estimate <- estimate[plan$keep]
        }
        base <- list(
            estimate = estimate,
            rowid = rowid,
            phi = NULL
        )
    } else {
        base <- get_unconditional_comparison_base(plan, model, rowid, n)
    }

    phi <- get_unconditional_aggregate_phi(
        agg = plan$agg,
        base_est = base$estimate,
        rowid = base$rowid,
        n = n,
        base_phi = base$phi
    )

    apply_unconditional_hypothesis_phi(phi, plan, base$estimate, numderiv = numderiv)
}


# Reconstruct comparison estimates at fixed beta and attach an empirical
# influence column to each one. Vector-valued comparison functions remain at
# the unit level. Scalar functions have already aggregated several rows, so
# their influence functions must be constructed here explicitly.
get_unconditional_comparison_base <- function(plan, model, rowid, n) {
    preds <- comparison_plan_predict(plan, model)
    hi <- preds$hi
    lo <- preds$lo
    y <- preds$or

    if (!is.null(plan$na_keep)) {
        hi <- hi[plan$na_keep]
        lo <- lo[plan$na_keep]
        if (!is.null(y)) {
            y <- y[plan$na_keep]
        }
        rowid <- rowid[plan$na_keep]
    }
    if (!is.null(plan$perm)) {
        hi <- hi[plan$perm]
        lo <- lo[plan$perm]
        if (!is.null(y)) {
            y <- y[plan$perm]
        }
        rowid <- rowid[plan$perm]
    }

    est <- numeric(plan$n_comp)
    est_rowid <- rep(NA_integer_, plan$n_comp)
    # Only scalar comparisons carry influence values at this stage; unit-level
    # comparisons get theirs when they are aggregated. Store the nonzero
    # columns alone: a dense `n` x `n_comp` matrix is quadratic in `n` when
    # the comparisons are unit-level.
    phi_cols <- integer()
    phi_vals <- list()

    for (g in plan$groups) {
        con <- comparison_plan_group_eval(g, hi = hi, lo = lo, y = y)
        if (length(con) == 1L && !is.finite(con)) {
            stop_sprintf(
                "`vcov = \"unconditional\"` requires scalar comparison functions to return a finite value."
            )
        }

        est[g$out_idx] <- con
        if (length(con) == length(g$idx)) {
            check_unconditional_row_local(g)
            est_rowid[g$out_idx] <- rowid[g$idx]
        } else if (length(con) == 1L && length(g$idx) > 1L) {
            phi_cols <- c(phi_cols, g$out_idx)
            phi_vals[[length(phi_vals) + 1L]] <- get_unconditional_scalar_comparison_phi(
                group = g,
                hi = hi,
                lo = lo,
                y = y,
                rowid = rowid,
                n = n
            )
        }
    }

    if (!is.null(plan$est_keep)) {
        est <- est[plan$est_keep]
        est_rowid <- est_rowid[plan$est_keep]
        # Renumber the stored columns to their positions after `est_keep`.
        pos <- match(phi_cols, seq_len(plan$n_comp)[plan$est_keep])
        phi_vals <- phi_vals[!is.na(pos)]
        phi_cols <- pos[!is.na(pos)]
    }

    phi <- new_unconditional_sparse_phi(phi_cols, phi_vals, n)
    list(estimate = est, rowid = est_rowid, phi = phi)
}


# Influence columns of which only a few are nonzero: `cols` indexes the
# estimates, and column j of `values` holds the influence values of estimate
# `cols[j]`. Every other estimate has zero influence.
new_unconditional_sparse_phi <- function(cols, values, n) {
    mat <- if (length(values) > 0L) {
        do.call(cbind, values)
    } else {
        matrix(0, nrow = n, ncol = 0L)
    }
    list(cols = as.integer(cols), values = mat)
}


# Dense `n` x `k` version, for when no aggregation follows and `k` is the
# number of reported estimates.
densify_unconditional_phi <- function(phi, k, n) {
    out <- matrix(0, nrow = n, ncol = k)
    if (!is.null(phi) && length(phi$cols) > 0L) {
        out[, phi$cols] <- phi$values
    }
    out
}


# Issue #1803: unit-level influence assumes each output of a vector-valued
# comparison depends only on its own row. Built-in comparisons satisfy this,
# but we cannot verify it for custom functions such as
# `function(hi, lo) hi - lo - mean(hi - lo)`, so custom functions must return
# a single summary value per group.
check_unconditional_row_local <- function(g) {
    if (!is.na(g$fun_key %||% NA_character_) || length(g$idx) < 2L) {
        return(invisible(NULL))
    }
    stop_sprintf(
        "`vcov = vcovUnconditional()` requires a custom `comparison` function to return a single value per group, not one value per row. Return a single summary value instead (e.g., `function(hi, lo) mean(hi - lo)`), or use a bootstrap method."
    )
}


# Linearize a scalar comparison over one group. Known smooth contrasts use
# analytic empirical influence functions. Arbitrary user functions fall back
# to delete-one jackknife pseudo-values, which provide a generic first-order
# approximation when no analytic empirical influence function is available.
subset_unconditional_delete_one_arg <- function(x, keep, n) {
    # Observation-level tabular arguments such as `newdata` must be subset by
    # row. `length(data.frame)` counts columns and can therefore leave newdata
    # untouched—or accidentally delete columns—inside a delete-one loop.
    if (is.data.frame(x) || is.matrix(x)) {
        if (nrow(x) == n) {
            return(x[keep, , drop = FALSE])
        }
        return(x)
    }
    if (is.atomic(x) && length(x) == n) {
        return(x[keep])
    }
    x
}


get_unconditional_scalar_comparison_phi <- function(group, hi, lo, y, rowid, n) {
    # For unweighted targets, differences and positive-mean log ratios match
    # Hansen–Overgaard (2024), equation (17) and Corollary 9. Ratios follow
    # from their multivariate result by the delta method; negative-mean log
    # ratios, log odds ratios, lifts, and weighted targets are extensions.
    # Prefer these analytic forms to delete-one approximations for known
    # contrasts.
    out <- get_unconditional_known_scalar_comparison_phi(
        group = group,
        hi = hi,
        lo = lo,
        y = y,
        rowid = rowid,
        n = n
    )
    if (!is.null(out)) {
        return(out)
    }

    idx <- group$idx
    ng <- length(idx)
    out <- numeric(n)
    if (ng <= 1) {
        return(out)
    }

    theta_minus <- numeric(ng)
    for (j in seq_along(idx)) {
        keep <- seq_along(idx) != j
        args <- group$args
        args <- lapply(
            args,
            subset_unconditional_delete_one_arg,
            keep = keep,
            n = ng
        )
        args$hi <- hi[idx][keep]
        args$lo <- lo[idx][keep]
        if (isTRUE(group$uses_y)) {
            args$y <- y[idx][keep]
        }
        value <- do_call(group$fun, args)
        if (length(value) != 1L || !is.finite(value)) {
            stop_sprintf(
                "`vcov = \"unconditional\"` could not linearize a scalar comparison function because a delete-one estimate was not finite."
            )
        }
        theta_minus[[j]] <- value
    }

    # Center at the mean delete-one estimate. For a nonlinear statistic, the
    # full-sample estimate need not equal that mean; centering at `theta` would
    # produce empirical influence values which do not sum to zero.
    theta_minus_mean <- mean(theta_minus)
    for (j in seq_along(idx)) {
        # n/ng converts a group-average contribution to an influence value on
        # the full-sample n^-1 sum scale used throughout.
        out[rowid[idx[j]]] <- out[rowid[idx[j]]] +
            (n / ng) * (ng - 1) * (theta_minus_mean - theta_minus[[j]])
    }
    out
}


# Exact empirical influence functions for built-in scalar averages. These are
# applications of the delta method to group means. In particular,
# `lnratioavg` matches Corollary 9 on its positive-mean domain and extends the
# same algebra to two negative means; `differenceavg` implements the empirical
# part of equation (17). Weighted variants target the corresponding weighted
# empirical distribution.
get_unconditional_known_scalar_comparison_phi <- function(
    group,
    hi,
    lo,
    rowid,
    n,
    y = NULL) {

    key <- group$fun_key
    # Issue #1803: slope averages are (weighted) means of unit-level slopes.
    # The delete-one fallback renormalized by the remaining weight, which is
    # wrong with unequal weights.
    mean_keys <- c("dydxavg", "eyexavg", "eydxavg", "dyexavg", "expdydxavg")
    mean_keys <- c(mean_keys, paste0(mean_keys, "wts"))
    supported <- c(
        "differenceavg", "differenceavgwts",
        "ratioavg", "ratioavgwts",
        "lnratioavg", "lnratioavgwts",
        "lnoravg", "lnoravgwts",
        "liftavg", "liftavgwts",
        mean_keys
    )
    if (length(key) != 1L || is.na(key) || !key %in% supported) {
        return(NULL)
    }

    idx <- group$idx
    rid <- rowid[idx]
    weighted <- endsWith(key, "wts")
    w <- if (weighted) group$args$w else rep(1, length(idx))
    if (length(w) != length(idx) || anyNA(w) || !all(is.finite(w)) || sum(w) == 0) {
        return(NULL)
    }

    if (key %in% mean_keys) {
        unit_fun <- comparison_function_dict[[sub("avg(wts)?$", "", key)]]
        args <- group$args
        args$w <- NULL
        args$hi <- hi[idx]
        args$lo <- lo[idx]
        if (isTRUE(group$uses_y)) {
            args$y <- y[idx]
        }
        args <- args[intersect(names(args), names(formals(unit_fun)))]
        u <- tryCatch(do_call(unit_fun, args), error = function(e) NULL)
        if (length(u) != length(idx) || !all(is.finite(u))) {
            return(NULL)
        }
        unit_phi <- u - sum(w * u) / sum(w)
        contribution <- n * w / sum(w) * unit_phi
        return(rowsum_unconditional(contribution, rid, n))
    }

    hi <- hi[idx]
    lo <- lo[idx]

    mean_hi <- sum(w * hi) / sum(w)
    mean_lo <- sum(w * lo) / sum(w)
    key <- sub("wts$", "", key)

    unit_phi <- switch(
        key,
        differenceavg = (hi - lo) - (mean_hi - mean_lo),
        ratioavg = {
            if (mean_lo == 0) return(NULL)
            (hi - mean_hi) / mean_lo -
                mean_hi * (lo - mean_lo) / mean_lo^2
        },
        lnratioavg = {
            ratio <- mean_hi / mean_lo
            if (
                !is.finite(mean_hi) || !is.finite(mean_lo) ||
                    mean_hi == 0 || mean_lo == 0 ||
                    !is.finite(ratio) || ratio <= 0
            ) {
                return(NULL)
            }
            (hi - mean_hi) / mean_hi - (lo - mean_lo) / mean_lo
        },
        lnoravg = {
            if (mean_hi <= 0 || mean_hi >= 1 || mean_lo <= 0 || mean_lo >= 1) {
                return(NULL)
            }
            (hi - mean_hi) / (mean_hi * (1 - mean_hi)) -
                (lo - mean_lo) / (mean_lo * (1 - mean_lo))
        },
        liftavg = {
            if (mean_lo == 0) return(NULL)
            (hi - mean_hi) / mean_lo -
                mean_hi * (lo - mean_lo) / mean_lo^2
        }
    )

    # For equal weights this multiplier is n/ng, matching 1/P(V = v) in the
    # subgroup influence function (11). With sampling weights it becomes the
    # empirical analogue n*w_i/sum(w).
    contribution <- n * w / sum(w) * unit_phi
    rowsum_unconditional(contribution, rid, n)
}


# Aggregate empirical influence values using the exact groups and weights
# recorded by the estimation plan. For an unweighted subgroup, the direct term
# is n/m * (estimate_i - subgroup_mean), matching equations (11) and (14).
# `base_phi` carries influence already created by a scalar comparison through a
# possible second aggregation stage.
get_unconditional_aggregate_phi <- function(agg, base_est, rowid, n, base_phi = NULL) {
    if (is.null(agg)) {
        return(densify_unconditional_phi(base_phi, length(base_est), n))
    }
    has_base_phi <- !is.null(base_phi) && length(base_phi$cols) > 0L

    out <- matrix(0, nrow = n, ncol = agg$n)

    for (block in agg$blocks) {
        idx_mat <- block$idx
        e <- base_est[idx_mat]
        dim(e) <- dim(idx_mat)
        rid <- rowid[idx_mat]
        dim(rid) <- dim(idx_mat)

        if (isTRUE(agg$weighted)) {
            w <- block$w
        } else {
            w <- matrix(1, nrow = nrow(idx_mat), ncol = ncol(idx_mat))
        }

        for (j in seq_along(block$cols)) {
            col <- block$cols[[j]]
            idx <- idx_mat[, j]
            ej <- e[, j]
            rj <- rid[, j]
            wj <- w[, j]
            ok <- !is.na(ej) & !is.na(wj) & wj != 0
            if (!any(ok)) {
                next
            }
            # theta and alpha replay the displayed (possibly weighted) mean.
            theta <- sum(ej[ok] * wj[ok]) / sum(wj[ok])
            alpha <- numeric(length(ej))
            alpha[ok] <- wj[ok] / sum(wj[ok])
            # Linear combinations of already-linearized scalar estimates.
            if (has_base_phi) {
                pos <- match(idx, base_phi$cols)
                # Keep NaN weights (an infinite weight gives `Inf / Inf`), as
                # the dense product did: they propagate, and `out` is zeroed
                # below.
                sel <- !is.na(pos) & (is.na(alpha) | alpha != 0)
                if (any(sel)) {
                    out[, col] <- out[, col] +
                        as.vector(base_phi$values[, pos[sel], drop = FALSE] %*% alpha[sel])
                }
            }

            # Direct empirical-distribution contribution of this average.
            ok_rowid <- ok & !is.na(rj)
            if (any(ok_rowid)) {
                contrib <- numeric(length(ej))
                contrib[ok_rowid] <- n * wj[ok_rowid] / sum(wj[ok]) * (ej[ok_rowid] - theta)
                out[, col] <- out[, col] + rowsum_unconditional(contrib[ok_rowid], rj[ok_rowid], n)
            }
        }
    }

    out[is.na(out)] <- 0
    out
}


# Propagate empirical influence values through a post-aggregation hypothesis.
# If h is the hypothesis map, the delta method gives IF(h(theta)) = H IF(theta).
apply_unconditional_hypothesis_phi <- function(
    phi,
    plan,
    pre_hypothesis_estimate,
    numderiv = list("fdforward")) {

    if (is.null(plan$hyp)) {
        return(phi)
    }

    if (is.null(plan$agg)) {
        theta <- pre_hypothesis_estimate
    } else {
        theta <- apply_plan_aggregation(plan$agg, pre_hypothesis_estimate)
    }

    # The compiled stage supplies its own derivative when it has one: an affine
    # hypothesis differentiated numerically would subtract two numbers of the
    # offset's magnitude and lose the variance to cancellation.
    res <- hypothesis_stage_pullback(plan$hyp, t(phi), at = theta)
    if (!is.null(res)) {
        return(t(res$jacobian))
    }

    H <- get_jacobian(
        func = plan$hyp$apply,
        x = theta,
        numderiv = numderiv
    )
    phi %*% t(H)
}


# Accumulate contributions that map to the same original observation. This is
# necessary for counterfactual grids, where several evaluation rows can share a
# single rowid/rowidcf and hence a single sampling unit.
rowsum_unconditional <- function(x, group, n) {
    out <- numeric(n)
    s <- rowsum(x, group, reorder = FALSE)
    idx <- as.integer(rownames(s))
    out[idx] <- s[, 1]
    out
}


# Model-coefficient influence functions ------------------------------------

# Extract the coefficient vector while rejecting aliased models, for which the
# score/bread columns cannot be put in one-to-one correspondence with beta.
get_unconditional_coef <- function(model) {
    beta <- get_coef(model)
    if (anyNA(beta)) {
        stop_sprintf("`vcov = \"unconditional\"` does not support models with aliased coefficients.")
    }
    beta
}


# Construct observation-level IF(beta). Under the sandwich convention,
# estfun() supplies estimating-function contributions and bread() supplies the
# inverse derivative matrix, so scores %*% bread is the plug-in version of
# equation (22)/(25). Model-specific branches normalize this same contract.
# Supporting models with nuisance parameters requires retaining their full
# score/bread system and, when relevant, including them in the estimand Jacobian.
get_unconditional_beta_dot <- function(model) {
    # `sandwich::estfun()` gained its `nnet::multinom()` method in 3.1-2.
    if (identical(class(model)[1], "multinom")) {
        insight::check_if_installed("sandwich", minimum_version = "3.1-2")
    } else {
        insight::check_if_installed("sandwich")
    }
    if (inherits(model, "svyglm")) {
        # Inspired by Noah Greifer's implementation in the adrftools package.
        # survey::svyglm() can save the observation-level coefficient
        # influence function when called with influence = TRUE. Reconstruct
        # the same matrix when it was not saved (the default). The factor n
        # converts survey's per-observation representation to the influence
        # convention used by the unconditional covariance calculation below.
        n <- nrow(stats::model.frame(model))
        scores <- attr(model, "influence", exact = TRUE)
        # survey pads the saved influence matrix with zero rows at na.action,
        # so it has one row per row of the original data, not per model-frame
        # row.
        na_action <- model[["na.action"]]
        if (!is.null(scores) && length(na_action) > 0 &&
            nrow(scores) == n + length(na_action)) {
            scores <- scores[-as.integer(na_action), , drop = FALSE]
        }
        if (is.null(scores)) {
            scores <- tcrossprod(
                stats::model.matrix(model) *
                    stats::residuals(model, type = "working") *
                    model$weights,
                model$naive.cov
            )
        }
        scores <- n * scores
        bread <- diag(ncol(scores))
        dimnames(bread) <- list(colnames(scores), colnames(scores))
    } else if (inherits(model, "fixest")) {
        insight::check_if_installed("fixest")
        scores <- model$scores
        bread <- tryCatch(
            fixest::bread(model),
            error = function(e) {
                msg <- paste0(
                    "`vcov = \"unconditional\"` requires model scores and a ",
                    "bread matrix. `fixest::bread()` failed for this model: %s"
                )
                stop_sprintf(
                    msg,
                    conditionMessage(e)
                )
            }
        )
    } else {
        scores <- tryCatch(
            sandwich::estfun(model),
            error = function(e) {
                msg <- paste0(
                    "`vcov = \"unconditional\"` requires a ",
                    "`sandwich::estfun()` method for models of class \"%s\". ",
                    "Original error: %s"
                )
                stop_sprintf(
                    msg,
                    class(model)[1],
                    conditionMessage(e)
                )
            }
        )
        # For noncanonical GLMs, sandwich::bread.glm() uses the Fisher/IRLS
        # sensitivity and omits the residual-dependent derivative term in
        # Hansen--Overgaard equation (21). The resulting unconditional
        # variance is asymptotically justified when the conditional mean is
        # correctly specified, but is not fully robust to mean
        # misspecification. Supporting that case would require an empirical
        # Jacobian of the actual GLM score equations, including offsets, prior
        # weights, and dispersion conventions.
        # `multinom` and `polr` breads are recomputed below, so a failure of
        # `sandwich::bread()` (e.g., a Hessian which is not finite) is not
        # fatal for them.
        own_bread <- isTRUE(class(model)[1] %in% c("multinom", "polr"))
        bread <- tryCatch(
            sandwich::bread(model),
            error = function(e) {
                if (own_bread) {
                    return(NULL)
                }
                msg <- paste0(
                    "`vcov = \"unconditional\"` requires a ",
                    "`sandwich::bread()` method for models of class \"%s\". ",
                    "Original error: %s"
                )
                stop_sprintf(
                    msg,
                    class(model)[1],
                    conditionMessage(e)
                )
            }
        )
    }

    if (!inherits(model, c("svyglm", "fixest"))) {
        scores <- weight_unconditional_multinom_scores(model, scores)
        bread <- rescale_unconditional_bread(model, bread, n_rows = nrow(scores))
        if (identical(class(model)[1], "multinom")) {
            bread <- get_unconditional_multinom_bread(model, scores) %||% bread
        } else if (identical(class(model)[1], "polr")) {
            bread <- get_unconditional_polr_bread(model, scores) %||% bread
        }
        if (is.null(bread)) {
            stop_sprintf(
                "`vcov = \"unconditional\"` could not compute a bread matrix for this `%s` model: its Hessian is not finite or cannot be inverted.",
                class(model)[1]
            )
        }
    }

    # With two outcome levels, `nnet::multinom()` has one equation, and
    # `estfun()` prefixes its columns with the second level (`yes:x`), unlike
    # `coef()` and `vcov()`.
    if (inherits(model, "multinom") && length(model[["lev"]]) == 2L) {
        prefix <- paste0(model[["lev"]][2], ":")
        strip <- function(cols) {
            has_prefix <- startsWith(cols, prefix)
            cols[has_prefix] <- substring(cols[has_prefix], nchar(prefix) + 1L)
            cols
        }
        colnames(scores) <- strip(colnames(scores))
        if (!is.null(colnames(bread)) && !is.null(rownames(bread))) {
            dimnames(bread) <- list(strip(rownames(bread)), strip(colnames(bread)))
        }
    }

    beta <- get_unconditional_coef(model)
    if (is.null(names(beta)) || anyNA(names(beta)) || any(names(beta) == "")) {
        stop_sprintf("`vcov = \"unconditional\"` requires named model coefficients.")
    }
    if (!isTRUE(checkmate::check_matrix(scores, min.rows = 1, min.cols = 1))) {
        stop_sprintf(
            "`vcov = \"unconditional\"` could not extract a valid score matrix for this model."
        )
    }
    # `sandwich::meatCL()` defines k as the number of estimating-function
    # columns. Preserve that dimension before selecting the coefficients used
    # by the target Jacobian. This is intentionally distinct from the `df`
    # value used for t or normal inference in the calling function.
    score_dimension <- ncol(scores)
    if (!isTRUE(checkmate::check_matrix(bread, nrows = ncol(scores), ncols = ncol(scores)))) {
        stop_sprintf(
            "`vcov = \"unconditional\"` could not extract a valid bread matrix for this model."
        )
    }
    if (is.null(colnames(scores)) && ncol(scores) == length(beta)) {
        colnames(scores) <- names(beta)
    }
    if (is.null(colnames(bread)) && ncol(bread) == length(beta)) {
        colnames(bread) <- names(beta)
    }
    if (is.null(rownames(bread)) && nrow(bread) == length(beta)) {
        rownames(bread) <- names(beta)
    }

    cols <- names(beta)
    missing_scores <- setdiff(cols, colnames(scores))
    missing_bread_rows <- setdiff(cols, rownames(bread))
    missing_bread_cols <- setdiff(cols, colnames(bread))
    if (length(missing_scores) > 0 || length(missing_bread_rows) > 0 || length(missing_bread_cols) > 0) {
        missing <- unique(c(missing_scores, missing_bread_rows, missing_bread_cols))
        msg <- paste0(
            "`vcov = \"unconditional\"` could not align model coefficients ",
            "with the score and bread matrices. Missing columns: %s."
        )
        stop_sprintf(msg, paste(missing, collapse = ", "))
    }

    scores <- scores[, cols, drop = FALSE]
    bread <- bread[cols, cols, drop = FALSE]
    out <- scores %*% bread
    attr(out, "score_dimension") <- score_dimension
    out
}


# Every row of the model data is a unit here, rows with zero weight included,
# so the bread must be n_rows times the inverse Hessian. `sandwich::bread()`
# scales by the number of rows with nonzero weight for `lm` and `glm`, and by
# the sum of the weights for `polr`. With zero weights, the first gives
# standard errors which disagree with a fit that drops those rows; with
# weights which do not sum to the number of rows, the second gives standard
# errors which depend on the scale of the weights. Rescale both to n_rows.
# WeightIt's and `multinom`'s breads already count every row.
rescale_unconditional_bread <- function(model, bread, n_rows) {
    if (is.null(bread)) {
        return(NULL)
    }
    cls <- class(model)[1]
    n_bread <- if (cls %in% c("lm", "glm")) {
        model[["rank"]] + model[["df.residual"]]
    } else if (identical(cls, "polr")) {
        model[["n"]]
    }
    if (!isTRUE(is.numeric(n_bread) && length(n_bread) == 1L &&
        is.finite(n_bread) && n_bread > 0)) {
        return(bread)
    }
    bread * n_rows / n_bread
}


# `sandwich::bread()` for `nnet::multinom()` is n times `vcov()`, which inverts
# the Hessian with `MASS::ginv()`. Its relative tolerance drops directions
# when predictors are on very different scales (e.g., income in dollars), and
# the standard errors collapse. Build the Hessian of the multinomial
# log-likelihood directly, equilibrate it to a unit diagonal, and invert. The
# blocks follow the columns of `sandwich::estfun()`: one block of model-matrix
# columns per outcome level after the first. Return NULL, and keep
# `sandwich`'s bread, when this fails.
get_unconditional_multinom_bread <- function(model, scores) {
    X <- tryCatch(stats::model.matrix(model), error = function(e) NULL)
    P <- tryCatch(as.matrix(stats::fitted(model)), error = function(e) NULL)
    lev <- model[["lev"]]
    if (is.null(X) || is.null(P) || length(lev) < 2L || nrow(X) != nrow(scores)) {
        return(NULL)
    }
    if (ncol(P) == 1L) {
        P <- cbind(1 - P, P)
    }
    n_lev <- length(lev)
    k <- ncol(X)
    if (ncol(P) != n_lev || nrow(P) != nrow(X) || ncol(scores) != (n_lev - 1L) * k) {
        return(NULL)
    }
    w <- model[["weights"]]
    w <- if (is.null(w)) rep(1, nrow(X)) else as.numeric(w)
    H <- matrix(0, ncol(scores), ncol(scores))
    for (a in 2:n_lev) {
        ia <- (a - 2L) * k + seq_len(k)
        for (b in a:n_lev) {
            ib <- (b - 2L) * k + seq_len(k)
            v <- w * P[, a] * ((a == b) - P[, b])
            block <- crossprod(X * v, X)
            H[ia, ib] <- block
            H[ib, ia] <- t(block)
        }
    }
    invert_unconditional_hessian(H, n = nrow(X), names = colnames(scores))
}


# n times the inverse of the information matrix `H` (minus the Hessian of the
# log-likelihood), after equilibrating `H` to a unit diagonal so that
# parameters on very different scales do not make it look singular. NULL when
# `H` cannot be inverted.
invert_unconditional_hessian <- function(H, n, names) {
    d <- sqrt(diag(H))
    if (!all(is.finite(d)) || any(d <= 0)) {
        return(NULL)
    }
    inv <- tryCatch(solve(H / tcrossprod(d)), error = function(e) NULL)
    if (is.null(inv)) {
        return(NULL)
    }
    out <- n * inv / tcrossprod(d)
    dimnames(out) <- list(names, names)
    out
}


# `sandwich::bread()` for `MASS::polr()` is n times `vcov()`, from the Hessian
# `optim()` computes by finite differences with steps that ignore the scale of
# each parameter. With a predictor on a large scale, `vcov()` is wrong, or not
# finite. Compute the Hessian of the cumulative-link log-likelihood
# analytically instead. With u = zeta_y - eta and l = zeta_{y-1} - eta, the
# probability of the observed level is F(u) - F(l), and both are linear in
# the parameters (the coefficients, then the cutpoints, as in
# `sandwich::estfun()`). Return NULL, and keep `sandwich`'s bread, when this
# fails.
get_unconditional_polr_bread <- function(model, scores) {
    link <- switch(model[["method"]],
        logistic = list(
            p = stats::plogis,
            d = stats::dlogis,
            dd = function(z) stats::dlogis(z) * (1 - 2 * stats::plogis(z))),
        probit = list(
            p = stats::pnorm,
            d = stats::dnorm,
            dd = function(z) -z * stats::dnorm(z)),
        cloglog = list(
            p = function(z) -expm1(-exp(z)),
            d = function(z) exp(z - exp(z)),
            dd = function(z) exp(z - exp(z)) * (1 - exp(z))),
        cauchit = list(
            p = stats::pcauchy,
            d = stats::dcauchy,
            dd = function(z) -2 * z / (pi * (1 + z^2)^2)),
        NULL)
    mf <- tryCatch(stats::model.frame(model), error = function(e) NULL)
    X <- tryCatch(stats::model.matrix(model), error = function(e) NULL)
    zeta <- model[["zeta"]]
    if (is.null(link) || is.null(mf) || is.null(X) || is.null(zeta)) {
        return(NULL)
    }
    X <- X[, colnames(X) != "(Intercept)", drop = FALSE]
    y <- as.integer(stats::model.response(mf))
    beta <- model[["coefficients"]]
    n <- nrow(X)
    k <- ncol(X)
    m <- length(zeta)
    if (length(y) != n || nrow(scores) != n || ncol(scores) != k + m || length(beta) != k) {
        return(NULL)
    }
    w <- stats::model.weights(mf)
    w <- if (is.null(w)) rep(1, n) else as.numeric(w)
    eta <- if (k > 0L) drop(X %*% beta) else rep(0, n)

    # Rows of du/dtheta and dl/dtheta; zero at the open ends, where F is
    # constant.
    U <- L <- matrix(0, n, k + m)
    upper <- y <= m
    lower <- y > 1L
    if (k > 0L) {
        U[upper, seq_len(k)] <- -X[upper, , drop = FALSE]
        L[lower, seq_len(k)] <- -X[lower, , drop = FALSE]
    }
    U[cbind(which(upper), k + y[upper])] <- 1
    L[cbind(which(lower), k + y[lower] - 1L)] <- 1
    u <- l <- rep(0, n)
    u[upper] <- zeta[y[upper]] - eta[upper]
    l[lower] <- zeta[y[lower] - 1L] - eta[lower]
    Fu <- ifelse(upper, link$p(u), 1)
    Fl <- ifelse(lower, link$p(l), 0)
    fu <- ifelse(upper, link$d(u), 0)
    fl <- ifelse(lower, link$d(l), 0)
    ddu <- ifelse(upper, link$dd(u), 0)
    ddl <- ifelse(lower, link$dd(l), 0)
    prob <- Fu - Fl
    if (!all(is.finite(prob)) || any(prob <= 0)) {
        return(NULL)
    }
    # d2 log p = (f'(u) U U' - f'(l) L L') / p - g g', with g = (f(u) U - f(l) L) / p
    G <- (U * fu - L * fl) / prob
    H <- crossprod(G * w, G) -
        crossprod(U * (w * ddu / prob), U) +
        crossprod(L * (w * ddl / prob), L)
    invert_unconditional_hessian(H, n = n, names = colnames(scores))
}


# `sandwich::estfun()` for `nnet::multinom()` reads the weights from the model
# frame, but `model.frame.multinom()` rebuilds the frame without them when it
# was not stored with `model = TRUE`, and the scores come out unweighted. Apply
# the weights in that case only, so that they are never applied twice.
weight_unconditional_multinom_scores <- function(model, scores) {
    if (!identical(class(model)[1], "multinom")) {
        return(scores)
    }
    wts <- model[["weights"]]
    if (is.null(wts) || length(wts) != nrow(scores)) {
        return(scores)
    }
    wts <- as.numeric(wts)
    if (all(wts == 1)) {
        return(scores)
    }
    frame_wts <- tryCatch(
        stats::model.weights(stats::model.frame(model)),
        error = function(e) NULL
    )
    if (!is.null(frame_wts)) {
        return(scores)
    }
    scores * wts
}


# Covariance assembly -------------------------------------------------------

# Convert the n by q influence matrix into the q by q covariance of q
# estimators. IID inference uses sum_i Phi_i Phi_i' / n^2. Clustered inference
# first sums Phi within clusters, which retains arbitrary within-cluster
# dependence before taking the cross-product. Survey designs use the design's
# own variance estimator; see get_unconditional_vcov_survey().
get_unconditional_vcov <- function(Phi, inputs) {
    n <- inputs$n
    correction <- get_unconditional_correction(inputs)
    if (!is.null(inputs$design)) {
        return(get_unconditional_vcov_survey(Phi / n, inputs$design, inputs$na_action) * correction)
    }
    if (!is.null(inputs$vcov$cluster)) {
        S <- rowsum(Phi, inputs$vcov$cluster, reorder = FALSE)
        return(crossprod(S) / n^2 * correction)
    }
    crossprod(Phi) / n^2 * correction
}


# Design-based covariance for svyglm models, given the n by q matrix `z` of
# influence values on the scale of a total (i.e., Phi / n, so that each
# estimate is linearized as sum_i z_i). Following Binder (1983), the variance
# of such an estimator is the design variance of an estimated total of z_i.
# The i.i.d. cross-product sum_i z_i z_i' is that variance only for a
# with-replacement design with one unit per PSU and no strata; it ignores
# clustering, stratification, finite population corrections, and calibration.
# Dividing z by the sampling weights and totaling it as a set of design
# variables with svytotal() lets survey choose the estimator for the design:
# svyrecvar() for linearization designs (including calibrated and PPS designs)
# and the replicate weights for replicate-weight designs. Adapted from
# .svyglm_vcov() in the adrftools package.
get_unconditional_vcov_survey <- function(z, design, na_action = NULL) {
    insight::check_if_installed("survey")
    w <- if (inherits(design, "svyrep.design")) {
        stats::weights(design, "sampling")
    } else {
        stats::weights(design)
    }
    # Calibrated, post-stratified, raked, and PPS designs cannot drop rows, so
    # svyglm() keeps rows with missing model data at weight zero. Pad z with
    # zero rows at those positions, as survey does in svy.varcoef().
    if (length(na_action) > 0 && length(w) == nrow(z) + length(na_action)) {
        z_full <- matrix(0, nrow = length(w), ncol = ncol(z))
        z_full[-as.integer(na_action), ] <- z
        z <- z_full
    }
    if (length(w) != nrow(z)) {
        msg <- paste0(
            "`vcov = \"unconditional\"` could not match the survey design to the ",
            "model data: the design has %d observations, but the model data have %d rows."
        )
        stop_sprintf(msg, length(w), nrow(z))
    }

    # Units outside the domain of a subsetted design have zero weight and
    # contribute nothing to the totals.
    z <- z / w
    z[w == 0, ] <- 0

    # Pass the matrix itself rather than appending columns to
    # design$variables: two-phase designs read their variables from the
    # phase-1 sample, and appended columns could collide with user columns.
    V <- survey::svytotal(z, design = design)
    matrix(stats::vcov(V), nrow = ncol(z), ncol = ncol(z))
}


# Apply the conventional sandwich-style finite-sample corrections after
# constructing the asymptotic plug-in covariance. The model correction and
# cluster-count correction are separate: HC0 omits the former, while clustered
# HC0 still follows sandwich::vcovCL()'s default `cadjust = TRUE` behavior.
# These multipliers are API conventions for the complete target influence
# function, not finite-sample corrections derived by Hansen and Overgaard.
get_unconditional_correction <- function(inputs) {
    clustered <- !is.null(inputs$vcov$cluster)
    n <- inputs$n
    cluster_adjustment <- 1
    if (clustered) {
        G <- length(unique(inputs$vcov$cluster))
        if (G < 2) stop_sprintf("Cluster-robust unconditional variance requires at least two clusters.")
        cluster_adjustment <- G / (G - 1)
    }
    if (inputs$vcov$type == "HC0") {
        return(cluster_adjustment)
    }
    k <- inputs$k
    if (
        length(k) != 1L ||
            !is.numeric(k) ||
            !is.finite(k) ||
            k < 1 ||
            k != as.integer(k)
    ) {
        stop_sprintf("`vcov = \"unconditional\"` could not determine the dimension of the model estimating-function system required for `type = \"HC1\"`.")
    }
    if (n <= k) {
        stop_sprintf("`vcov = \"unconditional\"` requires more observations than model estimating functions for `type = \"HC1\"`. Use `vcovUnconditional(type = \"HC0\")` to omit the model degrees-of-freedom correction.")
    }
    if (clustered) {
        return(cluster_adjustment * ((n - 1) / (n - k)))
    }
    n / (n - k)
}


# Output propagation --------------------------------------------------------

# Decide whether finite degrees of freedom should be copied into the displayed
# estimates. The value itself is inherited from the user-facing function and is
# deliberately not computed by the unconditional variance machinery.
unconditional_df_has_finite <- function(df) {
    is.numeric(df) && any(is.finite(df))
}


# Apply the multivariate delta method after a user-requested transformation.
transform_function <- function(transform) {
    if (is.function(transform)) {
        return(transform)
    }
    if (is.null(transform) || is.null(transform[[1]])) {
        return(NULL)
    }
    transform[[1]]
}


# Issue #1803: backtransform() moves estimates to the transformed scale, so the
# stored jacobian must follow, or vcov() and hypotheses() pair transformed
# estimates with an untransformed covariance. With elementwise transforms,
# which endpoint-transformed confidence intervals already assume, the
# transform's jacobian is diagonal: scale each row of J by g'(estimate).
# When the derivative is not finite, block covariance-based inference rather
# than return wrong or NaN standard errors.
update_jacobian_transform <- function(mfx, estimate, transform) {
    transform <- transform_function(transform)
    J <- mfx@jacobian
    if (is.null(transform) || is.null(J) || is.null(estimate)) {
        return(mfx)
    }
    # the unconditional path already transformed the covariance matrix
    vcov_type <- tryCatch(mfx@vcov_type, error = function(e) "")
    if (isTRUE(grepl("^Unconditional", vcov_type))) {
        return(mfx)
    }
    estimate <- as.numeric(estimate)
    if (!isTRUE(nrow(J) == length(estimate))) {
        return(mfx)
    }

    g <- function(x) {
        out <- tryCatch(suppressWarnings(as.numeric(transform(x))), error = function(e) NULL)
        if (length(out) != length(x)) rep(NA_real_, length(x)) else out
    }
    h <- .Machine$double.eps^(1 / 3) * pmax(abs(estimate), 1)
    h <- (estimate + h) - estimate
    d <- (g(estimate + h) - g(estimate - h)) / (2 * h)
    # the central step can leave the domain (e.g., log near zero)
    bad <- !is.finite(d)
    if (any(bad)) {
        d[bad] <- ((g(estimate + h) - g(estimate)) / h)[bad]
    }

    # A transform which is not elementwise (e.g., centering) has no diagonal
    # jacobian: shifting some estimates must leave the others unchanged.
    # Splitting the positions on each binary digit, both ways, shifts every
    # estimate at least once without each of the others. The shifts differ in
    # size, so that those of a contrast (e.g., `x[1] - x[2]`) do not cancel,
    # and go both ways: the minimum of tied estimates moves only downward.
    g0 <- g(estimate)
    n <- length(estimate)
    shift <- h * (1 + abs(sin(seq_len(n))))
    splits <- lapply(seq_len(ceiling(log2(max(n, 1)))), function(digit) {
        bitwAnd(seq_len(n) - 1L, bitwShiftL(1L, digit - 1L)) > 0L
    })
    splits <- c(splits, lapply(splits, `!`))
    for (moved in splits) {
        up <- down <- estimate
        up[moved] <- up[moved] + shift[moved]
        down[moved] <- down[moved] - shift[moved]
        if (!identical(g(up)[!moved], g0[!moved]) || !identical(g(down)[!moved], g0[!moved])) {
            mfx@jacobian <- NULL
            mfx@inference_unavailable <- paste(
                "Covariance-based inference is unavailable because the `transform`",
                "function is not elementwise: each transformed estimate must depend",
                "on its own estimate only. Specify `hypothesis` in the original call",
                "instead of transforming the estimates."
            )
            return(mfx)
        }
    }

    # rows without an estimate (e.g., a missing prediction) stay missing
    missing <- is.na(estimate)
    if (all(is.finite(d[!missing]))) {
        d[missing] <- NA_real_
        mfx@jacobian <- J * d
    } else {
        mfx@jacobian <- NULL
        mfx@inference_unavailable <- paste(
            "Covariance-based inference is unavailable because the `transform`",
            "function could not be differentiated at every estimate. Specify",
            "`hypothesis` in the original call, or use `type = \"response\"`",
            "instead of transforming the estimates."
        )
    }
    mfx
}


# If g maps the estimate vector to a transformed vector and H is its Jacobian,
# this replaces V with H V H'. The saved unconditional covariance must be
# transformed here because finalize_estimates() otherwise transforms only the
# displayed estimates and standard errors.
update_unconditional_vcov_transform <- function(mfx, estimate, transform) {
    vcov_type <- tryCatch(mfx@vcov_type, error = function(e) "")
    if (!isTRUE(grepl("^Unconditional", vcov_type))) {
        return(mfx)
    }

    if (!is.function(transform)) {
        if (is.null(transform[[1]])) {
            return(mfx)
        }
        transform <- transform[[1]]
    }

    if (is.null(estimate)) {
        return(mfx)
    }

    V <- mfx@vcov_model
    if (!isTRUE(checkmate::check_matrix(V, mode = "numeric"))) {
        return(mfx)
    }
    if (nrow(V) != ncol(V) || length(estimate) != nrow(V)) {
        stop_sprintf(
            "Internal error: unconditional vcov has %d rows but the transformed estimates have length %d.",
            nrow(V),
            length(estimate)
        )
    }

    estimate <- as.numeric(estimate)
    if (anyNA(estimate) || !all(is.finite(estimate))) {
        msg <- paste0(
            "`vcov = \"unconditional\"` cannot transform the saved covariance ",
            "matrix when pre-transform estimates are non-finite."
        )
        stop_sprintf(msg)
    }

    transform_checked <- function(x) {
        out <- transform(x)
        if (!is.numeric(out) || length(out) != length(x)) {
            stop_sprintf(
                "The `transform` function must return a numeric vector with the same length as its input."
            )
        }
        as.numeric(out)
    }

    H <- tryCatch(
        get_jacobian(transform_checked, estimate, mfx@numderiv %||% list("fdforward")),
        error = function(e) {
            stop_sprintf(
                "`vcov = \"unconditional\"` could not numerically differentiate the `transform` function: %s",
                conditionMessage(e)
            )
        }
    )
    if (!identical(dim(H), c(length(estimate), length(estimate))) || anyNA(H) || !all(is.finite(H))) {
        stop_sprintf(
            "`vcov = \"unconditional\"` could not compute a finite transform Jacobian."
        )
    }

    V <- H %*% V %*% t(H)
    V <- (V + t(V)) / 2
    dimnames(V) <- dimnames(mfx@vcov_model)
    mfx@vcov_model <- V
    mfx@jacobian <- diag(nrow(V))
    mfx
}
