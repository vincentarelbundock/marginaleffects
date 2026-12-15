# Comparison stage of the plan applied to posterior draws.
#
# Models with posterior draws (brms, rstanarm, dbarts, MCMCglmm, ...) use the
# very same plan as point estimates: the comparison groups are recorded once
# by comparison_plan_record_groups() and then evaluated on n_pred x ndraws
# matrices of predictions. The helpers below evaluate one recorded group on
# such matrices, using closed forms of the built-in comparison functions where
# possible and falling back to one call per draw otherwise.

# Apply matrix-compatible built-ins once across all draws. Return NULL for
# unsupported shapes so the caller can evaluate each draw separately.
comparison_fast_path_draws <- function(call, hi, lo, n_out) {
    key <- call$fun_key
    rowwise <- c("difference", "ratio", "lnratio", "lift", "dydx", "expdydx")
    if (n_out == call$n && isTRUE(key %in% rowwise)) {
        fun <- comparison_function_dict[[key]]
    } else if (n_out == 1L && isTRUE(key %in% names(comparison_draw_means))) {
        fun <- comparison_draw_means[[key]]
    } else {
        return(NULL)
    }

    if ("eps" %in% names(formals(fun))) {
        eps <- call$args$eps
        if (!length(eps) %in% c(1L, nrow(hi))) return(NULL)
        out <- fun(hi, lo, eps)
    } else {
        out <- fun(hi, lo)
    }
    dim(out) <- c(n_out, ncol(hi))
    if (anyNA(out)) {
        idx <- which(colSums(is.na(out)) > 0L)[[1]]
        comparison_validate_result(out[, idx], call$n)
    }
    out
}


# Matrix version of comparison_plan_group_eval(): `hi`, `lo`, and `y` are
# matrices with one column per draw. Built-in comparisons with a closed form
# are applied to every column at once; anything else is applied column by
# column, validating each draw like the point-estimate path.
comparison_plan_group_eval_draws <- function(g, hi, lo, y) {
    hi <- hi[g$idx, , drop = FALSE]
    lo <- lo[g$idx, , drop = FALSE]
    if (isTRUE(g$uses_y)) {
        y <- y[g$idx, , drop = FALSE]
    }
    n_out <- length(g$out_idx)
    if (is.null(g$n)) g$n <- length(g$idx)

    fast <- comparison_fast_path_draws(g, hi, lo, n_out)
    if (!is.null(fast)) return(fast)

    cols <- lapply(seq_len(ncol(hi)), function(i) {
        con <- comparison_call_value(
            call = g,
            hi = hi[, i],
            lo = lo[, i],
            y = if (isTRUE(g$uses_y)) y[, i] else NULL
        )
        if (length(con) != n_out) {
            stop_sprintf("Internal error: comparison plan group changed shape.")
        }
        con
    })
    matrix(unlist(cols, use.names = FALSE), nrow = n_out)
}
