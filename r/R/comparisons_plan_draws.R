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
comparison_fast_path_draws <- function(call, hi, lo, n_out, y = NULL) {
    key <- call$fun_key
    if (!is.character(key) || length(key) != 1L) return(NULL)
    entry <- comparison_registry[[key]]
    fun <- entry$draw_fun
    if (is.null(fun)) return(NULL)
    if ("y" %in% entry$arguments && !identical(dim(y), dim(hi))) return(NULL)
    expected <- if (entry$reduction == "unit") call$n else 1L
    if (n_out != expected) return(NULL)

    # Plain row vectors recycle down each column. Leave class-specific
    # arithmetic and irregular lengths to the per-draw evaluator.
    for (arg in entry$draw_args) {
        v <- call$args[[arg]]
        if (!is.numeric(v) || is.object(v) || !is.null(dim(v)) ||
            !length(v) %in% c(1L, nrow(hi))) return(NULL)
        if (arg == "w" && (length(v) != nrow(hi) || !all(is.finite(v)))) return(NULL)
    }
    check_comparison_domain(call, hi, lo, y)
    out <- fun(hi, lo, call$args$eps, call$args$x, call$args$w, y)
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

    fast <- comparison_fast_path_draws(g, hi, lo, n_out, y)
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
