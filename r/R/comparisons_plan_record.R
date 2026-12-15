# Issue #1803: with no estimable comparison, report it rather than fail an
# internal consistency check on an empty result.
stop_all_comparisons_missing <- function() {
    stop_sprintf(
        "All the comparisons are missing (NA). This can happen when the model cannot estimate the predictions for the counterfactual data, for example with a rank-deficient model and `rankdeficient = \"NA\"`."
    )
}


comparison_plan_record_groups <- function(
    out,
    idx,
    context,
    plan,
    point = NULL,
    preserve_order = FALSE) {
    # `preserve_order = TRUE` keeps output rows in the order of their first
    # source row instead of sorting them by group. Posterior-draws models
    # have always reported comparisons in that order.
    #
    # `point` optionally supplies the hi/lo/y vectors (aligned with the rows
    # of `out`) on which the plan is recorded. Models with posterior draws use
    # it to record the plan on a summary of the draws, because their
    # `predicted_*` columns are not meaningful point predictions.
    if (is.null(point)) {
        point <- list(hi = out$predicted_hi, lo = out$predicted_lo, y = out$predicted)
    }

    # Both operands decide missingness symmetrically: a finite lo with a
    # missing hi is just as uncomputable as the reverse, and letting it
    # through surfaced later as a misleading complaint about the user's
    # comparison function.
    keep_mask <- !is.na(out$predicted_lo) & !is.na(out$predicted_hi)
    # Drop unmapped rows before a comparison can average them into a group.
    covered <- covered_by_rows(out)
    na_keep <- if (!is.null(covered)) {
        covered[keep_mask[covered]]
    } else if (!all(keep_mask)) {
        which(keep_mask)
    }
    if (!is.null(na_keep)) {
        if (!length(na_keep)) stop_all_comparisons_missing()
        out <- out[na_keep]
    }

    idx <- intersect(idx, colnames(out))
    n_out <- nrow(out)
    group_rows <- plan_group_rows(out, idx, preserve_order)$rows
    n_groups <- length(group_rows)
    plan_groups <- vector("list", n_groups)
    out_rows <- vector("list", n_groups)
    estimates <- vector("list", n_groups)
    out_wts <- vector("list", n_groups)
    n_comp <- 0L

    for (j in seq_len(n_groups)) {
        rows <- group_rows[[j]]
        n <- length(rows)
        group_wts <- out$marginaleffects_wts_internal[rows]
        source_rows <- if (is.null(na_keep)) rows else na_keep[rows]
        call <- comparison_call(
            hi = point$hi[source_rows],
            lo = point$lo[source_rows],
            y = point$y[source_rows],
            n = n,
            term = out$term[rows[1L]],
            wts = group_wts,
            tmp_idx = out$tmp_idx[rows],
            context = context
        )
        # A scalar represents the whole group. Carry its total weight so
        # subsequent averages do not depend on the first row's weight.
        size <- length(call$value)
        call$scalar <- size == 1L
        out_rows[[j]] <- if (call$scalar) rows[1L] else rows
        out_wts[[j]] <- if (call$scalar) sum(group_wts) else group_wts
        estimates[[j]] <- call$value
        call$value <- NULL
        call$idx <- source_rows
        call$out_idx <- if (call$scalar) n_comp + 1L else seq.int(n_comp + 1L, n_comp + size)
        n_comp <- n_comp + size
        plan_groups[[j]] <- call
    }

    # Validated comparison functions return either one value or one per row.
    # Only a scalar for a multi-row group changes the output layout.
    reduced <- n_comp < n_out
    positions <- unlist(out_rows, use.names = FALSE)
    out <- out[positions]
    if (reduced && "marginaleffects_wts_internal" %in% colnames(out)) {
        data.table::set(out, j = "marginaleffects_wts_internal", value = unlist(out_wts, use.names = FALSE))
    }
    data.table::set(out, j = "estimate", value = unlist(estimates, use.names = FALSE))

    order_store <- NULL
    if (isTRUE(preserve_order)) {
        ord <- order(positions)
        if (!identical(ord, seq_along(ord))) {
            out <- out[ord]
            order_store <- ord
        }
    }
    out[, tmp_idx := NULL]

    if (reduced) {
        keep_cols <- c(
            idx,
            grep(
                "^estimate$|^contrast|^group$|^term$|^marginaleffects_wts_internal$",
                colnames(out),
                value = TRUE
            )
        )
        keep_cols <- unique(intersect(keep_cols, colnames(out)))
        out <- subset(out, select = keep_cols)
    }

    est_keep <- if (anyNA(out$estimate)) which(!is.na(out$estimate)) else NULL
    if (!is.null(est_keep)) {
        if (!length(est_keep)) stop_all_comparisons_missing()
        out <- out[est_keep]
    }

    plan <- c(plan, list(
        groups = plan_groups,
        n_comp = n_comp,
        keep = compose_rows(order_store, est_keep),
        agg = NULL,
        hyp = NULL
    ))
    list(out = out, plan = plan)
}


# Older plans indexed groups into a filtered, sorted prediction vector.
# New groups address the original prediction rows directly.
comparison_groups <- function(plan) {
    rows <- plan$input_rows %||% compose_rows(plan$na_keep, plan$perm)
    if (is.null(rows)) return(plan$groups)
    lapply(plan$groups, function(g) {
        g$idx <- rows[g$idx]
        g
    })
}


comparison_plan_apply <- function(plan, hi, lo, y = NULL) {
    plan_apply_stages(plan, list(hi = hi, lo = lo, or = y))$post
}


# Accept vectors of point predictions or matrices of posterior draws; the result has one element (row) per comparison estimate.
comparison_plan_apply_groups <- function(plan, hi, lo, y = NULL) {
    stopifnot(plan_nrow(hi) == plan$n_pred)
    stopifnot(plan_nrow(lo) == plan$n_pred)
    groups <- comparison_groups(plan)
    if (is.matrix(hi)) {
        est <- matrix(NA_real_, nrow = plan$n_comp, ncol = ncol(hi))
        for (g in groups) {
            est[g$out_idx, ] <- comparison_plan_group_eval_draws(g, hi = hi, lo = lo, y = y)
        }
    } else {
        est <- numeric(plan$n_comp)
        for (g in groups) {
            est[g$out_idx] <- comparison_plan_group_eval(g, hi = hi, lo = lo, y = y)
        }
    }
    plan_output_rows(plan, est)
}


comparison_plan_predict <- function(.plan, model_perturbed, ...) {
    plan_predict(.plan, model_perturbed, ...)
}


# Apply one comparison-plan group's function to its slice of `hi`, `lo`, and
# (optionally) `y`, checking that the output has the planned length.
comparison_plan_group_eval <- function(g, hi, lo, y) {
    con <- comparison_eval(g, hi[g$idx], lo[g$idx], y[g$idx])
    if (length(con) != length(g$out_idx)) {
        stop_sprintf("Internal error: comparison plan group changed shape.")
    }
    con
}
