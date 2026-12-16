predict_joint_pair <- function(model, lo, hi, type, dots) {
    # Predict both grids together so brms samples new levels only once.
    grids <- list(both = rbindlist(list(lo, hi)))
    pred_both <- predict_inputs(model, grids, type, dots)$both
    rows <- prediction_rows(pred_both) %||% seq_len(nrow(pred_both))
    low <- rows <= nrow(lo)

    draws <- attr(pred_both, "posterior_draws")
    subset_predictions <- function(keep, offset) {
        pred <- pred_both[keep, .(group, estimate), drop = FALSE]
        attr(pred, "marginaleffects_rows") <- rows[keep] - offset
        attr(pred, "posterior_draws") <- draws[keep, , drop = FALSE]
        pred
    }
    list(lo = subset_predictions(low, 0L), hi = subset_predictions(!low, nrow(lo)))
}


comparison_subset_newdata <- function(newdata, idx) {
    if (!is.data.frame(newdata) && !is.matrix(newdata)) {
        return(newdata)
    }
    if (
        anyNA(idx) ||
            any(idx < 1L) ||
            any(idx > nrow(newdata))
    ) {
        stop_sprintf("Internal error: comparison rows could not be aligned with `newdata`.")
    }
    newdata[idx, , drop = FALSE]
}


comparison_call <- function(hi, lo, y, n, term, wts, tmp_idx, context) {
    if (n == 0 || length(hi) == 0) {
        return(list(
            value = numeric(0),
            n = n,
            fun = NULL,
            fun_key = NULL,
            args = list(),
            uses_y = FALSE
        ))
    }

    tn <- term[1]
    key <- if (isTRUE(context$cross)) 1L else tn
    variable <- context$variables[[key]]
    fun <- variable[["function"]]
    fun_formals <- variable[["arguments"]] %||% names(formals(fun))

    args <- list(
        "eps" = context$variables[[tn]]$eps,
        "w" = wts
    )

    # A comparison is evaluated one term/group at a time. Pass only the
    # matching rows to functions which request `newdata`; otherwise grouped
    # comparisons receive a full data frame alongside shorter hi/lo vectors.
    if ("newdata" %in% fun_formals) {
        args[["newdata"]] <- comparison_subset_newdata(context$newdata, tmp_idx)
    }

    if ("x" %in% fun_formals) args[["x"]] <- context$elasticities[[tn]][tmp_idx]
    args <- args[names(args) %in% fun_formals]

    call <- list(
        n = n,
        fun = fun,
        fun_key = variable[["fun_key"]],
        args = args,
        uses_y = "y" %in% fun_formals
    )
    call$value <- comparison_call_value(call, hi, lo, y)
    call
}


# Validate at the point where the operation applies, before taking logs or
# dividing. Perturbed predictions replay comparison_eval() directly.
check_comparison_domain <- function(call, hi, lo, y) {
    entry <- comparison_registry[[call$fun_key %||% NA_character_]]
    if (is.null(entry$domain)) return(invisible(NULL))
    w <- call$args[["w"]]
    if (entry$reduction == "inputs") {
        reduce <- if (is.matrix(hi)) {
            if (is.null(w)) colMeans else function(z) weighted_columns(z, w)
        } else {
            if (is.null(w)) mean else function(z) stats::weighted.mean(z, w)
        }
        hi <- reduce(hi)
        lo <- reduce(lo)
    }
    problem <- entry$domain(hi, lo, y, w)
    if (!is.null(problem)) {
        stop_sprintf("The `%s` comparison requires %s.", entry$unit, problem)
    }
}


comparison_call_value <- function(call, hi, lo, y) {
    if (call$n == 0 || length(hi) == 0) {
        return(numeric(0))
    }

    check_comparison_domain(call, hi, lo, y)
    con <- try(comparison_eval(call, hi, lo, y), silent = TRUE)
    comparison_validate_result(con, call$n)
    con
}


# Replay checks the recorded shape but lets errors from perturbed inputs propagate.
comparison_eval <- function(call, hi, lo, y) {
    value_args <- call$args
    value_args$hi <- hi
    value_args$lo <- lo
    if (isTRUE(call$uses_y)) {
        value_args$y <- y
    }
    do_call(call$fun, value_args)
}


comparison_validate_result <- function(con, n) {
    if (
        !isTRUE(checkmate::check_numeric(con, len = n, any.missing = FALSE)) &&
            !isTRUE(checkmate::check_numeric(con, len = 1, any.missing = FALSE))
    ) {
        msg <- sprintf(
            "The function supplied to the `comparison` argument must accept two numeric vectors of predicted probabilities of length %s, and return a single numeric value or a numeric vector of length %s, with no missing value.",
            n,
            n
        ) # nolint
        stop_sprintf(msg)
    }
}


comparison_metadata <- function(out, original, newdata, by, grid_vars, setup, rows) {
    # Grouping columns follow the same grid positions as labels and weights.
    available <- setdiff(names(original), names(out))
    labels <- if (isTRUE(setup$cross)) paste0("contrast_", names(setup$variables)) else "contrast"
    working_cols <- intersect(c(
        "rowidcf", "term", "group",
        labels,
        row_metadata_columns(by, original, grid_vars)
    ), available)
    for (col in working_cols) {
        v <- original[[col]]
        if (!is.null(rows)) v <- v[rows]
        # Binding the grids removes the class and label of `labelled` columns.
        cl <- class(newdata[[col]])
        if (identical(cl, c("labelled", class(v)))) {
            attr(v, "label") <- attr(newdata[[col]], "label", exact = TRUE)
            class(v) <- cl
        }
        data.table::set(out, j = col, value = v)
    }
    if (!"term" %in% names(out)) out[, term := "cross"]
    list(out = out, labels = labels)
}


record_contrast_rows <- function(out, plan, newdata, by, grid_vars, draws, rows) {
    variables <- plan$setup$variables
    original <- plan$predict_args$original
    # Only adapter output can supply implicit strata named type or
    # comparison_idx. Predictors with these names follow the requested by.
    strata <- intersect(names(out), c("type", "comparison_idx"))
    metadata <- comparison_metadata(out, original, newdata, by, grid_vars, plan$setup, rows)
    out <- metadata$out

    idx <- intersect(names(out), c(metadata$labels, "group", "term", strata))
    implicit_by <- setdiff(idx, strata)
    if (is.data.frame(by)) {
        keys <- map_by_rows(out, by)
        # Mapped predictors replace their source keys before averaging inputs.
        if (all(plan$setup$reduction == "inputs") && by_maps_predictors(by, names(newdata))) {
            idx <- setdiff(idx, setdiff(keys, "term"))
            by <- c("by", setdiff(implicit_by, c(keys, "term")), "term")
        } else {
            by <- "by"
        }
    } else {
        by <- resolve_by_columns(
            by,
            out = out,
            implicit = implicit_by,
            implicit_first = FALSE
        )
    }

    comparison_context <- list(
        cross = plan$setup$cross,
        newdata = newdata,
        variables = variables,
        rows = plan$source_rows,
        elasticities = newdata
    )

    data.table::set(out, j = "predicted_lo", value = plan$baseline$lo)
    data.table::set(out, j = "predicted_hi", value = plan$baseline$hi)
    data.table::set(out, j = "predicted", value = plan$baseline$or %||% NA_real_)

    if (is.character(by)) {
        idx <- unique(c(idx, by))
    }

    if (!"marginaleffects_wts_internal" %in% colnames(out)) {
        out[, "marginaleffects_wts_internal" := NA]
    }

    recorded <- comparison_plan_record_groups(out, idx, comparison_context, plan, draws)
    list(out = recorded$out, by = by, aligned = is.null(rows), plan = recorded$plan,
        aggregate = plan$setup$pool && any(metadata$labels %in% names(out)),
        display = recorded$display, reduced = recorded$reduced)
}
