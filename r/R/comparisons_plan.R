predict_joint_pair <- function(model, lo, hi, type, dots) {
    # Predict both grids together so brms samples new levels only once.
    grids <- list(both = rbindlist(list(lo, hi)))
    pred_both <- predict_inputs(model, grids, type, dots)$both
    low <- pred_both[["rowid"]] <= nrow(lo)

    draws <- attr(pred_both, "posterior_draws")
    subset_predictions <- function(rows) {
        pred <- pred_both[rows, .(rowid, group, estimate), drop = FALSE]
        attr(pred, "posterior_draws") <- draws[rows, , drop = FALSE]
        pred
    }
    high <- subset_predictions(!low)
    high[["rowid"]] <- high[["rowid"]] - nrow(lo)
    list(lo = subset_predictions(low), hi = high)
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


comparison_metadata <- function(out, original, by, grid_vars, setup, rows) {
    # Grouping columns follow the same grid positions as labels and weights.
    available <- setdiff(names(original), names(out))
    labels <- if (isTRUE(setup$cross)) paste0("contrast_", names(setup$variables)) else "contrast"
    working_cols <- intersect(c(
        "rowidcf", "term", "group", "type", "comparison_idx",
        labels,
        row_metadata_columns(by, original, grid_vars)
    ), available)
    for (col in working_cols) {
        v <- original[[col]]
        if (!is.null(rows)) v <- v[rows]
        data.table::set(out, j = col, value = v)
    }
    extra_cols <- setdiff(available, working_cols)
    if (isTRUE(setup$cross)) {
        # Grouping discards display columns. Keep their original position only
        # when a crossed result can retain unit-level observations.
        grouped <- setup$pool && !is.null(by) && !isFALSE(by) && nrow(out) > 1L
        if (!grouped && length(extra_cols)) {
            extra <- original[, ..extra_cols]
            if (!is.null(rows)) extra <- extra[rows]
            out <- cbind(out, extra)
            extra_cols <- character()
        }
        # All three grids carry the same labels and weights. Cross contrasts
        # put labels first when the model supplies one prediction per row.
        if (nrow(out) == nrow(original)) {
            first <- c("rowid", intersect(labels, names(out)))
            data.table::setcolorder(out, first)
        }
    }
    if (!"term" %in% names(out)) out[, term := "cross"]
    list(out = out, extra_cols = extra_cols, labels = labels)
}


record_contrast_rows <- function(out, plan, newdata, by, grid_vars, draws, rows) {
    variables <- plan$setup$variables
    original <- plan$predict_args$original
    metadata <- comparison_metadata(out, original, by, grid_vars, plan$setup, rows)
    out <- metadata$out

    idx <- intersect(names(out), c(metadata$labels, "group", "term", "type", "comparison_idx"))
    implicit_by <- setdiff(idx, c("type", "comparison_idx"))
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

    # Group labels must never renumber the input to a user function.
    needs_rows <- any(vapply(variables, function(v) {
        any(v$arguments %in% c("x", "newdata"))
    }, logical(1)))
    if (needs_rows) {
        comparison_context$rows <- match(out[["rowid"]], newdata[["rowid"]])
        if (anyNA(comparison_context$rows)) {
            stop_sprintf("Cannot align comparison inputs with `newdata`.")
        }
    }

    recorded <- comparison_plan_record_groups(out, idx, comparison_context, plan, draws)
    list(out = recorded$out, by = by, aligned = is.null(rows), plan = recorded$plan,
        aggregate = plan$setup$pool && any(metadata$labels %in% names(out)),
        extra_cols = metadata$extra_cols)
}


restore_comparison_columns <- function(out, original, extra_cols, need_y) {
    if (!"rowid" %in% names(out) || !"rowid" %in% names(original)) return(out)
    cols <- setdiff(extra_cols, names(out))
    if (!length(cols)) return(out)
    idx_extra <- match(out[["rowid"]], original[["rowid"]])
    if (anyNA(idx_extra)) return(out)

    last <- c("predicted_lo", "predicted_hi", if (!need_y) "predicted")
    last <- intersect(last, names(out))
    first <- setdiff(names(out), last)
    cbind(out[, ..first], original[idx_extra, ..cols], out[, ..last])
}
