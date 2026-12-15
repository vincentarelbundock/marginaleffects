predict_joint_pair <- function(model, lo, hi, type, dots) {
    # Predict both grids together so brms samples new levels only once.
    if (!"rowid" %in% colnames(lo)) {
        lo$rowid <- hi$rowid <- seq_len(nrow(lo))
    }
    grids <- list(both = rbindlist(list(lo, hi)))
    pred_both <- predict_inputs(model, grids, type, dots)$both
    pred_both[, "lo" := seq_len(.N) <= .N / 2, by = "group"]

    draws <- attr(pred_both, "posterior_draws")
    subset_predictions <- function(rows) {
        pred <- pred_both[rows, .(rowid, group, estimate), drop = FALSE]
        attr(pred, "posterior_draws") <- draws[rows, , drop = FALSE]
        pred
    }
    list(
        lo = subset_predictions(pred_both$lo),
        hi = subset_predictions(!pred_both$lo)
    )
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
    fun <- context$fun_list[[key]]
    fun_formals <- names(formals(fun))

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

    # sometimes x is exactly the same length, but not always
    args[["x"]] <- context$elasticities[[tn]][tmp_idx]
    args <- args[names(args) %in% fun_formals]

    call <- list(
        n = n,
        fun = fun,
        fun_key = context$variables[[key]][["fun_key"]],
        args = args,
        uses_y = "y" %in% fun_formals
    )
    call$value <- comparison_call_value(call, hi, lo, y)
    call
}


comparison_call_value <- function(call, hi, lo, y) {
    if (call$n == 0 || length(hi) == 0) {
        return(numeric(0))
    }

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


prepare_elasticities <- function(variables, original, out, by) {
    needs_x <- function(variable) "x" %in% names(formals(variable[["function"]]))
    elasticities <- Filter(needs_x, variables)

    if (length(elasticities) == 0) {
        return(elasticities)
    }

    # Reuse stable columns from `original`; add the current variable in the loop.
    if (!is.null(original)) {
        original_cols <- c(
            "rowid",
            "rowidcf",
            "term",
            "group",
            grep("^contrast", colnames(original), value = TRUE)
        )
        original_cols <- intersect(original_cols, colnames(original))
        original_index <- original[, ..original_cols]
    }

    for (v in names(elasticities)) {
        out_cols <- unique(c(
            "rowid",
            "term",
            "group",
            by,
            grep("^contrast", colnames(out), value = TRUE)
        ))
        out_cols <- intersect(out_cols, colnames(out))

        # Keep only the current term so the elasticity vector has the right length.
        out_index <- out[term == v, ..out_cols]

        # `original` is NULL when cross=TRUE.
        if (!is.null(original)) {
            # Remove columns left over from the previous loop iteration.
            if (v %in% colnames(original_index)) {
                original_index[, (v) := NULL]
            }
            if ("elast" %in% colnames(original_index)) {
                original_index[, elast := NULL]
            }
            original_index[, (v) := original[[v]]]
            setnames(original_index, old = v, new = "elast")
            on_cols <- intersect(colnames(original_index), colnames(out_index))
            out_index <- unique(merge(out_index, original_index, by = on_cols, sort = FALSE))
        }
        elasticities[[v]] <- out_index$elast
    }
    return(elasticities)
}


# Historically these contrasts kept the rows produced by the first grouping,
# even when a by mapping targeted output labels. Regrouping can pool contrasts,
# drop metadata, and change the row order used by positional hypotheses.
comparison_keep_group_layout <- function(variables, cross) {
    if (isTRUE(cross) && length(variables) > 1L) return(FALSE)
    any(vapply(variables, function(v) {
        key <- v[["fun_key"]]
        value <- v[["value"]]
        if (isTRUE(key %in% c("ratioavg", "ratioavgwts"))) {
            return(!is.function(value) && !is.data.frame(value))
        }
        isTRUE(key %in% c("lnratioavg", "lnratioavgwts")) &&
            is.numeric(value) && length(value) == 1L
    }, logical(1)))
}


record_comparison_rows <- function(plan, frames, mfx, by, hypothesis, variables, cross) {
    newdata <- mfx@newdata
    original <- plan$predict_args$original
    lo <- plan$predict_args$lo
    pred_or <- frames$or
    out <- data.table(frames$lo)
    working_cols <- c(
        intersect(
            c("rowidcf", "term", "group", "type", "comparison_idx"),
            colnames(original)
        ),
        grep("^contrast", colnames(original), value = TRUE),
        intersect("marginaleffects_wts_internal", colnames(original))
    )
    if (isTRUE(checkmate::check_data_frame(by))) {
        working_cols <- c(
            working_cols,
            setdiff(intersect(colnames(original), colnames(by)), "by")
        )
    }
    if (
        isTRUE(checkmate::check_formula(hypothesis)) &&
            length(mfx@variable_names_datagrid) > 0
    ) {
        working_cols <- c(
            working_cols,
            intersect(mfx@variable_names_datagrid, colnames(original))
        )
    }
    working_cols <- setdiff(unique(working_cols), colnames(out))
    if (length(working_cols) > 0) {
        n_out <- nrow(out)
        n_orig <- nrow(original)
        if (n_orig > 0 && n_out %% n_orig == 0) {
            for (col in working_cols) {
                v <- original[[col]]
                if (n_out != n_orig) {
                    v <- rep(v, length.out = n_out)
                }
                out[, (col) := v]
            }
        } else {
            out <- cbind(out, original[, ..working_cols])
        }
    }
    extra_cols <- setdiff(colnames(original), colnames(out))

    if (isTRUE(cross)) {
        cols <- setdiff(extra_cols, colnames(out))
        if (length(cols) > 0) {
            out <- cbind(out, original[, ..cols])
            extra_cols <- character()
        }
        if (isTRUE(nrow(out) == nrow(lo))) {
            tmp <- lo[
                ,
                .SD,
                .SDcols = patterns("^contrast|marginaleffects_wts_internal")
            ]
            out <- cbind(out, tmp)
            idx <- c(
                "rowid",
                grep("^contrast", colnames(out), value = TRUE),
                colnames(out)
            )
            idx <- unique(idx)
            out <- out[, ..idx]
        }
    }

    if (!"term" %in% colnames(out)) {
        out[, "term" := "cross"]
    }

    by_regex <- "^term$|^contrast_?|^group$"
    implicit_by <- unique(grep(by_regex, colnames(out), value = TRUE))
    by_input <- by
    by_nonlinear_avg <- FALSE
    by_mapped_keys <- character(0)
    if (isTRUE(checkmate::check_data_frame(by))) {
        tmp <- setdiff(intersect(colnames(out), colnames(by)), "by")
        by <- check_by_mapping(harmonize_by_types(out, by), tmp)
        out[by, by := by, on = tmp]
        by <- "by"
        # Issue #1803: a predictor mapping with a nonlinear avg comparison
        # (ratio of means, etc.) must match a character `by`: keep the
        # unmapped implicit dimensions as groups, in the same order.
        by_nonlinear_avg <- by_maps_predictors(by_input, colnames(newdata)) &&
            comparison_nonlinear_avg(variables)
        if (by_nonlinear_avg) {
            by_mapped_keys <- setdiff(tmp, "term")
            by <- c("by", setdiff(implicit_by, c(tmp, "term")), intersect("term", implicit_by))
        }
    } else {
        by <- sanitize_by(
            mfx,
            by,
            out = out,
            implicit = implicit_by,
            implicit_first = FALSE,
            prune = FALSE
        )
    }

    fun_list <- sapply(names(variables), function(x) variables[[x]][["function"]])
    elasticities <- prepare_elasticities(variables, original, out, by)
    comparison_context <- list(
        cross = cross,
        newdata = newdata,
        variables = variables,
        fun_list = fun_list,
        elasticities = elasticities
    )

    # Posterior draws (n_pred x ndraws) are replayed through the same plan as
    # the point estimates. The plan is recorded on the row means of the draws:
    # the `estimate` column of a Bayesian prediction is not a usable point
    # prediction (brms fills it with zeros).
    draws_lo <- attr(frames$lo, "posterior_draws")
    draws_hi <- attr(frames$hi, "posterior_draws")
    draws_or <- attr(pred_or, "posterior_draws")
    data.table::setattr(out, "posterior_draws", NULL)
    point <- NULL
    if (!is.null(draws_lo)) {
        point <- list(
            hi = rowMeans(draws_hi),
            lo = rowMeans(draws_lo),
            y = if (is.null(draws_or)) NULL else rowMeans(draws_or)
        )
    }

    data.table::set(out, j = "predicted_lo", value = plan$baseline$lo)
    data.table::set(out, j = "predicted_hi", value = plan$baseline$hi)
    if (!is.null(pred_or)) {
        out[, predicted := pred_or[["estimate"]]]
    } else {
        out[, predicted := NA_real_]
    }

    idx <- grep(
        "^contrast|^group$|^term$|^type$|^comparison_idx$",
        colnames(out),
        value = TRUE
    )
    # Issue #1803: mapped predictors whose names look like output columns
    # (e.g., `contrastDose`) must not split the mapped groups.
    if (isTRUE(by_nonlinear_avg)) {
        idx <- setdiff(idx, by_mapped_keys)
    }

    if (isTRUE(checkmate::check_character(by))) {
        # Join on row identifiers only. Joining on every shared column name
        # silently mismatched rows whenever `newdata` carried a column with an
        # internal name such as `predicted`, `term`, or `contrast`.
        keys <- intersect(c("rowid", "rowidcf"), intersect(colnames(newdata), colnames(out)))
        need <- setdiff(intersect(by, colnames(newdata)), colnames(out))
        if (length(need) > 0 && length(keys) > 0) {
            tmp <- unique(subset(newdata, select = c(keys, need)))
            # A failed merge is only tolerable when the grouping columns are
            # already present: without them, downstream aggregation would
            # silently drop the user's `by` groups.
            out <- tryCatch(
                merge(out, tmp, by = keys, all.x = TRUE, sort = FALSE),
                error = function(e) {
                    if (all(by %in% colnames(out))) {
                        warning(e)
                        out
                    } else {
                        stop_sprintf(
                            "Internal error: the `by` columns could not be merged into the comparison estimates: %s",
                            conditionMessage(e)
                        )
                    }
                }
            )
        }
        idx <- unique(c(idx, by))
    }

    if (!"marginaleffects_wts_internal" %in% colnames(out)) {
        out[, "marginaleffects_wts_internal" := NA]
    }

    tmp <- grep("^term$|^contrast|^group$", colnames(out), value = TRUE)
    if (length(tmp) > 0) {
        out[, tmp_idx := seq_len(.N), by = tmp]
    } else {
        out[, tmp_idx := seq_len(.N)]
    }

    built <- comparison_plan_record_groups(
        out = out,
        idx = idx,
        context = comparison_context,
        plan = plan,
        point = point,
        preserve_order = !is.null(point)
    )
    # Group recording and replay share the input mapping and evaluator.
    # Verify that joining grouping metadata preserved the raw predictions.
    builtin <- function(v) isTRUE(v[["fun_key"]] %in% names(comparison_function_dict))
    aligned <- all(vapply(variables, builtin, logical(1))) &&
        identical(out[["predicted_hi"]], plan$baseline$hi) &&
        identical(out[["predicted_lo"]], plan$baseline$lo) &&
        (is.null(pred_or) || identical(out[["predicted"]], pred_or[["estimate"]]))
    out <- built$out
    plan <- built$plan

    draws <- NULL
    if (!is.null(draws_lo)) {
        draws <- comparison_plan_apply_groups(plan, draws_hi, draws_lo, draws_or)
        out[, estimate := plan_draws_center(draws, "option")]
    }

    if ("rowid_dedup" %in% colnames(out)) {
        out[, "rowid_dedup" := NULL]
    }

    list(plan = plan, out = out, by = by, draws = draws, aligned = aligned,
        aggregate = any(startsWith(names(out), "contrast")) &&
            !comparison_keep_group_layout(variables, cross),
        extra_cols = extra_cols)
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
