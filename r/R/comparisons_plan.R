predictions_hi_lo <- function(model, lo, hi, type, ...) {
    if (inherits(model, c("brmsfit", "bart"))) {
        predictions_hi_lo_bayesian(model, lo, hi, type, ...)
    } else {
        predictions_hi_lo_frequentist(model, lo, hi, type, ...)
    }
}


predictions_hi_lo_bayesian <- function(model, lo, hi, type, ...) {
    # brms models need to be combined to use a single seed when sample_new_levels="gaussian"
    if (!"rowid" %in% colnames(lo)) {
        lo$rowid <- hi$rowid <- seq_len(nrow(lo))
    }

    both <- rbindlist(list(lo, hi))

    pred_both <- get_predict_error(
        model,
        type = type,
        newdata = both,
        ...
    )

    pred_both[, "lo" := seq_len(.N) <= .N / 2, by = "group"]

    pred_lo <- pred_both[pred_both$lo, .(rowid, group, estimate), drop = FALSE]
    pred_hi <- pred_both[!pred_both$lo, .(rowid, group, estimate), drop = FALSE]

    draws <- attr(pred_both, "posterior_draws")
    draws_lo <- draws[pred_both$lo, , drop = FALSE]
    draws_hi <- draws[!pred_both$lo, , drop = FALSE]

    attr(pred_lo, "posterior_draws") <- draws_lo
    attr(pred_hi, "posterior_draws") <- draws_hi

    list(pred_lo = pred_lo, pred_hi = pred_hi)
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


prepare_elasticities <- function(variables, original, out, by, elasticity_names) {
    needs_x <- function(variable) {
        (is.character(variable$comparison) && variable$comparison %in% elasticity_names) ||
            (is.function(variable$comparison) && "x" %in% names(formals(variable$comparison)))
    }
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


comparison_plan_build <- function(
    mfx,
    type,
    variables,
    original,
    lo,
    hi,
    model_perturbed = NULL,
    by = NULL,
    hypothesis = NULL,
    cross = FALSE,
    verbose = TRUE,
    ...) {
    dots <- list(...)
    on.exit(settings_rm("marginaleffects_safefun_return1"), add = TRUE)
    newdata <- mfx@newdata
    model <- if (is.null(model_perturbed)) mfx@model else model_perturbed

    predictions <- predictions_hi_lo(model, lo, hi, type, ...)
    pred_lo <- predictions$pred_lo
    pred_hi <- predictions$pred_hi
    eta_lo <- attr(pred_lo, "marginaleffects_linear_predictor")
    eta_hi <- attr(pred_hi, "marginaleffects_linear_predictor")
    matrix_used_lo <- isTRUE(attr(pred_lo, "marginaleffects_model_matrix_used"))
    matrix_used_hi <- isTRUE(attr(pred_hi, "marginaleffects_model_matrix_used"))
    out <- data.table(pred_lo)

    # The `*avgwts` variants are what sanitize_variables() rewrites the `*avg`
    # shorthands into when `wts` is supplied. Omitting them here left `need_y`
    # false, so `y` and the elasticity column were never prepared and the
    # weighted comparison functions returned NA.
    elasticity_names <- c(
        "eyex", "eydx", "dyex",
        "eyexavg", "eydxavg", "dyexavg",
        "eyexavgwts", "eydxavgwts", "dyexavgwts"
    )
    fun <- function(x) {
        isTRUE(checkmate::check_choice(x$comparison, choices = elasticity_names))
    }
    n_elasticities <- length(Filter(fun, variables))
    custom_fun <- any(vapply(variables, function(v) is.function(v[["comparison"]]), logical(1)))
    need_y <- n_elasticities > 0 || custom_fun

    if (isTRUE(need_y)) {
        if (isTRUE(checkmate::check_matrix(mfx@vcov_model))) {
            original <- add_model_matrix_attribute_data(mfx, original)
        }
        pred_or <- get_predict_error(
            model,
            type = type,
            newdata = original,
            ...
        )
    } else {
        pred_or <- NULL
    }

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
    elasticities <- prepare_elasticities(variables, original, out, by, elasticity_names)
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
    draws_lo <- attr(pred_lo, "posterior_draws")
    draws_hi <- attr(pred_hi, "posterior_draws")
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

    out[, predicted_lo := pred_lo[["estimate"]]]
    out[, predicted_hi := pred_hi[["estimate"]]]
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
        n_pred = length(pred_lo[["estimate"]]),
        baseline_hi = pred_hi[["estimate"]],
        baseline_lo = pred_lo[["estimate"]],
        eta_hi = eta_hi,
        eta_lo = eta_lo,
        model_matrix_used = matrix_used_hi && matrix_used_lo,
        type = type,
        dots = dots,
        hi = hi,
        lo = lo,
        original = original,
        need_y = need_y,
        point = point,
        preserve_order = !is.null(point)
    )
    # Group recording and replay share the input mapping and evaluator.
    # Verify that joining grouping metadata preserved the raw predictions.
    builtin <- function(v) isTRUE(v[["fun_key"]] %in% names(comparison_function_dict))
    aligned <- !custom_fun && all(vapply(variables, builtin, logical(1))) &&
        identical(out[["predicted_hi"]], pred_hi[["estimate"]]) &&
        identical(out[["predicted_lo"]], pred_lo[["estimate"]]) &&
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

    if (any(startsWith(colnames(out), "contrast")) &&
        !comparison_keep_group_layout(variables, cross)) {
        agg <- record_plan_aggregation(
            out,
            newdata = newdata,
            by = by,
            verbose = verbose
        )
        out <- agg$out
        plan$agg <- agg$agg
    }

    if (
        is.null(hypothesis) &&
            length(extra_cols) > 0 &&
            "rowid" %in% colnames(out) &&
            "rowid" %in% colnames(original)
    ) {
        cols <- setdiff(extra_cols, colnames(out))
        idx_extra <- match(out[["rowid"]], original[["rowid"]])
        if (length(cols) > 0 && !anyNA(idx_extra)) {
            prediction_cols <- if (is.null(pred_or)) {
                c("predicted_lo", "predicted_hi", "predicted")
            } else {
                c("predicted_lo", "predicted_hi")
            }
            prediction_cols <- intersect(prediction_cols, colnames(out))
            out_cols <- setdiff(colnames(out), prediction_cols)
            out <- cbind(
                out[, ..out_cols],
                original[idx_extra, ..cols],
                out[, ..prediction_cols]
            )
        }
    }

    plan_complete(plan, out, draws, hypothesis, by, original, mfx, aligned,
        y = pred_or[["estimate"]]
    )
}
