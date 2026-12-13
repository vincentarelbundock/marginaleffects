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


comparison_call_args <- function(term, wts, tmp_idx, context) {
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

    list(
        fun = fun,
        fun_key = context$variables[[key]][["fun_key"]],
        args = args,
        uses_y = "y" %in% fun_formals
    )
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


comparison_call <- function(hi, lo, y, n, term, wts, tmp_idx, context) {
    if (n == 0 || length(hi) == 0) {
        return(list(
            value = numeric(0),
            fun = NULL,
            fun_key = NULL,
            args = list(),
            uses_y = FALSE
        ))
    }

    call <- comparison_call_args(
        term = term,
        wts = wts,
        tmp_idx = tmp_idx,
        context = context
    )

    value_args <- call$args
    value_args$hi <- hi
    value_args$lo <- lo
    if (isTRUE(call$uses_y)) {
        value_args$y <- y
    }
    con <- try(do_call(call$fun, value_args), silent = TRUE)
    comparison_validate_result(con, n)
    call$value <- con
    call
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
    custom_fun <- any(sapply(variables, function(x) identical(x$label, "custom")))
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

    auto_mean_fun_sub <- any(grepl("^mean\\(", unique(out$contrast)))
    if (!auto_mean_fun_sub && any(grepl("^contrast[_]?", colnames(out)))) {
        agg <- record_plan_aggregation(
            out,
            newdata = newdata,
            by = by,
            verbose = verbose
        )
        out <- agg$out
        plan$agg <- agg$agg
        tmp <- plan_draws_aggregate(out, draws, agg$agg)
        out <- tmp$out
        draws <- tmp$draws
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
            # `out` is built in this function: add and move the columns in
            # place instead of copying every column through cbind().
            extra <- original[idx_extra, ..cols]
            data.table::set(out, j = cols, value = extra)
            data.table::setcolorder(out, c(out_cols, cols, prediction_cols))
        }
    }

    plan_draws_check_hypothesis(hypothesis, draws)
    hyp <- hypothesis_compile(
        hypothesis,
        out,
        by = by,
        newdata = original,
        mfx = mfx
    )
    out <- hyp$cmp
    plan$hyp <- hyp$hyp

    if (!is.null(draws)) {
        tmp <- plan_draws_hypothesis(out, draws, hyp$hyp, hypothesis)
        out <- tmp$out
        attr(out, "posterior_draws") <- tmp$draws
        # Posterior draws carry their own uncertainty: no delta method, no
        # simulation replay, so the plan is not exported.
        return(list(cmp = out, plan = NULL))
    }

    baseline <- comparison_plan_apply(
        plan,
        pred_hi[["estimate"]],
        pred_lo[["estimate"]],
        if (!is.null(pred_or)) pred_or[["estimate"]] else NULL
    )
    validate_plan_replay("comparison", baseline, out[["estimate"]])

    list(cmp = out, plan = plan)
}


# TRUE when every comparison function is a nonlinear group average, whose
# estimand differs from the mean of unit-level comparisons.
comparison_nonlinear_avg <- function(variables) {
    keys <- unlist(lapply(variables, function(v) v[["fun_key"]]), use.names = FALSE)
    nonlinear <- c("ratioavg", "lnratioavg", "lnoravg", "liftavg")
    length(keys) > 0 && all(!is.na(keys) & keys %in% c(nonlinear, paste0(nonlinear, "wts")))
}
