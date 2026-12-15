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


# NULL is positional identity. Adapters can expand outcomes in either
# observation-major or outcome-major order, or return a subset of unique ids.
intervention_rows <- function(out, original) {
    n <- nrow(original)
    size <- nrow(out)
    ids <- original[["rowid"]]
    observed <- out[["rowid"]]
    if (size == n && (is.null(observed) || identical(ids, observed))) return(NULL)
    if (n && size %% n == 0L) {
        k <- size %/% n
        # With one observation and multiple terms, every row id can be
        # identical. A repeating outcome cycle distinguishes nestedLogit
        # from adapters that return one block per outcome.
        group <- out[["group"]]
        if (k > 1L && !is.null(group) && !anyDuplicated(group[seq_len(k)]) &&
            isTRUE(all(group == rep_len(group[seq_len(k)], size))) &&
            (is.null(observed) || isTRUE(all(observed == rep(ids, each = k))))) {
            return(rep(seq_len(n), each = k))
        }
        if (is.null(observed) || isTRUE(all(observed == rep_len(ids, size)))) {
            return(rep_len(seq_len(n), size))
        }
        if (isTRUE(all(observed == rep(ids, each = k)))) return(rep(seq_len(n), each = k))
    }
    if (!is.null(observed) && !anyDuplicated(ids)) {
        rows <- match(observed, ids)
        if (!anyNA(rows)) return(rows)
    }
    stop_sprintf("Cannot uniquely align model predictions with intervention rows.")
}


comparison_metadata <- function(out, original, by, grid_vars, setup) {
    # Character grouping keys join by row identifiers after contrast labels
    # are resolved. Mapping keys must be available before that step.
    available <- setdiff(names(original), names(out))
    mapping <- if (is.data.frame(by) || isTRUE(setup$cross)) by
    working_cols <- intersect(c(
        "rowidcf", "term", "group", "type", "comparison_idx",
        grep("^contrast", available, value = TRUE),
        row_metadata_columns(mapping, original, grid_vars)
    ), available)
    rows <- intervention_rows(out, original)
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
            first <- c("rowid", grep("^contrast", names(out), value = TRUE))
            data.table::setcolorder(out, first)
        }
    }
    if (!"term" %in% names(out)) out[, term := "cross"]
    list(out = out, extra_cols = extra_cols, rows = rows)
}


record_contrast_rows <- function(out, plan, newdata, by, grid_vars, draws) {
    variables <- plan$setup$variables
    original <- plan$predict_args$original
    metadata <- comparison_metadata(out, original, by, grid_vars, plan$setup)
    out <- metadata$out

    idx <- grep("^contrast|^group$|^term$|^type$|^comparison_idx$", names(out), value = TRUE)
    implicit_by <- setdiff(idx, c("type", "comparison_idx"))
    if (is.data.frame(by)) {
        keys <- map_by_rows(out, by)
        # Mapped predictors replace their source keys before averaging inputs.
        # This also covers names like contrastDose that look like output labels.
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
            implicit_first = FALSE,
            prune = FALSE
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
        # Join on row identifiers only. Joining on every shared column name
        # silently mismatched rows whenever `newdata` carried a column with an
        # internal name such as `predicted`, `term`, or `contrast`.
        keys <- intersect(c("rowid", "rowidcf"), intersect(colnames(newdata), colnames(out)))
        need <- setdiff(intersect(by, colnames(newdata)), colnames(out))
        if (length(need) > 0 && length(keys) > 0) {
            tmp <- unique(as_data_table_select(newdata, c(keys, need)))
            out <- tryCatch(
                merge_original_data(out, tmp, keys = keys, payload = need),
                error = function(e) stop_sprintf(
                    "Internal error: the `by` columns could not be merged into the comparison estimates: %s",
                    conditionMessage(e)
                )
            )
        }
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
        ids <- newdata[["rowid"]]
        if (!is.null(ids) && !anyDuplicated(ids) && "rowid" %in% names(out)) {
            comparison_context$rows <- match(out[["rowid"]], ids)
        } else {
            source <- rep_len(seq_len(nrow(newdata)), nrow(original))
            comparison_context$rows <- compose_rows(source, metadata$rows)
        }
    }

    # Verify that joining grouping metadata preserved the raw predictions.
    aligned <- identical(out[["predicted_hi"]], plan$baseline$hi) &&
        identical(out[["predicted_lo"]], plan$baseline$lo) &&
        (is.null(plan$baseline$or) || identical(out[["predicted"]], plan$baseline$or))
    recorded <- comparison_plan_record_groups(out, idx, comparison_context, plan, draws)
    list(out = recorded$out, by = by, aligned = aligned, plan = recorded$plan,
        aggregate = plan$setup$pool && any(startsWith(names(out), "contrast")),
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
