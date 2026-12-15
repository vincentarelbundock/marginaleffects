# Identify observations before overwriting focal variables (#1803).
# datagrid() expands all supplied values jointly and preserves nested ids.
counterfactual_reference <- function(mfx, variables) {
    newdata <- mfx@newdata
    col <- modeldata_rowid_col(mfx@modeldata)
    if (length(col) == 1 && !col %in% names(newdata)) {
        ids <- modeldata_row_index(
            newdata,
            mfx@modeldata,
            overwritten = mfx@variable_names_datagrid)
        if (!is.null(ids)) newdata[[col]] <- ids
    }
    args <- list(
        model = mfx@model,
        newdata = newdata,
        grid_type = "counterfactual",
        marginaleffects_internal = mfx
    )
    for (v in variables) args[[v$name]] <- v$value
    do.call("datagrid", args)
}


# Compose model output -> evaluation point -> reference observation once.
# NULL means identity. Padding has no reference observation.
align_estimate_rows <- function(plan, frame, evaluation, request, draws) {
    original <- plan$predict_args$original
    newdata <- evaluation$reference
    n <- nrow(original %||% plan$predict_args$newdata)
    rows <- plan$layout$rows
    valid <- if (is.null(rows)) {
        nrow(frame) == n
    } else {
        checkmate::check_integerish(rows, len = nrow(frame), tol = 0, lower = 1L,
            upper = n, any.missing = FALSE)
    }
    if (!isTRUE(valid)) stop_sprintf("Cannot uniquely align model predictions with intervention rows.")
    plan$source_rows <- compose_rows(evaluation$rows, rows)
    source <- plan$source_rows
    out <- data.table(frame)
    data.table::setattr(out, "marginaleffects_rows", NULL)
    data.table::setattr(out, "posterior_draws", NULL)
    if (anyNA(source)) {
        plan$keep <- which(!is.na(source))
        source <- source[plan$keep]
        out <- out[plan$keep]
    }

    # A custom adapter's positions are not public identifiers.
    if ("rowid" %in% names(out)) data.table::set(out, j = "rowid", value = NULL)
    if (inherits(request$hypothesis, "formula")) {
        grid_vars <- c(request$grid_vars, sanitize_hypothesis_formula(request$hypothesis)$group)
    } else {
        grid_vars <- NULL
    }
    keys <- if (is.data.frame(request$by)) names(request$by) else request$by
    if ("rowid" %in% c(keys, grid_vars)) {
        ids <- newdata[["rowid"]] %||% seq_len(nrow(newdata))
        data.table::set(out, j = "rowid", value = compose_rows(ids, source))
    }
    if (!is.null(original)) {
        return(record_contrast_rows(out, plan, newdata, request$by, grid_vars, draws, rows))
    }

    cols <- row_metadata_columns(request$by, newdata, grid_vars)
    for (col in setdiff(intersect(cols, names(newdata)), names(out))) {
        data.table::set(out, j = col, value = compose_rows(newdata[[col]], source))
    }
    by <- resolve_by_columns(request$by, out, "group")
    aligned <- identical(plan_evaluate(plan, plan$baseline), out[["estimate"]])
    list(out = out, plan = plan, by = by, aggregate = TRUE, aligned = aligned,
        display = source, reduced = FALSE)
}


# Only unit-level results have one reference observation per output row.
restore_source_columns <- function(out, newdata, rows, rowid_predictor, need_y, columns) {
    cols <- setdiff(columns, names(out))
    if (rowid_predictor) {
        alias <- utils::tail(make.unique(c(names(newdata), names(out), "rowid_predictor")), 1L)
        data.table::set(out, j = alias, value = compose_rows(newdata[["rowid"]], rows))
    }
    if (!length(cols)) return(out)
    extra <- if (is.null(rows)) {
        as_data_table_select(newdata, cols)
    } else if (data.table::is.data.table(newdata)) {
        newdata[rows, ..cols]
    } else {
        newdata[rows, cols, drop = FALSE]
    }
    last <- intersect(c("predicted_lo", "predicted_hi", if (!need_y) "predicted"), names(out))
    first <- setdiff(names(out), last)
    if (!length(last)) return(cbind(out, extra))
    cbind(out[, ..first], extra, out[, ..last])
}


prediction_plan_apply <- function(plan, pred) {
    plan_apply_stages(plan, list(pred = pred))$post
}


prediction_plan_predict <- function(.plan, model_perturbed, ...) {
    plan_predict(.plan, model_perturbed, ...)$pred
}
