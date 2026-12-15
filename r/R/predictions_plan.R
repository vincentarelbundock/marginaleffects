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


# The model supplies outcome labels and row ids. Attach the source columns
# needed to resolve grouping before recording terms or reducing estimates.
align_estimate_rows <- function(plan, frames, newdata, request, draws) {
    original <- plan$predict_args$original
    # Own the frame before modifying its attributes and columns by reference.
    out <- data.table(frames[[1L]])
    source <- original %||% newdata
    if (!"rowid" %in% names(out) && nrow(out) == nrow(source)) {
        out$rowid <- source$rowid
    }
    data.table::setattr(out, "posterior_draws", NULL)
    formula <- inherits(request$hypothesis, "formula")
    grid_vars <- if (formula) request$grid_vars
    if (!is.null(original)) {
        return(record_contrast_rows(out, plan, newdata, request$by, grid_vars, draws))
    }

    # Negative ids are padding rows. Replay the same selection on draws.
    if ("rowid" %in% names(out)) {
        keep <- out[["rowid"]] > 0
        plan$keep <- select_estimate_rows(keep)
        if (!is.null(plan$keep)) out <- out[keep, , drop = FALSE]
    }
    # Function hypotheses may inspect any column of the original data.
    payload <- if (!is.function(request$hypothesis)) {
        group <- if (formula) {
            sanitize_hypothesis_formula(request$hypothesis)$group
        }
        row_metadata_columns(request$by, source, c(group, grid_vars))
    }
    out <- merge_original_data(out, source, payload = payload)
    by <- resolve_by_columns(request$by, out, "group")
    aligned <- identical(plan_evaluate(plan, plan$baseline), out[["estimate"]])
    list(out = out, plan = plan, by = by, aggregate = TRUE, aligned = aligned)
}


prediction_plan_apply <- function(plan, pred) {
    plan_apply_stages(plan, list(pred = pred))$post
}


prediction_plan_predict <- function(.plan, model_perturbed, ...) {
    plan_predict(.plan, model_perturbed, ...)$pred
}
