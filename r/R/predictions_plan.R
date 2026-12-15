prediction_interventions <- function(mfx, spec) {
    newdata <- mfx@newdata
    if (!is.null(spec$variables)) {
        # Issue #1803: the expansion overwrites the focal variables, after
        # which rows of a user-built `newdata` can become ambiguous (e.g., a
        # treated and an untreated unit with the same covariates). Identify
        # the model-data rows first, while the focal values are observed.
        col <- modeldata_rowid_col(mfx@modeldata)
        if (length(col) == 1 && !col %in% colnames(newdata)) {
            ids <- modeldata_row_index(
                newdata,
                mfx@modeldata,
                overwritten = mfx@variable_names_datagrid)
            if (!is.null(ids)) {
                newdata[[col]] <- ids
            }
        }
        args <- list(
            model = mfx@model,
            newdata = newdata,
            grid_type = "counterfactual",
            marginaleffects_internal = mfx
        )
        for (v in spec$variables) {
            args[[v$name]] <- v$value
        }
        newdata <- do.call("datagrid", args)
    }

    if (!"rowid" %in% colnames(newdata)) {
        newdata[["rowid"]] <- seq_len(nrow(newdata))
    }

    source <- newdata
    newdata <- pad(mfx@model, source)
    list(source = source, grids = intervention_grid(newdata))
}


align_prediction_rows <- function(plan, frames, newdata, request, draws) {
    by <- request$by
    hypothesis <- request$hypothesis
    out <- frames$pred
    data.table::setDT(out)

    if (
        !"rowid" %in% colnames(out) &&
            "rowid" %in% colnames(newdata) &&
            nrow(out) == nrow(newdata)
    ) {
        out$rowid <- newdata$rowid
    }

    tmp <- unpad(out)
    out <- tmp$out

    payload <- NULL
    if (!isTRUE(checkmate::check_function(hypothesis))) {
        payload <- c("rowidcf", "marginaleffects_wts_internal")
        if (isTRUE(checkmate::check_character(by))) {
            payload <- c(payload, by)
        } else if (isTRUE(checkmate::check_data_frame(by))) {
            payload <- c(payload, setdiff(intersect(colnames(newdata), colnames(by)), "by"))
        }
        if (isTRUE(checkmate::check_formula(hypothesis))) {
            form <- sanitize_hypothesis_formula(hypothesis)
            payload <- c(payload, form$group, request$grid_vars)
        }
        payload <- unique(payload)
    }

    out <- merge_original_data(
        out,
        newdata,
        payload = payload,
        unit_level_only = FALSE
    )

    by <- resolve_by_columns(by, out, "group")

    data.table::setattr(out, "posterior_draws", NULL)
    plan$keep <- tmp$keep
    pred <- plan_evaluate(plan, plan$baseline)
    if (anyNA(pred)) plan$derivative <- "numeric"
    list(out = out, plan = plan, by = by, aggregate = TRUE, aligned = identical(pred, out[["estimate"]]))
}


prediction_plan_apply <- function(plan, pred) {
    plan_apply_stages(plan, list(pred = pred))$post
}


prediction_plan_predict <- function(.plan, model_perturbed, ...) {
    plan_predict(.plan, model_perturbed, ...)$pred
}
