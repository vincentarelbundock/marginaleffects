prediction_grids <- function(mfx, spec, vcov) {
    variables <- spec$variables
    # analogous to comparisons(variables=list(...))
    if (!is.null(variables)) {
        mfx <- add_variables(
            variables = variables,
            mfx = mfx
        )
        # Issue #1803: the expansion overwrites the focal variables, after
        # which rows of a user-built `newdata` can become ambiguous (e.g., a
        # treated and an untreated unit with the same covariates). Identify
        # the model-data rows first, while the focal values are observed.
        col <- modeldata_rowid_col(mfx@modeldata)
        if (length(col) == 1 && !col %in% colnames(mfx@newdata)) {
            ids <- modeldata_row_index(
                mfx@newdata,
                mfx@modeldata,
                overwritten = mfx@variable_names_datagrid)
            if (!is.null(ids)) {
                mfx@newdata[[col]] <- ids
            }
        }
        args <- list(
            model = mfx@model,
            newdata = mfx@newdata,
            grid_type = "counterfactual",
            marginaleffects_internal = mfx
        )
        for (v in mfx@variables) {
            args[[v$name]] <- v$value
        }
        mfx@newdata <- do.call("datagrid", args)
    }

    if (!"rowid" %in% colnames(mfx@newdata)) {
        mfx@newdata[["rowid"]] <- seq_len(nrow(mfx@newdata))
    }

    source <- mfx@newdata
    mfx@newdata <- pad(mfx@model, source)
    if (!isFALSE(vcov)) mfx@newdata <- add_model_matrix_attribute(mfx)
    list(mfx = mfx, source = source, grids = list(newdata = mfx@newdata, mfx = mfx))
}


record_prediction_rows <- function(plan, frames, mfx, by, hypothesis, spec) {
    newdata <- mfx@newdata
    out <- frames$pred
    data.table::setDT(out)

    if (
        !"rowid" %in% colnames(out) &&
            "rowid" %in% colnames(newdata) &&
            nrow(out) == nrow(newdata)
    ) {
        out$rowid <- newdata$rowid
    }

    tmp <- unpad(out, attr(out, "posterior_draws"))
    out <- tmp$out
    plan$keep <- tmp$keep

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
            payload <- c(payload, form$group, mfx@variable_names_datagrid)
        }
        payload <- unique(payload)
    }

    out <- merge_original_data(
        out,
        newdata,
        payload = payload,
        unit_level_only = FALSE
    )

    by <- sanitize_by(mfx, by, out = out, implicit = "group")

    data.table::setattr(out, "posterior_draws", NULL)
    # A metadata join should preserve the unpadded prediction order.
    pred <- plan$baseline$pred
    if (!is.null(plan$keep)) pred <- pred[plan$keep]
    plan$has_na <- anyNA(pred)
    list(plan = plan, out = out, by = by, draws = tmp$draws,
        aggregate = spec$aggregate, aligned = identical(pred, out[["estimate"]]))
}


prediction_plan_apply <- function(plan, pred) {
    plan_apply_stages(plan, list(pred = pred))$post
}


prediction_plan_predict <- function(.plan, model_perturbed, ...) {
    plan_predict(.plan, model_perturbed, ...)$pred
}
