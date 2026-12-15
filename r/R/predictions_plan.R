prediction_prepare_newdata <- function(mfx, variables = NULL) {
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

    mfx
}


prediction_plan_build <- function(
    mfx,
    type,
    model_perturbed = NULL,
    by = NULL,
    hypothesis = NULL,
    verbose = TRUE,
    ...) {
    dots <- list(...)
    newdata <- mfx@newdata
    model <- if (is.null(model_perturbed)) mfx@model else model_perturbed

    out <- get_predict_error(
        model,
        newdata = newdata,
        type = type,
        mfx = mfx,
        ...
    )
    linear_predictor <- attr(out, "marginaleffects_linear_predictor")
    model_matrix_used <- isTRUE(attr(out, "marginaleffects_model_matrix_used"))
    data.table::setDT(out)

    if (
        !"rowid" %in% colnames(out) &&
            "rowid" %in% colnames(newdata) &&
            nrow(out) == nrow(newdata)
    ) {
        out$rowid <- newdata$rowid
    }

    draws <- attr(out, "posterior_draws")
    raw_estimate <- out[["estimate"]]
    keep <- NULL
    if ("rowid" %in% colnames(out)) {
        idx_keep <- out$rowid > 0
        if (!all(idx_keep)) {
            keep <- which(idx_keep)
        }
    }

    tmp <- unpad(out, draws)
    out <- tmp$out
    draws <- tmp$draws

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
    pred <- if (is.null(keep)) raw_estimate else raw_estimate[keep]
    aligned <- identical(pred, out[["estimate"]])
    agg <- record_plan_aggregation(
        out,
        newdata = newdata,
        by = by,
        verbose = verbose,
        ...
    )
    plan <- list(
        kind = "predictions",
        n_pred = length(raw_estimate),
        baseline_prediction = raw_estimate,
        linear_predictor = linear_predictor,
        model_matrix_used = model_matrix_used,
        predict_args = list(
            type = type,
            newdata = newdata,
            mfx = mfx,
            dots = dots
        ),
        keep = keep,
        agg = agg$agg,
        has_na = anyNA(pred)
    )
    plan_complete(plan, agg$out, draws, hypothesis, by, newdata, mfx, aligned)
}


prediction_plan_apply_stages <- function(plan, pred) {
    stopifnot(plan_nrow(pred) == plan$n_pred)
    if (!is.null(plan$keep)) {
        pred <- plan_rows(pred, plan$keep)
    }
    apply_plan_stages(pred, plan$agg, plan$hyp)
}


prediction_plan_apply <- function(plan, pred) {
    prediction_plan_apply_stages(plan, pred)$post
}


prediction_plan_predict <- function(.plan, model_perturbed, ...) {
    dots <- sanitize_plan_predict_args(.plan$predict_args$dots, list(...))
    args <- c(
        list(
            model = model_perturbed,
            newdata = .plan$predict_args$newdata,
            type = .plan$predict_args$type,
            mfx = .plan$predict_args$mfx
        ),
        dots
    )
    pred <- do_call(get_predict, args)
    pred[["estimate"]]
}
