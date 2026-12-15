#' @include get_coef.R
#' @rdname get_coef
#' @export
get_coef.svyolr <- function(model, ...) {
    out <- insight::get_parameters(model)
    out <- stats::setNames(out$Estimate, out$Parameter)
    # Issue #1803: insight prefixes thresholds with "Intercept: " but vcov()
    # does not, so the covariance matrix could not be aligned by name and was
    # matched by position (thresholds first vs. slopes first). As for polr.
    names(out) <- sub("^Intercept: ", "", names(out))
    return(out)
}

#' @include set_coef.R
#' @rdname set_coef
#' @export

set_coef.svyolr <- function(model, coefs, ...) {
    # in basic model classes coefficients are named vector
    idx <- match(names(model$coefficients), names(coefs))
    model[["coefficients"]] <- coefs[idx]

    # thresholds can be named either "1|2" or "Intercept: 1|2"
    zeta_names <- names(model$zeta)
    idx <- match(zeta_names, names(coefs))
    if (anyNA(idx)) {
        zeta_alt <- paste("Intercept:", zeta_names)
        idx_alt <- match(zeta_alt, names(coefs))
        idx <- ifelse(is.na(idx), idx_alt, idx)
    }
    model[["zeta"]] <- coefs[idx]
    model
}

#' @include get_group_names.R
#' @rdname get_group_names
#' @export
get_group_names.svyolr <- function(model, ...) {
    get_group_names.polr(model, ...)
}

#' @include get_predict.R
#' @rdname get_predict
#' @export
get_predict.svyolr <- function(
    model,
    newdata = get_modeldata(model),
    type = "probs",
    mfx = NULL,
    ...) {
    calling_function <- if (!is.null(mfx)) mfx@calling_function else "predictions"
    type <- sanitize_type(model, type, calling_function = calling_function)

    # hack: 1-row newdata returns a vector, so get_predict.default
    # does not learn about groups
    hack <- FALSE
    if (nrow(newdata) == 1) {
        hack <- TRUE
        newdata <- newdata[c(1, 1), , drop = FALSE]
    }

    out <- get_predict.default(model, newdata = newdata, type = type, ...)

    # Issue #1803: the output is long (one row per group and newdata row), so
    # keep the first of each duplicated pair, not only the first row, and
    # restore the 1-row newdata before adding row IDs.
    if (hack) {
        out <- out[seq(1, nrow(out), by = 2), , drop = FALSE]
        row.names(out) <- NULL
        newdata <- newdata[1, , drop = FALSE]
    }

    out <- add_rowid(out, newdata)

    return(out)
}


#' @include get_predict.R
#' @rdname get_predict
#' @export
get_predict.svyglm <- function(
    model,
    newdata = get_modeldata(model),
    type = "response",
    mfx = NULL,
    newparams = NULL,
    ndraws = NULL,
    se.fit = FALSE,
    ...) {
    # predict.svyglm() ignores offsets, and rebuilds data-dependent bases such
    # as splines::ns(), poly(), and scale() from `newdata` instead of using the
    # basis of the fitted model. predict.glm() uses the fitted terms.
    estimate <- stats::predict.glm(model, newdata = newdata, type = type)
    out <- data.frame(estimate = as.numeric(estimate))
    row.names(out) <- NULL
    return(out)
}


#' @noRd
#' @export
get_prediction_jacobian_spec.svyglm <- function(model, type, ...) {
    prediction_jacobian_spec_glm_family(model, "svyglm", type)
}


#' @include sanity_model.R
#' @rdname sanitize_model_specific
#' @export
sanitize_model_specific.svyolr <- function(
    model,
    calling_function = NULL,
    ...) {
    if (identical(calling_function, "hypotheses")) {
        return(model)
    }
    wts <- ...get("wts", FALSE)
    by <- ...get("by", FALSE)
    if (isFALSE(wts) && !isFALSE(by)) {
        warning(
            "With models of this class, it is normally good practice to specify weights using the `wts` argument. Otherwise, weights will be ignored in the computation of quantities of interest.",
            call. = FALSE
        )
    }
    return(model)
}


#' @include sanity_model.R
#' @rdname sanitize_model_specific
#' @export
sanitize_model_specific.svyglm <- sanitize_model_specific.svyolr


# insight::get_data() can take the data of svyglm models from the model frame,
# where `z` is the first column of `splines::ns(z, 3)` or the values of `I(z^2)`.
# The survey design holds the original variables. Keep the other columns which
# insight found, such as weights.
restore_survey_variables <- function(model, modeldata) {
    if (!isTRUE(class(model)[1] %in% c("svyglm", "svrepglm"))) {
        return(modeldata)
    }
    dat <- model[["survey.design"]][["variables"]]
    frame <- tryCatch(stats::model.frame(model), error = function(e) NULL)
    if (!is.data.frame(dat) || !is.data.frame(frame)) {
        return(modeldata)
    }
    idx <- match(row.names(frame), row.names(dat))
    cols <- union(colnames(modeldata), all.vars(stats::terms(model)))
    cols <- intersect(cols, colnames(dat))
    if (anyNA(idx) || length(cols) == 0) {
        return(modeldata)
    }
    out <- as.data.frame(dat)[idx, cols, drop = FALSE]
    out[["(weights)"]] <- frame[["(weights)"]]
    out
}
