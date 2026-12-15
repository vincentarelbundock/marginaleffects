supported_engine <- function(x) {
    insight::check_if_installed("parsnip")
    tmp <- parsnip::extract_fit_engine(x)
    return(TRUE)
}


#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.model_fit <- function(model, coefs, ...) {
    if (!"fit" %in% names(model)) {
        return(model)
    }

    model$fit <- set_coef(model$fit, coefs, ...)

    return(model)
}


#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.workflow <- function(model, coefs, ...) {
    if ("fit" %in% names(model) && "fit" %in% names(model$fit)) {
        model$fit$fit <- set_coef(model$fit$fit, coefs, ...)
    }
    return(model)
}


#' @include get_predict.R
#' @rdname get_predict
#' @keywords internal
#' @export
get_predict.model_fit <- function(model, newdata, type = NULL, ...) {
    out <- stats::predict(model, new_data = newdata, type = type)

    if (type == "numeric") {
        v <- intersect(c(".pred", ".pred_res"), colnames(out))[1]
        out <- data.table(estimate = out[[v]])
    } else if (type == "class") {
        out <- data.table(estimate = out[[".pred_class"]])
    } else if (type == "prob") {
        colnames(out) <- substr(colnames(out), 7, nchar(colnames(out)))
        out$marginaleffects_internal_id <- seq_len(nrow(out))
        out <- data.table::melt(
            as.data.table(out),
            id.vars = "marginaleffects_internal_id",
            variable.name = "group",
            value.name = "estimate"
        )
        out$marginaleffects_internal_id <- NULL
    }
    out <- add_rowid(out, newdata)

    return(out)
}


#' @include get_predict.R
#' @rdname get_predict
#' @keywords internal
#' @export
get_predict.workflow <- get_predict.model_fit


#' @include get_vcov.R
#' @rdname get_vcov
#' @keywords internal
#' @export
get_vcov.model_fit <- function(model, vcov, type = NULL, ...) {
    if (isFALSE(vcov)) {
        return(FALSE)
    }

    if (isTRUE(type == "class")) {
        return(FALSE)
    }
    if (!is.null(vcov) && !isTRUE(checkmate::check_flag(vcov))) {
        msg <- "The `vcov` argument is not supported for models of this class."
        stop_sprintf(msg)
    }
    if (isTRUE(supported_engine(model))) {
        tmp <- parsnip::extract_fit_engine(model)
        out <- get_vcov(tmp)
    } else {
        out <- FALSE
    }
    return(out)
}


#' @include get_vcov.R
#' @rdname get_vcov
#' @keywords internal
#' @export
get_vcov.workflow <- get_vcov.model_fit


#' @include get_coef.R
#' @rdname get_coef
#' @keywords internal
#' @export
get_coef.workflow <- function(model, ...) {
    if (isTRUE(supported_engine(model))) {
        tmp <- parsnip::extract_fit_engine(model)
        out <- get_coef(tmp)
    } else {
        out <- NULL
    }
    return(out)
}


# Refit with the fit method of tidymodels.
refit_model.workflow <- function(model, data, mfx, data_is_modeldata = FALSE, weights = NULL, ...) {
    if (!is.null(weights)) {
        return(refit_model.default(model, data = data, mfx = mfx, weights = weights))
    }
    generics::fit(model, data = data)
}


# Refit the engine model.
refit_model.model_fit <- function(model, data, mfx, data_is_modeldata = FALSE, weights = NULL, ...) {
    if (!is.null(weights)) {
        return(refit_model.default(model, data = data, mfx = mfx, weights = weights))
    }
    refit_model.default(model[["fit"]], data = data, mfx = mfx, data_is_modeldata = data_is_modeldata, ...)
}


# Refits use `data_train`, and coefficients cannot be drawn.
sanity_inferences_model.model_fit <- function(model, method, data_train = NULL, ...) {
    if (method == "simulation") {
        stop_sprintf("Simulation-based inference is not supported for this class.")
    }
    checkmate::assert_data_frame(data_train, null.ok = FALSE)
    invisible(NULL)
}


sanity_inferences_model.workflow <- sanity_inferences_model.model_fit
