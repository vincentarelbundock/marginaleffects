#' Check that an `sdmTMB` model is supported
#'
#' Predictions are the fixed-effect linear predictor, optionally plus random
#' fields. Models with several linear predictors (delta families) or with
#' fixed effects outside `b_j` (smoothers, time-varying coefficients) are
#' rejected, because `coef()` and `vcov()` do not describe all the parameters
#' that the prediction uses.
#' @noRd
sdmTMB_check_supported <- function(model) {
    if (isTRUE(model$family$delta)) {
        stop_sprintf("Delta (hurdle) `sdmTMB` models are not supported. Fit each component as a separate model.")
    }
    if (isTRUE(model$smoothers$has_smooths)) {
        stop_sprintf("`sdmTMB` models with smoothers (`s()`) are not supported.")
    }
    if (!is.null(model$time_varying)) {
        stop_sprintf("`sdmTMB` models with `time_varying` coefficients are not supported.")
    }
    return(invisible(model))
}


#' @include sanity_model.R
#' @rdname sanitize_model_specific
#' @export
sanitize_model_specific.sdmTMB <- function(model, ...) {
    insight::check_if_installed("sdmTMB", minimum_version = "1.2.0")
    sdmTMB_check_supported(model)
    return(model)
}


#' @include get_coef.R
#' @rdname get_coef
#' @export
get_coef.sdmTMB <- function(model, ...) {
    sdmTMB_check_supported(model)
    return(stats::coef(model))
}


#' @include get_vcov.R
#' @rdname get_vcov
#' @export
get_vcov.sdmTMB <- function(model, vcov = NULL, ...) {
    if (!is.null(vcov) && !isTRUE(checkmate::check_flag(vcov))) {
        stop_sprintf("The `vcov` argument is not supported for models of this class.")
    }
    sdmTMB_check_supported(model)
    return(stats::vcov(model))
}


#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.sdmTMB <- function(model, coefs, ...) {
    sdmTMB_check_supported(model)
    # `predict()` reads the fixed effects (`b_j`) from the saved parameter
    # list and from the parameter vectors of the fit. Update all of them.
    # Random effects stay at their estimated values.
    if (!is.null(model$parlist$b_j)) {
        if (length(model$parlist$b_j) != length(coefs)) {
            stop_sprintf("Unable to align the coefficients of this `sdmTMB` model.")
        }
        model$parlist$b_j[] <- coefs
    }
    set_b_j <- function(par) {
        idx <- which(names(par) == "b_j")
        if (length(idx) == length(coefs)) {
            par[idx] <- coefs
        }
        return(par)
    }
    model$last.par.best <- set_b_j(model$last.par.best)
    model$model$par <- set_b_j(model$model$par)
    return(model)
}


#' @include get_predict.R
#' @rdname get_predict
#' @export
get_predict.sdmTMB <- function(
    model,
    newdata = get_modeldata(model),
    type = "response",
    re_form = NA,
    re_form_iid = NA,
    ...) {
    sdmTMB_check_supported(model)
    type <- sanitize_type(model, type, calling_function = "predictions")
    newdata <- as.data.frame(newdata)
    # `NULL` (include random effects) cannot travel through the `...` of
    # `predictions()`, because `utils::modifyList()` drops `NULL` elements.
    # `"all"` is accepted as an equivalent.
    if (identical(re_form, "all")) re_form <- NULL
    if (identical(re_form_iid, "all")) re_form_iid <- NULL
    # `predict()` requires a valid time column, even when the random fields are
    # excluded. A grid from `datagrid()` can hold an unobserved time (such as the
    # mean year) or no time at all. If time is not a predictor in the formula,
    # it has no effect on the fixed-effect prediction, so we use a fitted time.
    tm <- model$time
    fields_excluded <- identical(re_form, NA) || identical(re_form, ~0)
    if (is.character(tm) && length(tm) == 1 && fields_excluded &&
        tm %in% colnames(model$data) && !tm %in% all.vars(model$formula[[1]])) {
        fitted_times <- unique(model$data[[tm]])
        if (!tm %in% colnames(newdata)) {
            newdata[[tm]] <- fitted_times[1]
        } else if (!all(newdata[[tm]] %in% fitted_times)) {
            newdata[[tm]] <- fitted_times[1]
        }
    }
    Yhat <- stats::predict(
        model,
        newdata = newdata,
        type = type,
        re_form = re_form,
        re_form_iid = re_form_iid,
        ...
    )
    out <- data.table(estimate = as.vector(Yhat[["est"]]))
    out <- add_rowid(out, newdata)
    return(out)
}
