#' @include sanity_model.R
#' @include get_coef.R
#' @rdname get_coef
#' @export
get_coef.DirichletRegModel <- function(model, ...) {
    coefs <- model$coefficients
    return(coefs)
}


#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.DirichletRegModel <- function(model, coefs, ...) {
    model$coefficients <- coefs
    return(model)
}


#' @include get_predict.R
#' @rdname get_predict
#' @export
get_predict.DirichletRegModel <- function(model, newdata, ...) {
    pred <- stats::predict(model, newdata = newdata, ...)
    if (is.matrix(pred)) {
        grouped_prediction_frame(pred, model, newdata, frame = data.frame, labels = model$varnames)
    } else if (is.atomic(pred)) {
        prediction_table(as.vector(pred), newdata, frame = data.frame)
    } else {
        stop("Unexpected prediction output type from DirichletReg::predict().")
    }
}

#' @rdname sanitize_model_specific
#' @export
sanitize_model_specific.DirichletRegModel <- function(
    model,
    calling_function = "marginaleffects",
    ...
) {
    if (isTRUE(getOption("marginaleffects_safe", default = TRUE))) {
        warning(
            paste(
                "DirichletReg model support is experimental and numerical results",
                "have not been tested extensively. Contribute test cases at:",
                "https://github.com/vincentarelbundock/marginaleffects/issues/1636"
            ),
            call. = FALSE
        )
    }
    return(model)
}
