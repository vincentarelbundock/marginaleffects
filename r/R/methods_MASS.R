#' @include get_coef.R
#' @rdname get_coef
#' @export
get_coef.polr <- function(model, ...) {
    out <- insight::get_parameters(model)
    out <- stats::setNames(out$Estimate, out$Parameter)
    names(out) <- gsub("Intercept: ", "", names(out))
    return(out)
}


#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.polr <- function(model, coefs, ...) {
    # in basic model classes coefficients are named vector
    idx <- match(names(model$coefficients), names(coefs))
    model[["coefficients"]] <- coefs[idx]
    idx <- match(names(model$zeta), names(coefs))
    model[["zeta"]] <- coefs[idx]
    model
}


#' @include get_group_names.R
#' @rdname get_group_names
#' @export
get_group_names.polr <- function(model, ...) {
    resp <- insight::get_response(model)
    if (is.factor(resp)) {
        out <- levels(resp)
    } else {
        out <- unique(resp)
    }
    return(out)
}


# With `newdata`, `predict.polr()` leaves the offset out of the linear
# predictor, which gives wrong estimates. `get_predict()` always supplies
# `newdata`, so models with an offset are rejected.
sanity_polr_offset <- function(model) {
    if (model_has_effective_offset(model)) {
        stop_sprintf("`polr` models with an offset are not supported, because `MASS::predict.polr()` ignores the offset when `newdata` is supplied.")
    }
    invisible(model)
}


#' @include sanity_model.R
#' @rdname sanitize_model_specific
#' @export
sanitize_model_specific.polr <- function(model, calling_function = NULL, ...) {
    # `hypotheses()` on a model tests its coefficients, without predictions.
    if (!identical(calling_function, "hypotheses")) {
        sanity_polr_offset(model)
    }
    return(model)
}


#' @include get_predict.R
#' @rdname get_predict
#' @export
get_predict.polr <- function(
    model,
    newdata = get_modeldata(model),
    type = "probs",
    mfx = NULL,
    ...) {
    # Direct callers bypass `sanitize_model_specific.polr()`.
    sanity_polr_offset(model)

    calling_function <- if (!is.null(mfx)) mfx@calling_function else "predictions"
    type <- sanitize_type(model, type, calling_function = calling_function)

    # hack: 1-row newdata returns a vector, so get_predict.default does
    # not learn about groups
    hack <- FALSE
    if (nrow(newdata) == 1) {
        hack <- TRUE
        newdata <- newdata[c(1, 1), , drop = FALSE]
    }

    out <- get_predict.default(model, newdata = newdata, type = type, ...)

    if (hack) {
        out <- out[seq_len(nrow(out)) %% 2 == 1, , drop = FALSE]
        newdata <- newdata[seq_len(nrow(newdata)) %% 2 == 1, , drop = FALSE]
    }

    out <- add_rowid(out, newdata)

    return(out)
}


#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.glmmPQL <- function(model, coefs, ...) {
    model[["coefficients"]][["fixed"]][names(coefs)] <- coefs
    model
}


#' @rdname get_predict
#' @export
get_predict.glmmPQL <- function(
    model,
    newdata = get_modeldata(model),
    type = "response",
    mfx = NULL,
    ...) {
    out <- stats::predict(model, newdata = newdata, type = type, ...)
    out <- data.table(estimate = out)
    out <- add_rowid(out, newdata)
    return(out)
}


#' @rdname get_vcov
#' @export
get_vcov.lda <- function(model, ...) {
    return(NULL)
}



#' @rdname get_predict
#' @export
get_predict.lda <- function(
    model,
    newdata = get_modeldata(model),
    type = "class",
    ...) {
    # Issue #1803: forward the arguments of MASS:::predict.lda (they change
    # the posterior and the class). Other arguments in ... are internal.
    dots <- list(...)
    dots <- dots[intersect(names(dots), valid_predict_dots()[["lda"]])]
    out <- do.call(stats::predict, c(list(model, newdata = newdata), dots))
    if (type == "class") {
        out <- data.table(estimate = out$class)
    } else if (type == "posterior") {
        out <- data.table::melt(data.table::data.table(out$posterior),
            variable.name = "group", value.name = "estimate")
    }
    out <- add_rowid(out, newdata)
    return(out)
}


#' @rdname get_model_matrix
#' @export
get_model_matrix.negbin <- function(model, newdata, mfx = NULL) {
    get_model_matrix.glm(model, newdata, mfx = mfx)
}


#' @noRd
#' @export
get_prediction_jacobian_spec.negbin <- function(model, type, ...) {
    prediction_jacobian_spec_glm_family(model, "negbin", type)
}


#' @rdname get_model_matrix
#' @export
get_model_matrix.rlm <- function(model, newdata, mfx = NULL) {
    get_model_matrix.lm(model, newdata, mfx = mfx)
}


#' @noRd
#' @export
get_prediction_jacobian_spec.rlm <- function(model, type, ...) {
    prediction_jacobian_spec_linear(model, "rlm", type, "response")
}
