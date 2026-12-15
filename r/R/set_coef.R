#' Internal function to set coefficients
#'
#' Set the coefficients in a model to different values and return the modified object (internal function)
#'
#' @rdname set_coef
#' @param model object to modify
#' @param coefs vector of coefficients to insert in the model object
#' @export
#' @keywords internal
#' @return Model object of the same class as the `model` argument, but with
#'   different stored coefficients.
#' @details To compute the variance of marginal effects we need to take the
#' Jacobian with
# respect to the model coefficients. These functions manipulate model objects
# to change the coefficients stored internally, which changes the output of the
# `predict()` function.
set_coef <- function(model, coefs, ...) {
    UseMethod("set_coef")
}

#' @rdname set_coef
#' @export
set_coef.default <- function(model, coefs, ...) {
    # in basic model classes coefficients are named vector
    # in ordinal::clm models, there are sometimes duplicates, so name matching doesn't work
    # sometimes names are backticked, others not Issue #1005
    a <- gsub("`", "", names(coefs))
    b <- gsub("`", "", names(model$coefficients))
    flag <- length(model[["coefficients"]]) == length(coefs) && all(a == b)
    if (flag) {
        model[["coefficients"]] <- coefs
    } else {
        model[["coefficients"]][names(coefs)] <- coefs
    }
    model
}


set_ordinal_coef <- function(model, coefs, prefixed_thresholds = FALSE) {
    idx <- match(names(model$coefficients), names(coefs))
    model[["coefficients"]] <- coefs[idx]

    # thresholds can be named either "1|2" or "Intercept: 1|2"
    zeta_names <- names(model$zeta)
    idx <- match(zeta_names, names(coefs))
    if (prefixed_thresholds && anyNA(idx)) {
        zeta_alt <- paste("Intercept:", zeta_names)
        idx_alt <- match(zeta_alt, names(coefs))
        idx <- ifelse(is.na(idx), idx_alt, idx)
    }
    model[["zeta"]] <- coefs[idx]
    model
}
