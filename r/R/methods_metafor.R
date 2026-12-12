#' Check that a `metafor` model is supported
#'
#' `predict.rma()` has no `newdata` argument. We compute the fixed part of the
#' model, X(newdata) %*% beta, from the moderator formula. This works for
#' `rma.uni` models fitted with `mods = ~ ...`.
#' @noRd
metafor_check_supported <- function(model) {
    if (!inherits(model, "rma.uni") || inherits(model, "rma.ls")) {
        stop_sprintf(
            "Only models of class `rma.uni` are supported. Models of class `%s` are not.",
            class(model)[1]
        )
    }
    if (is.null(model$formula.mods)) {
        if (isTRUE(model$int.only)) {
            stop_sprintf("`rma.uni` models without moderators are not supported.")
        }
        stop_sprintf("`rma.uni` models must be fitted with the formula interface (`mods = ~ ...`). Models fitted with a moderator matrix are not supported.")
    }
    # Stateful transformations are re-evaluated on `newdata`, and metafor does
    # not store the information needed to reuse the values from the fit.
    f <- paste(deparse(model$formula.mods), collapse = " ")
    stateful <- c("poly", "scale", "ns", "bs", "cut", "rank", "mgcv::s", "s")
    pattern <- paste0("(^|[^[:alnum:]._])(", paste(stateful, collapse = "|"), ")\\(")
    if (grepl(pattern, f)) {
        stop_sprintf(
            "Moderator formulas with data-dependent transformations such as `poly()` or `scale()` are not supported. Create the transformed variables in the data or use `I()`."
        )
    }
    return(invisible(model))
}


# `insight::get_data()` can fail for `rma` models when `additional_variables`
# is passed, which `get_modeldata()` does. `rma` objects store the `data`
# argument of the call, so we use it as a fallback.
metafor_data <- function(model) {
    out <- get_modeldata(model)
    if (is.null(out) && is.data.frame(model$data)) {
        out <- as.data.frame(model$data)
    }
    return(out)
}


# design matrix of the fixed part of the model for a new dataset
metafor_model_matrix <- function(model, newdata) {
    tt <- stats::delete.response(stats::terms(model$formula.mods))
    fit_data <- metafor_data(model)
    if (is.null(fit_data)) {
        stop_sprintf("Unable to retrieve the data of this `rma.uni` model. Use `set_modeldata()` to attach it.")
    }
    xlev <- stats::.getXlevels(tt, stats::model.frame(tt, data = fit_data, na.action = stats::na.pass))
    mf <- stats::model.frame(tt, data = as.data.frame(newdata), xlev = xlev, na.action = stats::na.pass)
    X <- stats::model.matrix(tt, mf)
    colnames(X) <- sub("^\\(Intercept\\)$", "intrcpt", colnames(X))
    nm <- rownames(model$beta)
    if (!all(nm %in% colnames(X))) {
        stop_sprintf("Unable to reconstruct the model matrix of this `rma.uni` model from its moderator formula.")
    }
    # columns dropped by metafor for rank deficiency are not in `beta`
    X <- X[, nm, drop = FALSE]
    return(X)
}


#' @include sanity_model.R
#' @rdname sanitize_model_specific
#' @export
sanitize_model_specific.rma <- function(model, ...) {
    metafor_check_supported(model)
    if (is.null(get_modeldata(model)) && is.data.frame(model$data)) {
        model <- set_modeldata(model, model$data)
    }
    return(model)
}


#' @include get_coef.R
#' @rdname get_coef
#' @export
get_coef.rma.uni <- function(model, ...) {
    metafor_check_supported(model)
    out <- as.vector(model$beta)
    names(out) <- rownames(model$beta)
    return(out)
}


#' @include get_vcov.R
#' @rdname get_vcov
#' @export
get_vcov.rma.uni <- function(model, vcov = NULL, ...) {
    if (!is.null(vcov) && !isTRUE(checkmate::check_flag(vcov))) {
        stop_sprintf("The `vcov` argument is not supported for models of this class.")
    }
    metafor_check_supported(model)
    out <- model$vb
    dimnames(out) <- list(rownames(model$beta), rownames(model$beta))
    return(out)
}


#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.rma.uni <- function(model, coefs, ...) {
    metafor_check_supported(model)
    model$beta[, 1] <- coefs
    if (!is.null(model$b)) {
        model$b[, 1] <- coefs
    }
    return(model)
}


#' @include get_predict.R
#' @rdname get_predict
#' @export
get_predict.rma.uni <- function(model, newdata = get_modeldata(model), type = "response", ...) {
    metafor_check_supported(model)
    X <- metafor_model_matrix(model, newdata)
    out <- data.table(estimate = as.vector(X %*% model$beta))
    out <- add_rowid(out, newdata)
    return(out)
}
