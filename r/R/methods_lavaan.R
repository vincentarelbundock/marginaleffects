#' @rdname get_coef
#' @export
get_coef.lavaan <- function(model, ...) {
    out <- lavaan::coef(model)
    stats::setNames(as.numeric(out), names(out))
}


#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.lavaan <- function(model, coefs, ...) {
    terms <- names(get_coef(model))
    if (anyDuplicated(terms) || anyDuplicated(names(coefs)) ||
        !setequal(terms, names(coefs))) {
        stop_sprintf("Unable to match the free coefficients in this `lavaan` model.")
    }

    # The coefficient vector follows parameter-table row order, but lavaan
    # inserts values into the model matrices by free parameter index.
    free <- model@ParTable$free
    idx <- which(free > 0L)
    if (!identical(sort(free[idx]), seq_along(idx))) {
        stop_sprintf("Cannot replace free parameters with shared indices in a `lavaan` model.")
    }
    values <- unname(coefs[terms])
    model@ParTable$est[idx] <- values
    model@Fit@est[idx] <- values
    model@Fit@x <- model@ParTable$est[idx][order(free[idx])]
    model@Model <- lavaan::lav_model_set_parameters(model@Model, model@Fit@x)
    model@implied <- lavaan::lav_model_implied(model@Model)
    model
}


#' @rdname get_vcov
#' @export
get_vcov.lavaan <- function(model, vcov = NULL, ...) {
    if (isFALSE(vcov)) return(NULL)
    if (!is.null(vcov) && !isTRUE(vcov) && !is.matrix(vcov)) {
        stop_sprintf("For `lavaan` models, `vcov` must be TRUE, FALSE, NULL, or a covariance matrix.")
    }
    pt <- lavaan::parTable(model)
    coefs <- get_coef(model)
    if (any(pt$op %in% c("==", "<", ">")) ||
        anyDuplicated(pt$free[pt$free > 0L]) ||
        anyDuplicated(names(coefs))) {
        stop_sprintf("Inference for `lavaan` models with parameter constraints or duplicate coefficient names is unavailable. Use `vcov = FALSE` for point estimates.")
    }
    if (!lavaan::lavInspect(model, "options")$meanstructure) {
        stop_sprintf("Inference for `lavaan` models requires `meanstructure = TRUE`. Refit the model or use `vcov = FALSE`.")
    }
    out <- if (is.matrix(vcov)) vcov else unclass(lavaan::vcov(model))
    n <- length(coefs)
    if (!is.matrix(out) || !is.numeric(out) || !identical(dim(out), c(n, n)) ||
        any(!is.finite(out)) || anyDuplicated(colnames(out)) || anyDuplicated(rownames(out))) {
        stop_sprintf("A finite covariance matrix for all free `lavaan` coefficients is required. Use `vcov = FALSE` for point estimates.")
    }
    align_vcov_to_coef(out, model)
}


#' @rdname sanitize_model_specific
#' @param xnames,ynames Character vectors of observed conditioning variables
#'   and outcomes for `lavaan` models.
#' @export
sanitize_model_specific.lavaan <- function(
    model, calling_function = "marginaleffects", xnames = NULL, ynames = NULL, ...
) {
    insight::check_if_installed("lavaan", minimum_version = "0.7-4", prompt = FALSE)
    if (lavaan::lavInspect(model, "ngroups") != 1L ||
        lavaan::lavInspect(model, "nlevels") != 1L ||
        lavaan::lavInspect(model, "categorical")) {
        stop_sprintf("Only single-group, single-level `lavaan` models with continuous outcomes are supported.")
    }
    if (!lavaan::lavInspect(model, "converged")) {
        stop_sprintf("The `lavaan` model did not converge.")
    }
    opts <- lavaan::lavInspect(model, "options")
    if (isTRUE(opts$std.ov) || isTRUE(opts$conditional.x)) {
        stop_sprintf("`lavaan` models with `std.ov = TRUE` or `conditional.x = TRUE` are not supported.")
    }
    if (calling_function %in% c("predictions", "comparisons")) {
        lavaan_prediction_variables(model, xnames, ynames)
    }
    model
}


#' @export
sanity_inferences_model.lavaan <- function(model, method, ...) {
    if (!identical(method, "delta")) {
        stop_sprintf("Only delta-method inference is supported for `lavaan` models.")
    }
}


lavaan_modeldata <- function(model, modeldata) {
    fitted <- tryCatch(lavaan::lavInspect(model, "data"), error = function(e) NULL)
    if (!is.matrix(fitted)) return(modeldata)
    if (!is.null(modeldata) && all(colnames(fitted) %in% names(modeldata))) {
        # insight may find the original data or recover only the fitted rows.
        # Keep additional columns only when their row alignment is verifiable.
        if (nrow(modeldata) == lavaan::lavInspect(model, "norig")) {
            modeldata <- modeldata[lavaan::lavInspect(model, "case.idx"), , drop = FALSE]
        }
        observed <- as.matrix(as.data.frame(modeldata)[colnames(fitted)])
        if (isTRUE(all.equal(observed, fitted, check.attributes = FALSE, tolerance = 0))) {
            return(modeldata)
        }
    }
    as.data.frame(fitted)
}


lavaan_prediction_variables <- function(model, xnames, ynames) {
    xnames <- xnames %||% lavaan::lavNames(model, "ov.x")
    ynames <- ynames %||% lavaan::lavNames(model, "ov.y")
    observed <- lavaan::lavNames(model, "ov")
    if (!is.character(xnames) || !length(xnames) || anyDuplicated(xnames) ||
        !all(xnames %in% observed)) {
        stop_sprintf("`xnames` must specify one or more distinct observed conditioning variables.")
    }
    if (!is.character(ynames) || !length(ynames) || anyDuplicated(ynames) ||
        !all(ynames %in% observed)) {
        stop_sprintf("`ynames` must specify one or more distinct observed outcomes.")
    }
    if (length(intersect(xnames, ynames))) {
        stop_sprintf("`xnames` and `ynames` must be disjoint.")
    }
    list(xnames = xnames, ynames = ynames, observed = observed)
}


#' @rdname get_predict
#' @param xnames,ynames Character vectors of observed conditioning variables
#'   and outcomes for `lavaan` models.
#' @export
get_predict.lavaan <- function(model, newdata = NULL, ..., xnames = NULL, ynames = NULL) {
    vars <- lavaan_prediction_variables(model, xnames, ynames)
    if (!is.null(newdata)) {
        missing <- setdiff(vars$xnames, names(newdata))
        if (length(missing)) {
            stop_sprintf("Conditioning variables missing from `newdata`: %s.", toString(missing))
        }
        newdata <- as.data.frame(newdata)
        # lavPredictY() requires columns for observed variables even when
        # their values are not used in the conditional mean.
        for (v in setdiff(vars$observed, names(newdata))) {
            newdata[[v]] <- rep(NA_real_, nrow(newdata))
        }
    }
    pred <- lavaan::lavPredictY(model, newdata = newdata, xnames = vars$xnames, ynames = vars$ynames)
    if (!is.matrix(pred) || (!is.null(newdata) && nrow(pred) != nrow(newdata))) {
        stop_sprintf("`lavaan::lavPredictY()` did not return one prediction per observation and outcome.")
    }
    if (ncol(pred) == 1L) return(prediction_table(as.vector(pred)))
    grouped_prediction_frame(pred, model, newdata %||% pred, fitted_levels = vars$ynames)
}
