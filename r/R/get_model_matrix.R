#' Get a named model matrix
#'
#' @inheritParams slopes
#' @rdname get_model_matrix
#' @keywords internal
#' @export
get_model_matrix <- function(model, newdata, mfx = NULL) {
    UseMethod("get_model_matrix", model)
}


#' @rdname get_model_matrix
#' @keywords internal
#' @export
get_model_matrix.default <- function(model, newdata, mfx = NULL) {
    NULL
}


# Matrix-only derivative adapters and the inference engine must agree on
# whether the built-in analytic derivative can be requested.
analytic_jacobian_enabled <- function(custom = settings_get("jacobian_function")) {
    isTRUE(getOption("marginaleffects_analytic_jacobian", default = TRUE)) && is.null(custom)
}


model_has_effective_offset <- function(model) {
    # The terms and call are consulted before the stored $offset component,
    # not after it: several supported classes (quantreg::rq, rms::ols) fit
    # formula offsets without ever storing an $offset element, so gating on
    # the component would skip the formula check in exactly the case it
    # exists for.
    tt <- tryCatch(stats::terms(model), error = function(e) NULL)
    if (length(attr(tt, "offset")) > 0L) {
        return(TRUE)
    }
    cl <- tryCatch(model$call, error = function(e) NULL)
    # An explicit `offset = NULL` argument is stored in the call but names no
    # offset; only a non-NULL argument disqualifies.
    if ("offset" %in% names(cl) && !is.null(cl[["offset"]])) {
        return(TRUE)
    }
    offset <- tryCatch(model[["offset"]], error = function(e) NULL)
    if (is.null(offset)) {
        return(FALSE)
    }
    !is.numeric(offset) || anyNA(offset) || any(offset != 0)
}


# Keep the dense adapter for subclasses and aliased fits. Transformed terms
# are allowed: one which depends on the whole grid, such as I(x - mean(x)),
# fails the row probe in try_xtx_design() and also uses the dense adapter.
xtx_supported <- function(model) {
    (identical(class(model), "lm") || identical(class(model), c("glm", "lm"))) &&
        !anyNA(model$coefficients) &&
        requireNamespace("XtX", quietly = TRUE) &&
        all(c("design_matrix", "design_finite", "design_statistic", "quadratic_diagonal") %in% getNamespaceExports("XtX"))
}


# Check the fitted contrasts and coefficient order against the same dense
# adapter used without XtX. Never use a partial or reordered design.
try_xtx_design <- function(model, nd) {
    tryCatch({
        X <- XtX::design_matrix(model, newdata = nd, fallback = FALSE)
        if (!inherits(X, "xtx_matrix") || nrow(X) != nrow(nd) ||
            !identical(colnames(X), names(model$coefficients)) ||
            !isTRUE(XtX::design_finite(X))) return(NULL)
        rows <- unique(round(seq(1, nrow(nd), length.out = min(nrow(nd), 20L))))
        ref <- get_model_matrix(model, nd[rows, , drop = FALSE])
        probe <- as.matrix(X[rows, , drop = FALSE])
        if (identical(colnames(ref), colnames(X)) &&
            identical(dim(ref), dim(probe)) && isTRUE(all(ref == probe))) X
    }, error = function(e) NULL)
}


# Counterfactual design: share every variable of `base` except `column`.
# Only for models whose terms are plain variables. NULL requests the dense adapter.
replace_xtx_variable <- function(base, column, value) {
    if (!column %in% all.vars(stats::terms(base))) return(base)
    tryCatch({
        old <- eval(bquote(with(base, .(as.name(column)))))
        if (is.factor(old)) {
            value <- factor(as.character(value), levels = levels(old), ordered = is.ordered(old))
            if (anyNA(value)) return(NULL)
        } else if (!is.numeric(old) || !(is.numeric(value) || is.logical(value)) || !all(is.finite(value))) {
            return(NULL)
        }
        # Splice the values: a predictor can have the name of a local variable.
        eval(bquote(within(base, .(as.name(column)) <- .(value))))
    }, error = function(e) NULL)
}


is_cached_design <- function(x) {
    is.matrix(x) || inherits(x, "xtx_matrix")
}


#' Add model matrix attribute to newdata
#' @param mfx marginaleffects object
#' @param newdata data frame to add attributes to
#' @param model model object; used only when `mfx` is unavailable
#' @keywords internal
#' @noRd
add_model_matrix_attribute <- function(mfx = NULL, newdata = NULL, model = NULL,
                                       structured = FALSE,
                                       cache = model_capabilities(model)$matrix_cache && !model_has_effective_offset(model)) {
    # Direct retry calls supply model and newdata without a request.
    if (!is.null(mfx)) {
        if (is.null(model)) model <- mfx@model
        if (is.null(newdata)) newdata <- mfx@newdata
    }
    if (is.null(model) || is.null(newdata) || nrow(newdata) == 0 ||
        !cache) {
        return(newdata)
    }

    # stats::model.matrix creates all-0 columns with splines::bs() and other functions
    funs <- grep("factor\\(|\\(Intercept|bs\\(", colnames(newdata), value = TRUE)
    if (length(funs) > 0) {
        return(newdata)
    }

    # subset variables for listwise deletion
    if (is.null(mfx)) {
        # Exact lm/glm retries can let their terms object select the required
        # columns directly, without propagating the full marginaleffects state
        # through every model-specific prediction method.
        nd <- as.data.frame(newdata)
    } else {
        vars <- unlist(mfx@variable_names_predictors, use.names = FALSE)
        vars <- c(vars, unlist(mfx@variable_names_response, use.names = FALSE))
        vars <- intersect(vars, colnames(newdata))
        nd <- as.data.frame(newdata)[, vars, drop = FALSE]
    }

    # This cache is optional. Model-specific matrix methods should fail closed
    # without paying the connection overhead of hush()/capture.output().
    MM <- suppressMessages(suppressWarnings(
        tryCatch(
            {
                design <- if (structured) try_xtx_design(model, nd)
                if (is.null(design)) get_model_matrix(model, newdata = nd, mfx = mfx) else design
            },
            error = function(e) NULL
        )
    ))

    # Cached consumers align rows positionally and coefficients by column name.
    # Dropping unused observation labels avoids retaining one string per row in
    # prediction Jacobians and other long-data inference objects. Every method
    # above constructs a fresh matrix, so removing dimnames by reference is safe
    # and avoids copying the complete numeric payload.
    if (is.matrix(MM)) {
        data.table::setattr(MM, "dimnames", list(NULL, colnames(MM)))
    }

    attr(newdata, "marginaleffects_model_matrix") <- MM
    return(newdata)
}


#' Attach a model matrix after `stats::predict()` failed
#'
#' `get_predict()` methods that can compute a linear predictor from
#' `X %*% beta` call this to build the model matrix on demand, rather than
#' giving up on the error raised by `stats::predict()`. When no usable matrix
#' can be built, the original error is re-raised so unrelated failures keep
#' their own message.
#'
#' @param model model object
#' @param newdata data frame to add attributes to
#' @param beta coefficient vector the matrix columns must match
#' @param error condition raised by `stats::predict()`
#' @keywords internal
#' @noRd
model_matrix_retry <- function(model, newdata, beta, error) {
    if (!model_capabilities(model)$matrix_retry) {
        stop(error)
    }
    newdata <- add_model_matrix_attribute(
        newdata = newdata,
        model = model
    )
    MM <- attr(newdata, "marginaleffects_model_matrix")
    if (!isTRUE(checkmate::check_matrix(MM)) || ncol(MM) != length(beta)) {
        stop(error)
    }
    return(newdata)
}


dense_design <- function(X) {
    if (!requireNamespace("XtX", quietly = TRUE)) {
        stop_sprintf("Install XtX to extract the structured matrix from this saved result.")
    }
    as.matrix(X)
}


dense_jacobian <- function(J) {
    if (!inherits(J, "xtx_matrix")) return(J)
    J <- dense_design(J)
    attributes(J) <- list(dim = dim(J), dimnames = list(NULL, colnames(J)))
    J
}
