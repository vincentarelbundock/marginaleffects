#' Get a named variance-covariance matrix from a model object
#'
#' Mostly for internal use, but can be useful because the output is consistent across model classes.
#' @inheritParams slopes
#' @return A named square matrix of variance and covariances. The names must match the coefficient names.
#' @rdname get_vcov
#' @export
get_vcov <- function(model, ...) {
    UseMethod("get_vcov", model)
}


# Draw-based adapters get uncertainty from predictions.
draws_vcov <- function(model, vcov) {
    if (!is.null(vcov) && !is.logical(vcov)) {
        warn_sprintf("The `vcov` argument is not supported for models of this class.")
    }
    sanitize_vcov(model, vcov)
    NULL
}


#' @rdname get_vcov
#' @export
get_vcov.default <- function(model, vcov = NULL, ...) {
    if (isFALSE(vcov)) {
        return(NULL)
    }

    vcov <- sanitize_vcov(model = model, vcov = vcov)
    if (isTRUE(checkmate::check_matrix(vcov))) {
        # A user-supplied matrix is stored and reused in several places: the
        # delta method, the vcov() extractor, and simulation draws. Aligning
        # it to coefficient order once, here, keeps every consumer positional
        # thereafter. The delta method re-aligned locally and was correct, but
        # the stored matrix reached the other consumers in user order, where
        # equal dimensions silently multiplied positionally.
        vcov <- align_vcov_to_coef(vcov, model, ...)
        return(vcov)
    }

    # {insight}
    args <- get_varcov_args(model, vcov)
    args[["x"]] <- model
    args[["component"]] <- "all"

    # 1st try: with arguments
    out <- myTryCatch(do_call(get("get_varcov", asNamespace("insight")), args))

    # 2nd try: without arguments
    if (!isTRUE(checkmate::check_matrix(out$value, min.rows = 1))) {
        out <- myTryCatch(insight::get_varcov(model))
        if (isTRUE(checkmate::check_matrix(out$value, min.rows = 1))) {
            msg <- "Unable to extract a variance-covariance matrix using this `vcov` argument. Standard errors are computed using the default variance instead. Perhaps the model or argument is not supported by the `sandwich` ('HC0', 'HC3', ~clusterid, etc.) package. If you believe that the model is supported by one of these two packages, you can open a feature request on Github."
            warn_sprintf(msg)
        }
    }

    if (!isTRUE(checkmate::check_matrix(out$value, min.rows = 1))) {
        msg <- "Unable to extract a variance-covariance matrix from this model."
        warning(msg, call. = FALSE)
        return(NULL)

        # valid matrix with warning
    } else if (!is.null(out$warning)) {
        warning(out$warning$message, call. = FALSE)
    }

    out <- out[["value"]]

    # problem: no row.names
    if (is.null(row.names(out))) {
        coefs <- get_coef(model)
        if (ncol(out) == length(coefs)) {
            termnames <- names(stats::coef(model))
            if (length(termnames) == ncol(out)) {
                colnames(out) <- termnames
                row.names(out) <- termnames
            }
        } else {
            return(NULL)
        }
    }

    # problem: duplicate colnames
    if (anyDuplicated(colnames(out)) == 0) {
        coefs <- get_coef(model, ...)
        # 1) Check above is needed for `AER::tobit` and others where `out`
        # includes Log(scale) but `coef` does not Dangerous for `oridinal::clm`
        # and others where there are important duplicate column names in
        # `out`, and selecting with [,] repeats the first instance.

        # 2) Sometimes out has more columns than coefs
        if (all(names(coefs) %in% colnames(out))) {
            out <- out[names(coefs), names(coefs), drop = FALSE]
        }
    }

    return(out)

    # NOTES:
    # survival::coxph with 1 regressor produces a vector
}


#' Take a `summary()` style `vcov` argument and convert it to
#' `insight::get_varcov()`
#'
#' @keywords internal
get_varcov_args <- function(model, vcov) {
    if (is.null(vcov) || isTRUE(checkmate::check_matrix(vcov))) {
        out <- list()
        return(out)
    }

    if (isTRUE(checkmate::check_formula(vcov))) {
        out <- list("vcov" = "vcovCL", "vcov_args" = list("cluster" = vcov))
        return(out)
    }

    if (
        isTRUE(checkmate::check_choice(vcov, "satterthwaite")) ||
            isTRUE(checkmate::check_choice(vcov, "kenward-roger"))
    ) {
        if (
            !isTRUE(inherits(model, "lmerMod")) &&
                !isTRUE(inherits(model, "lmerModTest"))
        ) {
            msg <- "Unable to compute Satterthwaite or Kenward-Roger corrections. These require a linear mixed model of class `lmerMod` or `lmerModTest`."
            stop(msg, call. = FALSE)
        }
        if (isTRUE(vcov == "satterthwaite")) {
            return(list())
        } else {
            return(list(vcov = "kenward-roger"))
        }
    }

    # `switch()` errors outright on anything but a length-1 vector, so only the
    # string shorthands go through it. Everything else takes the same route the
    # default branch would have taken.
    if (!is.character(vcov) || length(vcov) != 1L || is.na(vcov)) {
        return(list(vcov = vcov))
    }

    out <- switch(
        vcov,
        # Stata's `regress, vce(robust)` is HC1: HC0 rescaled by n / (n - k).
        # estimatr's se_type = "stata" and modelsummary's "stata" shortcut
        # agree. This was HC2 until 2026-08, which matched no Stata estimator.
        "stata" = list(vcov = "HC1"),
        "robust" = list(vcov = "HC3"),
        list(vcov = vcov)
    )
    return(out)
}


get_vcov_label <- function(vcov) {
    if (is.null(vcov)) {
        vcov <- ""
    }
    if (!is.character(vcov)) {
        return(NULL)
    }

    out <- switch(
        vcov,
        "stata" = "Stata",
        "robust" = "Robust",
        "kenward-roger" = "Kenward-Roger",
        "satterthwaite" = "Satterthwaite",
        "HC" = ,
        "HC0" = ,
        "HC1" = ,
        "HC2" = ,
        "HC3" = ,
        "HC4" = ,
        "HC4m" = ,
        "HC5" = ,
        "HAC" = ,
        "OPG" = vcov,
        "NeweyWest" = "Newey-West",
        "kernHAC" = "Kernel HAC",
        vcov
    )
    return(out)
}


#' internal get_vcov
#'
#' @export
#' @noRd
get_vcov.comparisons <- function(model, ...) {
    stats::vcov(model)
}

#' internal get_vcov
#'
#' @export
#' @noRd
get_vcov.slopes <- get_vcov.comparisons

#' internal get_vcov
#'
#' @export
#' @noRd
get_vcov.hypotheses <- get_vcov.comparisons

#' internal get_vcov
#'
#' @export
#' @noRd
get_vcov.predictions <- get_vcov.comparisons
