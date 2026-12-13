#' Refit a marginaleffects object with new data
#'
#' @param object A marginaleffects object (predictions, comparisons, or slopes)
#' @param ... Additional arguments passed to methods
#' @return A marginaleffects object
#' @export
refit <- function(object, ...) {
    UseMethod("refit")
}

#' @rdname refit
#' @param data Optional data frame to refit the underlying model
#' @param newdata Optional data frame to re-evaluate the marginaleffects call
#' @param vcov Optional logical or variance-covariance matrix specification to pass to the marginaleffects call
#' @details
#' If `data` is supplied, the underlying model is refitted using that data.
#' If `newdata` is supplied, the marginaleffects call is re-evaluated with the new data.
#' Both can be supplied together to refit the model and make predictions on new data.
#' @export
refit.marginaleffects <- function(object, data = NULL, newdata = NULL, vcov = NULL, ...) {
    # If both are NULL, return unchanged
    if (is.null(data) && is.null(newdata)) {
        return(object)
    }

    mfx <- attr(object, "marginaleffects")
    if (is.null(mfx)) {
        stop("Object does not have marginaleffects attributes")
    }

    model <- mfx@model

    # internal: `data` holds (resampled) rows of the stored model data
    data_is_modeldata <- isTRUE(list(...)[["marginaleffects_modeldata_rows"]])

    fit_again <- function(model, data) {
        # Arguments of the model call which reference objects outside `data`
        # (e.g. `weights = wvec`) would be re-evaluated against the original,
        # un-resampled vector while `data` holds resampled rows: silently
        # misaligned weights. Refuse rather than guess.
        call_model <- tryCatch(insight::get_call(model), error = function(e) NULL)
        if (!is.call(call_model)) {
            call_model <- mfx@call_model
        }
        if (is.call(call_model)) {
            for (arg in intersect(c("weights", "offset", "subset"), names(call_model))) {
                vars <- all.vars(call_model[[arg]])
                missing_vars <- setdiff(vars, colnames(data))
                if (length(missing_vars) > 0) {
                    stop_sprintf(
                        "Cannot refit the model: the `%s` argument of the model call refers to `%s`, which is not a column of the data used to fit the model. Refitting on resampled rows would misalign it. Please store it as a column of the data frame before fitting the model.",
                        arg,
                        toString(missing_vars)
                    )
                }
            }
        }
        # Issue #1803: see subset_is_positional()
        drop_subset <- data_is_modeldata && subset_is_positional(call_model, model, mfx@modeldata)
        # Try stats::update first
        model <- tryCatch(
            if (drop_subset) {
                stats::update(model, data = data, subset = NULL)
            } else {
                stats::update(model, data = data)
            },
            error = function(e) NULL
        )
        # Fallback: modify call and re-evaluate
        if (is.null(model)) {
            if (is.call(mfx@call_model) && "data" %in% names(mfx@call_model)) {
                call_new <- mfx@call_model
                call_new$data <- data
                if (drop_subset) {
                    call_new$subset <- NULL
                }
                model <- try(eval(call_new), silent = TRUE)
                if (inherits(model, "try-error")) {
                    stop("Failed to refit the model.", call. = FALSE)
                }
            } else {
                stop("Failed to refit model: no update method available", call. = FALSE)
            }
        }
        return(model)
    }

    # Step 1: Refit model if data is supplied
    if (!is.null(data)) {
        # For workflows, tidymodels provides its own fit.workflow method
        if (inherits(model, "workflow")) {
            model <- generics::fit(model, data = data)
        } else if (inherits(model, "model_fit")) {
            model <- fit_again(model[["fit"]], data = data)
        } else {
            model <- fit_again(model, data = data)
        }
        # Issue #1713: stats::update() stores the symbol `data` (not its
        # value) in the refitted model's call. Later data-extraction via
        # insight::get_data() would resolve that symbol in the formula's
        # environment and could pick up an unrelated global `data` variable.
        # Attach the data explicitly so `get_modeldata()` bypasses insight.
        # Issue #1803: attach only the rows used in fitting (after `subset`
        # and NA handling), when the model stores its frame; otherwise the
        # default `newdata` and modeldata-based contrasts (e.g., "sd") would
        # use excluded rows.
        fitted_rows <- recover_fitted_rows(model, data)
        model <- set_modeldata(model, if (is.null(fitted_rows)) data else fitted_rows)
    }

    # Step 2: Re-evaluate marginaleffects call
    call_new <- mfx@call
    call_new[["model"]] <- model

    if (!is.null(newdata)) {
        call_new[["newdata"]] <- newdata
    }

    if (!is.null(vcov)) {
        call_new[["vcov"]] <- vcov
    }

    result <- eval(call_new)
    return(result)
}

#' @rdname refit
#' @export
refit.predictions <- refit.marginaleffects

#' @rdname refit
#' @export
refit.comparisons <- refit.marginaleffects

#' @rdname refit
#' @export
refit.slopes <- refit.marginaleffects

#' @rdname refit
#' @export
refit.hypotheses <- refit.marginaleffects


# Issue #1803: the stored model data holds the fitted rows only. A `subset`
# which selects rows by position (e.g., `subset = 11:30`) refers to the
# original data, so it must not be applied again when the model is refit on
# resampled or reweighted rows of the model data. A `subset` which refers to
# variables (e.g., `subset = cyl == 4`) is kept.
subset_is_positional <- function(call_model, model, modeldata) {
    if (!is.call(call_model) || !"subset" %in% names(call_model)) {
        return(FALSE)
    }
    if (length(all.vars(call_model[["subset"]])) > 0) {
        return(FALSE)
    }
    n <- tryCatch(stats::nobs(model), error = function(e) NA_integer_)
    isTRUE(n == nrow(modeldata))
}
