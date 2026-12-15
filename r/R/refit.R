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

    # Step 1: Refit model if data is supplied
    if (!is.null(data)) {
        model <- refit_model(model, data = data, mfx = mfx, data_is_modeldata = data_is_modeldata)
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
    } else {
        inferences_args <- attr(call_new, "marginaleffects_inferences_args", exact = TRUE)
        if (!is.null(inferences_args)) {
            call_new <- as.call(c(as.list(call_new), inferences_args))
        }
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


# Refit `model` on `data`, with methods in the `methods_*.R` files. `mfx` is
# the `marginaleffects_internal` object. `data_is_modeldata` is `TRUE` when
# `data` holds (resampled) rows of the stored model data. `weights` are the
# random weights of `inferences(method = "fwb")`, with `data` the model data.
refit_model <- function(model, data, mfx, data_is_modeldata = FALSE, weights = NULL, ...) {
    UseMethod("refit_model", model)
}


refit_model.default <- function(model, data, mfx, data_is_modeldata = FALSE, weights = NULL, ...) {
    if (!is.null(weights)) {
        return(refit_model_weights(model, data = data, weights = weights))
    }
    # Arguments of the model call which reference objects outside `data`
    # (e.g. `weights = wvec`) would be re-evaluated against the original,
    # un-resampled vector while `data` holds resampled rows: silently
    # misaligned weights. Refuse rather than guess.
    call_model <- tryCatch(insight::get_call(model), error = function(e) NULL)
    if (!is.call(call_model)) {
        call_model <- mfx@call_model
    }
    # Issue #1803: see subset_already_applied()
    drop_subset <- data_is_modeldata && subset_already_applied(call_model, model, mfx@modeldata)
    if (is.call(call_model)) {
        args <- c("weights", "offset", if (!drop_subset) "subset")
        for (arg in intersect(args, names(call_model))) {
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


# Refit with `weights` in place of the model weights: update the model's call
# and evaluate it on `data` (the rows the weights correspond to; NA rows
# already dropped), in the formula environment so function-local data and
# variables resolve.
refit_model_weights <- function(model, data, weights, call_model = insight::get_call(model)) {
    if (subset_already_applied(call_model, model, data)) {
        call_model[["subset"]] <- NULL
    }
    call_model[["weights"]] <- weights
    if ("data" %in% names(call_model)) {
        call_model[["data"]] <- data
    }
    env <- tryCatch(environment(stats::formula(model)), error = function(e) NULL)
    if (is.null(env)) {
        env <- parent.frame()
    }
    eval(call_model, envir = env)
}


# Issue #1803: the stored model data holds the fitted rows only, so the `subset`
# of the model call is already applied to it. Applying it again to resampled
# or reweighted rows of the model data is wrong when it selects rows by
# position (`subset = 11:30`) or relative to the sample (`subset = x > mean(x)`),
# and impossible when it uses a variable which is not in the model.
subset_already_applied <- function(call_model, model, modeldata) {
    if (!is.call(call_model) || !"subset" %in% names(call_model)) {
        return(FALSE)
    }
    n <- tryCatch(stats::nobs(model), error = function(e) NA_integer_)
    if (isTRUE(n == nrow(modeldata))) {
        return(TRUE)
    }
    # nobs() leaves out the observations with zero weights
    n <- tryCatch(nrow(stats::model.frame(model)), error = function(e) NA_integer_)
    isTRUE(n == nrow(modeldata))
}
