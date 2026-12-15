#' Get predicted values from a model object (internal function)
#'
#' @return A data frame with columns `rowid` and `estimate`. Each `rowid`
#' is the one-based position of the corresponding observation in this call's
#' `newdata`. For one prediction per row in input order, use
#' `seq_len(nrow(newdata))`. If predictions are reordered or subset, apply
#' the same operation to their positions. For multiple outcomes, repeat the
#' positions and identify the outcome in a `group` column.
#' @details The estimation engine can stack several interventions in one
#' call. It maps returned positions back to the original observations.
#' Custom methods should accept `model`, `newdata`, and `...` and should
#' not require the internal `mfx` object.
#' @rdname get_predict
#' @inheritParams slopes
#' @keywords internal
#' @export
get_predict <- function(
  model,
  newdata,
  type,
  mfx = NULL,
  newparams = NULL,
  ndraws = NULL,
  se.fit = NULL,
  ...
) {
    UseMethod("get_predict", model)
}


# Capabilities that depend only on the model class. Prediction types and
# family-specific analytic eligibility belong to get_prediction_jacobian_spec().
model_capabilities <- function(model) {
    joint <- inherits(model, c("brmsfit", "bart"))
    # A subclass may override predict(). Only known primary classes can
    # cache a design matrix, and only base lm/glm can retry a failed prediction.
    primary <- class(model)[1L]
    retry <- primary %in% c("lm", "glm")
    list(
        joint_prediction = joint,
        imputed = inherits(model, c("mira", "amest")),
        type_class = if (inherits(model, "model_fit")) "model_fit" else primary,
        learner = inherits(model, "Learner"),
        ordinal_family = inherits(model, "glmmTMB"),
        fixest = inherits(model, "fixest"),
        delta_method = !joint && !inherits(model, "stanreg"),
        pad_factors = !inherits(model, "mlogit"),
        matrix_retry = retry,
        matrix_cache = retry || primary %in% c(
            "rq", "ols", "lrm", "ivreg", "geeglm", "svyglm",
            "negbin", "rlm", "brglmFit", "fixest", "glm_weightit"
        )
    )
}


# Adapters choose when a supplied type needs validation. Direct calls lack
# the request context and use the predictions() defaults.
prediction_type <- function(model, type, mfx = NULL) {
    caller <- if (is.null(mfx)) "predictions" else mfx@calling_function
    sanitize_type(model, type, calling_function = caller)
}


# The adapter supplies estimates in output order. Ordinary predictions have
# one row per input, grouped predictions repeat the inputs for each outcome.
prediction_table <- function(pred, newdata, group = NULL, frame = data.table) {
    out <- if (is.null(group)) frame(estimate = pred) else frame(group = group, estimate = pred)
    add_rowid(out, newdata)
}


# A column represents one outcome. Fitted labels can differ from the training
# response levels, e.g. when nnet drops unused levels.
grouped_prediction_frame <- function(
    pred, model, newdata, frame = data.table, labels = NULL, fitted_levels = NULL
) {
    groups <- colnames(pred) %||% labels %||% fitted_levels
    groups <- if (length(fitted_levels) && all(groups %in% fitted_levels)) {
        factor(groups, levels = fitted_levels)
    } else {
        group_to_factor(groups, model, ncol(pred)) %||% as.character(seq_len(ncol(pred)))
    }
    prediction_table(as.vector(pred), newdata, rep(groups, each = nrow(pred)), frame)
}


# Keep the linear predictor before applying the inverse link. Analytical
# derivatives can reuse it when prediction used the cached model matrix.
cached_linear_prediction <- function(eta, newdata, frame = data.table) {
    out <- prediction_table(unname(eta), newdata, frame = frame)
    attr(out, "marginaleffects_linear_predictor") <- eta
    attr(out, "marginaleffects_model_matrix_used") <- TRUE
    out
}


# polr and svyolr drop the outcome dimension for a single input row.
# Issue #1803: keep the first of each duplicated pair across all outcomes.
predict_ordinal_probabilities <- function(model, newdata, type, mfx, ...) {
    type <- prediction_type(model, type, mfx)
    if (nrow(newdata) != 1L) {
        return(get_predict.default(model, newdata = newdata, type = type, ...))
    }
    paired <- newdata[c(1L, 1L), , drop = FALSE]
    out <- get_predict.default(model, newdata = paired, type = type, ...)
    out <- out[seq_len(nrow(out)) %% 2L == 1L, , drop = FALSE]
    add_rowid(out, newdata)
}


#' @rdname get_predict
#' @export
get_predict.default <- function(
  model,
  newdata = get_modeldata(model),
  type = "response",
  mfx = NULL,
  newparams = NULL,
  ndraws = NULL,
  se.fit = NULL,
  ...
) {
    dots <- list(...)

    if (is.null(type)) {
        type <- sanitize_type(model = model, type = type)
    }

    # Some predict methods raise warnings on unused arguments.
    unused <- c(
        "normalize_dydx", "eps", "numDeriv_method", "internal_call",
        "draw", "modeldata", "flag", "marginaleffects", "mfx"
    )
    dots <- dots[setdiff(names(dots), unused)]
    dots[["newdata"]] <- newdata
    dots[["type"]] <- type
    if (!is.null(newparams)) dots[["newparams"]] <- newparams

    # The first argument has different names across predict methods.
    pred <- suppressWarnings(do_call(stats::predict, c(list(model), dots)))

    # mgcv returns a 1-D array and Gam can return a 1 x 1 x n array.
    if (is.array(pred)) {
        shape <- dim(pred)
        if (length(shape) == 1L || (length(shape) == 3L && all(shape[1:2] == 1L) && shape[3] > 1L)) {
            pred <- as.vector(pred)
        }
    }

    # phylolm
    if (is.matrix(pred) && ncol(pred) == 1L) {
        pred <- drop(pred)
    }

    # atomic vector
    if (isTRUE(checkmate::check_atomic_vector(pred))) {
        # strip weird attributes added by some methods (e.g., predict.svyglm)
        # as.numeric is slow with large objects and we can't use is.numeric
        # to run it conditionally because objects of class "svystat" are
        # already numeric
        class(pred) <- "numeric"
        # names become row names in data.frame(), which triggers expensive
        # duplicate checks on large character vectors
        names(pred) <- NULL
        prediction_table(pred, newdata, frame = data.frame)
    } else if (is.matrix(pred)) {
        grouped_prediction_frame(pred, model, newdata, frame = data.frame)
    } else {
        stop(
            sprintf(
                "Unable to extract predictions of type %s from a model of class %s. Please report this problem, along with reproducible code and data on Github: https://github.com/vincentarelbundock/marginaleffects/issues",
                type,
                class(model)[1]
            ),
            call. = FALSE
        )
    }
}


get_predict_error <- function(model, newdata = NULL, ...) {
    pred_result <- myTryCatch(get_predict(model, newdata = newdata, ...))

    if (inherits(pred_result$value, "data.frame")) {
        out <- pred_result$value
        return(out)
    } else {
        if (
            inherits(pred_result$error, "rlang_error") &&
                isTRUE(grepl("the object should be", pred_result$error$message))
        ) {
            stop_sprintf(pred_result$error$message)
        }

        msg <- "Unable to compute predicted values with this model. This error can arise when `get_modeldata()` is unable to extract the dataset from the model object, or when the original data frame (usually in the global environment) was modified since fitting the model. Make sure the original data object is unchanged and/or try to supply a different dataset to the `newdata` argument."
        if (!is.null(pred_result$error)) {
            msg <- c(
                msg,
                "\n\n",
                "In addition, this error message was raised:",
                "\n",
                pred_result$error$message
            )
        }
        msg <- c(
            msg,
            "\n\n",
            "Bug Tracker: https://github.com/vincentarelbundock/marginaleffects/issues"
        )
        stop_sprintf(msg)
    }
}
