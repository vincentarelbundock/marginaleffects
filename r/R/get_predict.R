#' Get predicted values from a model object (internal function)
#'
#' @return A data.frame of predicted values with a number of rows equal to the
#' number of rows in `newdata` and columns "rowid" and "estimate". A "group"
#' column is added for multivariate models or models with categorical outcomes.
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
prediction_type <- function(model, type, mfx) {
    caller <- if (is.null(mfx)) "predictions" else mfx@calling_function
    sanitize_type(model, type, calling_function = caller)
}


# Each column contains one outcome for all input rows. Keep this order so
# add_rowid() and the corresponding posterior draws align with the estimates.
grouped_prediction_frame <- function(pred, model, frame = data.table) {
    out <- frame(
        group = rep(colnames(pred), each = nrow(pred)),
        estimate = c(pred)
    )
    out$group <- group_to_factor(out$group, model)
    out
}


prediction_table <- function(pred, newdata) {
    add_rowid(data.table(estimate = pred), newdata)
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

    # Cached linear predictions only need the output formatting below.
    if ("pred" %in% names(dots)) {
        pred <- dots[["pred"]]
    } else {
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
    }

    # 1-d array to vector (e.g., {mgcv})
    if (is.array(pred) && length(dim(pred)) == 1) {
        pred <- as.vector(pred)
    }

    # 1-d array to vector (e.g., Gam from {gam})
    if (
        is.array(pred) &&
            length(dim(pred)) == 3 &&
            dim(pred)[1] == 1 &&
            dim(pred)[2] == 1 &&
            dim(pred)[3] > 1
    ) {
        pred <- as.vector(pred)
    }

    # phylolm
    if (isTRUE(checkmate::check_matrix(pred, ncols = 1))) {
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
        out <- data.frame(estimate = pred)

        # matrix with outcome levels as columns
    } else if (is.matrix(pred)) {
        if (is.null(colnames(pred))) {
            colnames(pred) <- seq_len(ncol(pred))
        }
        out <- grouped_prediction_frame(pred, model, frame = data.frame)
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

    add_rowid(out, newdata)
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
