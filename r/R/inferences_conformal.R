# Shared utilities for conformal prediction methods

get_conformal_score <- function(x, score, mfx = NULL) {
    if (is.null(mfx)) {
        mfx <- attr(x, "marginaleffects")
    }
    model <- mfx@model
    response <- get_conformal_response(x, model)
    if (!is.numeric(response) && score != "softmax") {
        stop_sprintf(
            'The response must be numeric. Did you want to use `conformal_score="softmax"`?'
        )
    }
    if (score == "residual_abs") {
        out <- abs(response - x$estimate)
    } else if (score == "residual_sq") {
        out <- (response - x$estimate)^2
        attr(out, "residual_abs") <- abs(response - x$estimate)
    } else if (score == "softmax") {
        response <- x[[insight::find_response(model)]]
        # Issue #1803: one row per class (e.g., multinomial models) takes
        # precedence, including with a numeric 0/1 response
        if ("group" %in% colnames(x)) {
            idx <- as.character(response) == as.character(x$group)
            if (!any(idx)) {
                stop_sprintf("No matching group found for conformal score computation.")
            }
            out <- 1 - x$estimate[idx]
        } else if (is.numeric(response) && is_binary(response)) {
            # See p.4 of Angelopoulos, Anastasios N., and Stephen Bates. 2022. "A
            # Gentle Introduction to Conformal Prediction and Distribution-Free
            # Uncertainty Quantification." arXiv.
            # https://doi.org/10.48550/arXiv.2107.07511.
            # 1 minus the softmax output of the true class
            out <- ifelse(response == 1, 1 - x$estimate, x$estimate)
        } else {
            stop_sprintf("Failed to compute the conformity score.")
        }
    }
    return(out)
}


get_conformal_bounds <- function(x, score, conf_level, mfx = NULL) {
    if (is.null(mfx)) {
        mfx <- attr(x, "marginaleffects")
    }
    model <- mfx@model
    response_name <- insight::find_response(model)
    response <- x[[response_name]]
    resid <- attr(score, "residual_abs")
    if (is.null(resid)) {
        resid <- score
    }
    # Finite-sample split-conformal quantile: the ceiling((n + 1) * conf_level)-th
    # smallest calibration score. A sample quantile picked an order statistic
    # one too low for most calibration sizes, which under-covered.
    n <- length(score)
    k <- conformal_rank(n, conf_level, "calibration set")
    if (is.infinite(k)) {
        d <- Inf
        q <- Inf
    } else {
        ord <- order(score)
        d <- resid[ord][k]
        q <- score[ord][k]
    }
    if ("group" %in% colnames(x)) {
        # Issue #1803: a class belongs to the set when its score 1 - p is at
        # most q. Compare in score space, with the same arithmetic as the
        # calibration scores, so ties at the cutoff are kept.
        score_test <- 1 - x$estimate
        keep <- !is.na(score_test) & score_test <= q
        out <- x[keep, ]
        data.table::setDT(out)
        out <- out[,
            .(pred.set = list(unique(group))),
            by = c("rowid", response_name)
        ]
        # Every test row keeps its place, as in CV+: NA when it cannot be
        # estimated, an empty set when no class qualifies.
        absent <- x[!duplicated(x$rowid) & !x$rowid %in% out$rowid, , drop = FALSE]
        if (nrow(absent) > 0) {
            na_rowid <- unique(x$rowid[is.na(score_test)])
            sets <- lapply(absent$rowid %in% na_rowid, function(is_na) {
                if (is_na) NA_character_ else character(0)
            })
            absent <- data.table::data.table(
                rowid = absent$rowid,
                response = absent[[response_name]],
                pred.set = sets
            )
            data.table::setnames(absent, "response", response_name)
            out <- rbind(out, absent)
        }
        setorder(out, rowid)
        data.table::setDF(out)
        class(out) <- c("predictions", class(out))
        attr(out, "variables_datagrid") <- response_name
        return(out)
    } else {
        # continuous outcome: conformity half-width
        x$pred.low <- x$estimate - d
        x$pred.high <- x$estimate + d
    }
    return(x)
}


# Issue #1803: the finite-sample conformal rank ceiling((n + 1) * conf_level),
# shared by split, full, and quantile conformal. When it exceeds the number of
# reference scores, only an infinite interval has the requested coverage:
# return Inf with a warning. The tolerance stops floating-point error from
# shifting the order statistic (as in CV+).
conformal_rank <- function(n, conf_level, what = "calibration set") {
    k <- ceiling(conf_level * (n + 1) - sqrt(.Machine$double.eps))
    if (k > n) {
        warn_sprintf(
            "The %s has %s observations, which is too small for a %s%% conformal interval: the bounds are infinite. Use a larger %s or a lower confidence level.",
            what,
            n,
            100 * conf_level,
            what
        )
        return(Inf)
    }
    max(k, 1)
}


# Response values on the same scale as the predictions. The formula may
# transform the response (e.g., `log(y) ~ x`); `insight::find_response()`
# returns the bare variable name, so the score would otherwise compare a
# log-scale prediction to a raw outcome.
get_conformal_response <- function(x, model) {
    response_name <- insight::find_response(model)
    response <- x[[response_name]]
    expr <- tryCatch(insight::find_terms(model)[["response"]], error = function(e) NULL)
    if (length(expr) == 1 && !identical(expr, response_name)) {
        lang <- tryCatch(str2lang(expr), error = function(e) NULL)
        if (!is.null(lang) && all(all.vars(lang) %in% colnames(x))) {
            tmp <- tryCatch(eval(lang, as.data.frame(x)), error = function(e) NULL)
            if (is.atomic(tmp) && is.null(dim(tmp)) && length(tmp) == nrow(x)) {
                response <- tmp
            }
        }
    }
    response
}
