#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.multinom <- function(model, coefs, ...) {
    # `model$wts` interleaves the estimated coefficients with structural zeros,
    # and `coef.multinom()` -- which `get_coef.multinom()` relies on -- is a
    # pure reshape of that vector. Matching coefficient *values* against `wts`
    # silently misfires whenever a coefficient is exactly zero (it hits a
    # structural zero instead) or two coefficients tie (one slot is written
    # twice, the other never). Probe the layout with a copy whose weights are
    # their own indices, so the mapping is positional rather than value-based.
    # NOTE: must use `newdata` in predict otherwise returns stored object.
    probe <- model
    probe[["wts"]] <- seq_along(model[["wts"]])
    pos <- tryCatch(get_coef.multinom(probe), error = function(e) NULL)
    idx <- if (is.null(pos)) {
        NA_integer_
    } else if (is.null(names(coefs))) {
        # unnamed input: `get_coef()` and the probe share an order
        seq_along(pos)
    } else {
        match(names(coefs), names(pos))
    }
    if (length(idx) != length(coefs) || anyNA(idx) || anyDuplicated(pos[idx]) > 0L) {
        b_original <- get_coef(model)
        model$wts[match(b_original, model$wts)] <- coefs
        return(model)
    }
    model[["wts"]][pos[idx]] <- coefs
    return(model)
}


#' @include get_vcov.R
#' @rdname get_vcov
#' @export
get_vcov.multinom <- function(model, vcov = NULL, ...) {
    out <- get_vcov.default(model, vcov = vcov, ...)
    # `vcov.multinom()` inverts the Hessian with `MASS::ginv()`, whose relative
    # tolerance drops directions when predictors are on very different scales
    # (e.g., income in dollars). The matrix is then singular, and the standard
    # errors are too small. `sandwich` estimators share the bread. A matrix
    # supplied by the user is left alone.
    if (!isTRUE(checkmate::check_matrix(vcov)) && multinom_vcov_is_singular(out)) {
        warn_sprintf(paste(
            "The variance-covariance matrix of this `nnet::multinom()` model is singular,",
            "which usually means that predictors are on very different scales (e.g., income",
            "in dollars): `vcov.multinom()` then drops some directions, and the standard",
            "errors are too small. Rescale the predictors (e.g., income in thousands) and refit."
        ))
    }
    out
}


# TRUE when `V`, rescaled to a unit diagonal, does not have full rank.
multinom_vcov_is_singular <- function(V) {
    if (!isTRUE(checkmate::check_matrix(V, min.rows = 1)) || nrow(V) != ncol(V)) {
        return(FALSE)
    }
    d <- sqrt(abs(diag(V)))
    if (!all(is.finite(d))) {
        return(FALSE)
    }
    if (any(d <= 0)) {
        return(TRUE)
    }
    qr(V / tcrossprod(d), tol = 1e-8)$rank < ncol(V)
}


#' @include get_coef.R
#' @rdname get_coef
#' @export
get_coef.multinom <- function(model, ...) {
    # With two outcome levels, `coef()` is a named vector, as for a logit.
    cf <- stats::coef(model)
    if (!is.matrix(cf)) {
        return(cf)
    }
    get_coef.mlm(model, ...)
}


#' @include get_group_names.R
#' @rdname get_group_names
#' @export
get_group_names.multinom <- function(model, ...) {
    out <- get_group_names.polr(model)
    return(out[2:length(out)])
}


#' @include get_predict.R
#' @rdname get_predict
#' @export
get_predict.multinom <- function(
    model,
    newdata = get_modeldata(model),
    type = "probs",
    mfx = NULL,
    ...) {
    calling_function <- if (!is.null(mfx)) mfx@calling_function else "predictions"
    type <- sanitize_type(model, type, calling_function = calling_function)

    is_latent <- is_mclogit <- is_nnet <- FALSE
    if (isTRUE(type == "latent") && inherits(model, c("mblogit", "mclogit"))) {
        is_latent <- TRUE
        is_mclogit <- TRUE
        type <- "link"
    } else if (isTRUE(type == "latent") && inherits(model, "multinom")) {
        is_latent <- TRUE
        is_nnet <- TRUE
        type <- "probs"
    }

    # needed because `predict.multinom` uses `data` rather than `newdata`
    pred <- stats::predict(model, newdata = newdata, type = type, ...)

    # atomic vector means there is only one row in `newdata`
    # two levels DV returns a vector
    if (isTRUE(checkmate::check_atomic_vector(pred))) {
        # `lev` holds the outcome levels. `insight::get_response()` returns
        # the untransformed variable for a response such as `factor(y > 0)`.
        y_original <- if (inherits(model, "multinom")) model[["lev"]]
        if (is.null(y_original)) {
            y_original <- sort(unique(insight::get_response(model)))
        }
        two_levels <- length(y_original) == 2
        if (isTRUE(two_levels)) {
            pred <- matrix(pred)
            colnames(pred) <- as.character(y_original[2])
        } else {
            pred <- matrix(pred, nrow = 1, dimnames = list(NULL, names(pred)))
        }
    }

    if (is_latent && is_mclogit) {
        missing_level <- as.character(unique(insight::get_response(model)))
        missing_level <- setdiff(missing_level, colnames(pred))
        if (length(missing_level) == 1) {
            pred <- cbind(0, pred)
            colnames(pred)[1] <- missing_level
            pred <- pred - rowMeans(pred)
        } else {
            stop_sprintf(
                "Unable to compute predictions on the latent scale."
            )
        }
    } else if (is_latent && is_nnet) {
        inverse_softMax <- function(mu) {
            log_mu <- log(mu)
            return(sweep(log_mu, 1, STATS = rowMeans(log_mu), FUN = "-"))
        }
        # Issue #1803: with two levels, predict() returns only P(level 2), and
        # centering a single log probability gives 0. Rebuild both levels:
        # log(p_k) - mean(log(1 - p), log(p)) = -/+ qlogis(p) / 2. nnet
        # saturates probabilities at 0 or 1 for linear predictors beyond about
        # +/-30, where this returns +/-Inf.
        if (ncol(pred) == 1L && length(model$lev) == 2L) {
            eta <- stats::qlogis(pred[, 1L]) / 2
            pred <- cbind(-eta, eta)
            colnames(pred) <- model$lev
        } else {
            pred <- inverse_softMax(pred)
        }
    }

    # matrix with outcome levels as columns
    out <- data.table(
        group = rep(colnames(pred), each = nrow(pred)),
        estimate = c(pred)
    )
    out$group <- group_to_factor(out$group, model)
    # keep nnet's fitted class order, which drops unused levels
    if (is_nnet && length(model$lev) > 0 && all(unique(as.character(out$group)) %in% model$lev)) {
        out$group <- factor(as.character(out$group), levels = model$lev)
    }
    out <- add_rowid(out, newdata)

    return(out)
}
