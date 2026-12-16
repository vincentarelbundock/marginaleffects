backtransform <- function(x, transform, draws = NULL) {
    if (is.null(transform)) return(x)
    checkmate::assert_data_frame(x)
    checkmate::assert_function(transform)
    cols <- intersect(colnames(x), c("estimate", "conf.low", "conf.high"))

    if (!is.null(draws)) {
        dim_pre <- dim(draws)
        draws <- transform(draws)
        dim_post <- dim(draws)
        if (!identical(dim_pre, dim_post)) {
            stop_sprintf(
                "The `transform` function must return an object of the same class as its input: a matrix input must return a matrix of the same size, and a vector input must return a vector of the same length."
            )
        }
    }

    for (col in cols) {
        out <- transform(x[[col]])
        if (!is.numeric(out) || length(out) != length(x[[col]])) {
            stop_sprintf(
                "The `transform` function must return a numeric vector of the same length as its input (received %s of length %s for a `%s` column of length %s).",
                class(out)[1],
                length(out),
                col,
                length(x[[col]])
            )
        }
        x[[col]] <- out
    }

    # Issue #1204: Some inverse link functions swap the order of low and high.
    # `which()` skips NaN bounds (e.g. `log` of a negative bound) instead of
    # crashing on an `NA` inside `if()`.
    if (all(c("conf.low", "conf.high") %in% colnames(x))) {
        idx <- which(x$conf.high < x$conf.low)
        if (length(idx) > 0) {
            lo <- x[["conf.low"]][idx]
            x[["conf.low"]][idx] <- x[["conf.high"]][idx]
            x[["conf.high"]][idx] <- lo
        }
    }

    for (col in c("std.error", "statistic")) {
        x[[col]] <- NULL
    }

    attr(x, "posterior_draws") <- draws

    return(x)
}


transform_function <- function(transform) {
    if (is.function(transform)) transform else transform[[1L]]
}


# Validate saved transformations even if their covariance was computed
# eagerly. A function can capture variables whose values have since changed.
resolve_jacobian_transform <- function(mfx) {
    if (!methods::.hasSlot(mfx, "jacobian_transform") || is.null(mfx@jacobian_transform)) {
        return(mfx)
    }
    steps <- mfx@jacobian_transform
    mfx@jacobian_transform <- NULL
    # e.g., estimates pooled across imputations
    if (!is.null(mfx@inference_unavailable)) {
        return(mfx)
    }
    for (step in steps) {
        # the function may use a variable which was modified since the call
        value <- tryCatch(suppressWarnings(as.numeric(step$transform(step$estimate))), error = function(e) NULL)
        if (!isTRUE(all.equal(value, as.numeric(step$value)))) {
            mfx@jacobian <- NULL
            mfx@inference_unavailable <- paste(
                "Covariance-based inference is unavailable because the `transform`",
                "function no longer returns the same values as in the original call.",
                "It may use a variable which was modified since. Please call the",
                "function again."
            )
            return(mfx)
        }
        # Older saved results recorded only the printed covariance label.
        if (!(step$applied %||% is_unconditional_result(mfx))) {
            mfx <- update_jacobian_transform(mfx, step$estimate, step$transform, elementwise = step$elementwise)
        }
    }
    mfx
}


# Derivative of an elementwise `g`, and the step used at each estimate.
#
# The default step has an absolute floor, so with tiny estimates it can leave
# the domain of a logarithm or cross the pole of a reciprocal. As in
# stage_jacobian_dense(), a derivative is accepted once it agrees with the one
# from a step ten times smaller, up to roundoff. One-sided differences apply
# only where no central difference does, at the edge of a domain.
differentiate_elementwise <- function(g, estimate) {
    eps <- .Machine$double.eps
    base <- g(estimate)
    start <- eps^(1 / 3) * pmax(abs(estimate), 1)
    derivative <- rep(NA_real_, length(estimate))
    steps <- start
    pending <- is.finite(estimate)

    difference <- function(h, up, down) {
        hi <- if (up) estimate + h else estimate
        lo <- if (down) estimate - h else estimate
        g_hi <- if (up) g(hi) else base
        g_lo <- if (down) g(lo) else base
        list(
            d = (g_hi - g_lo) / (hi - lo),
            round = 20 * eps * pmax(abs(g_hi), abs(g_lo)) / (hi - lo)
        )
    }

    for (side in list(c(TRUE, TRUE), c(TRUE, FALSE), c(FALSE, TRUE))) {
        h <- start
        current <- difference(h, side[1], side[2])
        for (k in seq_len(16L)) {
            if (!any(pending)) break
            smaller <- difference(h / 10, side[1], side[2])
            gap <- 1e-6 * pmax(abs(current$d), abs(smaller$d)) + smaller$round
            ok <- which(pending & abs(current$d - smaller$d) <= gap)
            derivative[ok] <- current$d[ok]
            steps[ok] <- h[ok]
            pending[ok] <- FALSE
            h <- h / 10
            current <- smaller
        }
    }
    list(derivative = derivative, step = steps)
}


# Issue #1803: backtransform() moves estimates to the transformed scale, so the
# stored jacobian must follow, or vcov() and hypotheses() pair transformed
# estimates with an untransformed covariance. With elementwise transforms,
# which endpoint-transformed confidence intervals already assume, the
# transform's jacobian is diagonal: scale each row of J by g'(estimate).
# When the derivative is not finite, block covariance-based inference rather
# than return wrong or NaN standard errors.
#
# `elementwise = TRUE` skips the check that the transform is elementwise. It
# is for the model's own inverse link (predictions() on the link scale), which
# is elementwise by construction: the check calls the transform about
# 4 * log2(n) times on all n estimates.
update_jacobian_transform <- function(mfx, estimate, transform, elementwise = FALSE) {
    J <- mfx@jacobian
    estimate <- as.numeric(estimate)
    if (!isTRUE(nrow(J) == length(estimate))) {
        return(mfx)
    }

    g <- function(x) {
        out <- tryCatch(suppressWarnings(as.numeric(transform(x))), error = function(e) NULL)
        if (length(out) != length(x)) rep(NA_real_, length(x)) else out
    }
    found <- differentiate_elementwise(g, estimate)
    d <- found$derivative
    h <- found$step

    # A transform which is not elementwise (e.g., centering) has no diagonal
    # jacobian: shifting some estimates must leave the others unchanged.
    # Splitting the positions on each binary digit, both ways, shifts every
    # estimate at least once without each of the others. The shifts differ in
    # size, so that those of a contrast (e.g., `x[1] - x[2]`) do not cancel,
    # and go both ways: the minimum of tied estimates moves only downward.
    g0 <- g(estimate)
    n <- length(estimate)
    shift <- h * (1 + abs(sin(seq_len(n))))
    splits <- if (isTRUE(elementwise)) {
        list()
    } else {
        lapply(seq_len(ceiling(log2(max(n, 1)))), function(digit) {
            bitwAnd(seq_len(n) - 1L, bitwShiftL(1L, digit - 1L)) > 0L
        })
    }
    splits <- c(splits, lapply(splits, `!`))
    # Tied estimates can hide a dependence on the median when only probing
    # unchanged outputs. Each shifted output must also agree with a joint shift.
    if (length(splits)) {
        all_up <- g(estimate + shift)
        all_down <- g(estimate - shift)
    }
    for (moved in splits) {
        up <- down <- estimate
        up[moved] <- up[moved] + shift[moved]
        down[moved] <- down[moved] - shift[moved]
        expected_up <- expected_down <- g0
        expected_up[moved] <- all_up[moved]
        expected_down[moved] <- all_down[moved]
        if (!identical(g(up), expected_up) || !identical(g(down), expected_down)) {
            mfx@jacobian <- NULL
            mfx@inference_unavailable <- paste(
                "Covariance-based inference is unavailable because the `transform`",
                "function is not elementwise: each transformed estimate must depend",
                "on its own estimate only. Specify `hypothesis` in the original call",
                "instead of transforming the estimates."
            )
            return(mfx)
        }
    }

    # rows without an estimate (e.g., a missing prediction) stay missing
    missing <- is.na(estimate)
    if (all(is.finite(d[!missing]))) {
        d[missing] <- NA_real_
        mfx@jacobian <- J * d
    } else {
        mfx@jacobian <- NULL
        mfx@inference_unavailable <- paste(
            "Covariance-based inference is unavailable because the `transform`",
            "function could not be differentiated at every estimate. Specify",
            "`hypothesis` in the original call, or use `type = \"response\"`",
            "instead of transforming the estimates."
        )
    }
    mfx
}
