equivalence <- function(x, equivalence = NULL, df = Inf, draws = NULL, ...) {
    if (is.null(equivalence)) {
        return(x)
    }

    # Issue #1803: validate before branching, so the Bayesian ROPE does not
    # silently accept reversed or scalar bounds.
    checkmate::assert_numeric(equivalence, min.len = 1, max.len = 2, any.missing = FALSE)
    if (length(equivalence) == 2 && equivalence[1] > equivalence[2]) {
        stop_sprintf(
            "The `equivalence` argument must be a vector `c(lower, upper)` with `lower <= upper`."
        )
    }

    if (!is.null(draws)) {
        # `draws` is an Parameters x Draws matrix.
        if (length(equivalence) != 2) {
            stop_sprintf(
                "With posterior draws, the `equivalence` argument must be a vector `c(lower, upper)` defining the region of practical equivalence."
            )
        }

        # Pr(Equivalence)
        idx_equiv <- draws > equivalence[1] & draws < equivalence[2]
        x$p.rope.unconditional <- rowMeans(idx_equiv)

        # Pr(Equivalence|CI)
        rope <- draws
        rope[rope < x$conf.low | rope > x$conf.high] <- NA
        rope <- rope > equivalence[1] & rope < equivalence[2]
        x$p.rope.conditional <- rowMeans(rope, na.rm = TRUE)

        return(x)
    }

    if (!all(c("estimate", "std.error") %in% colnames(x))) {
        msg <- "The `equivalence` argument is not supported with models for which `marginaleffects` does not estimate a standard error."
        stop_sprintf(msg)
    }

    if (length(equivalence) == 1) {
        equivalence <- c(equivalence, equivalence)
    }

    # definitions from `emmeans`, with a different user interface based on symmetric "equivalence"
    x$statistic.noninf <- (x$estimate - equivalence[1]) / x$std.error
    x$statistic.nonsup <- (x$estimate - equivalence[2]) / x$std.error

    ## keep this in case we return to the emmeans-style user interface
    # x$statistic.inf <- (x$estimate - null + delta) / x$std.error
    # x$statistic.sup <- (x$estimate - null - delta) / x$std.error

    if (all(is.infinite(df))) {
        x$p.value.noninf <- stats::pnorm(x$statistic.noninf, lower.tail = FALSE)
        x$p.value.nonsup <- stats::pnorm(x$statistic.nonsup, lower.tail = TRUE)
    } else {
        x$p.value.noninf <- stats::pt(
            x$statistic.noninf,
            lower.tail = FALSE,
            df = x[["df"]]
        )
        x$p.value.nonsup <- stats::pt(
            x$statistic.nonsup,
            lower.tail = TRUE,
            df = x[["df"]]
        )
    }
    x$p.value.equiv <- pmax(x$p.value.nonsup, x$p.value.noninf)

    return(x)
}
