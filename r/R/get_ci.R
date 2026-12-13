posterior_draws_center <- function(draws, FUN_CENTER = stats::median) {
    use_collapse <- requireNamespace("collapse", quietly = TRUE)

    if (use_collapse && (identical(FUN_CENTER, stats::median) || identical(FUN_CENTER, "median"))) {
        out <- collapse::dapply(
            draws,
            MARGIN = 1,
            FUN = collapse::fmedian,
            na.rm = FALSE
        )
    } else if (use_collapse && (identical(FUN_CENTER, base::mean) || identical(FUN_CENTER, "mean"))) {
        out <- collapse::dapply(
            draws,
            MARGIN = 1,
            FUN = collapse::fmean,
            na.rm = FALSE
        )
    } else {
        out <- apply(draws, 1, FUN_CENTER)
    }

    as.vector(out)
}


get_ci <- function(x, mfx) {
    get_ci_internal(
        x = x,
        conf_level = mfx@conf_level,
        df = mfx@df,
        draws = mfx@draws,
        hypothesis_null = mfx@hypothesis_null,
        hypothesis_direction = mfx@hypothesis_direction,
        model = mfx@model
    )
}

get_ci_internal <- function(
    x,
    conf_level,
    df,
    draws,
    hypothesis_null,
    hypothesis_direction,
    model) {
    checkmate::assert_number(hypothesis_null)

    if (!is.null(draws)) {
        out <- get_ci_draws(
            x,
            conf_level = conf_level,
            draws = draws,
            model = model
        )
        return(out)
    }

    required <- c("estimate", "std.error")
    if (!inherits(x, "data.frame") || !all(required %in% colnames(x))) {
        return(x)
    }

    normal <- FALSE
    if (!"df" %in% colnames(x)) {
        if (identical(df, Inf)) {
            normal <- TRUE
        } else if (length(df) %in% c(1, nrow(x))) {
            x[["df"]] <- df
            normal <- FALSE
        } else if (length(df) < nrow(x) && "rowid" %in% colnames(x)) {
            rowids <- unique(x$rowid)
            if (length(rowids) == length(df)) {
                rowids <- data.table(rowid = rowids, df = df)
                x <- merge_original_data(
                    x,
                    rowids,
                    payload = "df",
                    unit_level_only = FALSE
                )
            } else {
                stop_sprintf("The degrees of freedom argument was ignored.")
            }
        } else {
            stop(
                "Please report this error with a fully reproducible example at: https://github.com/vincentarelbundock/marginaleffects"
            )
        }
    }

    p_overwrite <- !"p.value" %in% colnames(x) || hypothesis_null != 0 || any(hypothesis_direction != "=")
    z_overwrite <- !"statistic" %in% colnames(x) || hypothesis_null != 0 || p_overwrite
    ci_overwrite <- !"conf.low" %in% colnames(x) && "std.error" %in% colnames(x)

    if (z_overwrite) {
        cdf <- function(k, df = x[["df"]]) {
            if (normal) {
                stats::pnorm(k)
            } else {
                stats::pt(k, df = df)
            }
        }
        x[["statistic"]] <- (x[["estimate"]] - hypothesis_null) / x[["std.error"]]

        # Handle vectorized hypothesis_direction
        if (length(hypothesis_direction) == 1) {
            # Single direction: apply to all rows
            if (hypothesis_direction == "=") {
                x[["p.value"]] <- 2 * cdf(-abs(x$statistic))
            } else if (hypothesis_direction == "<=") {
                x[["p.value"]] <- cdf(-x$statistic)
            } else if (hypothesis_direction == ">=") {
                x[["p.value"]] <- cdf(x$statistic)
            }
        } else {
            # Multiple directions: apply row-wise
            if (length(hypothesis_direction) != nrow(x)) {
                stop_sprintf("Length of hypothesis_direction (%s) must equal number of rows (%s)",
                           length(hypothesis_direction), nrow(x))
            }
            x[["p.value"]] <- numeric(nrow(x))
            idx <- hypothesis_direction == "="
            if (any(idx)) {
                x[["p.value"]][idx] <- 2 * cdf(-abs(x$statistic[idx]), df = x[["df"]][idx])
            }
            idx <- hypothesis_direction == "<="
            if (any(idx)) {
                x[["p.value"]][idx] <- cdf(-x$statistic[idx], df = x[["df"]][idx])
            }
            idx <- hypothesis_direction == ">="
            if (any(idx)) {
                x[["p.value"]][idx] <- cdf(x$statistic[idx], df = x[["df"]][idx])
            }
        }
    }

    if (ci_overwrite) {
        alpha <- 1 - conf_level
        if (normal) {
            critical <- abs(stats::qnorm(alpha / 2))
        } else {
            critical <- abs(stats::qt(alpha / 2, df = x[["df"]]))
        }
        x[["conf.low"]] <- x[["estimate"]] - critical * x[["std.error"]]
        x[["conf.high"]] <- x[["estimate"]] + critical * x[["std.error"]]
    }

    if ("p.value" %in% colnames(x)) {
        x$s.value <- -log2(x$p.value)
    }

    x
}


get_ci_draws <- function(x, conf_level, draws, model = NULL) {
    checkmate::check_number(conf_level, lower = 1e-10, upper = 1 - 1e-10)
    critical <- (1 - conf_level) / 2

    # faster known case
    if (inherits(model, "inferences_simulation")) {
        insight::check_if_installed("collapse", minimum_version = "1.9.0")
        CIs <- collapse::dapply(
            draws,
            MARGIN = 1,
            FUN = collapse::fquantile,
            probs = c(critical, 1 - critical)
        )
        x$std.error <- collapse::dapply(draws, MARGIN = 1, FUN = collapse::fsd)
        x$conf.low <- CIs[, 1]
        x$conf.high <- CIs[, 2]
        return(x)
    } else if (
        identical(
            "eti",
            getOption("marginaleffects_posterior_interval", default = "eti")
        ) &&
            identical(
                "median",
                getOption("marginaleffects_posterior_center", default = "median")
            )
    ) {
        insight::check_if_installed("collapse", minimum_version = "1.9.0")
        # Issue #1017
        if (nrow(draws) > 0) {
            CIs <- collapse::dapply(
                draws,
                MARGIN = 1,
                FUN = collapse::fquantile,
                probs = c(critical, 0.5, 1 - critical)
            )
            x$estimate <- CIs[, 2]
            x$conf.low <- CIs[, 1]
            x$conf.high <- CIs[, 3]
        }
        return(x)
    }

    # faster known case
    if (
        identical(
            "eti",
            getOption("marginaleffects_posterior_interval", default = "eti")
        ) &&
            identical(
                "mean",
                getOption("marginaleffects_posterior_center", default = "median")
            )
    ) {
        insight::check_if_installed("collapse", minimum_version = "1.9.0")
        Bs <- collapse::dapply(draws, MARGIN = 1, FUN = collapse::fmean)
        CIs <- collapse::dapply(
            draws,
            MARGIN = 1,
            FUN = collapse::fquantile,
            probs = c(critical, 1 - critical)
        )
        x$estimate <- Bs
        x$conf.low <- CIs[, 1]
        x$conf.high <- CIs[, 2]
        return(x)
    }

    # option name change
    FUN_INTERVAL <- getOption("marginaleffects_posterior_interval")
    if (is.null(FUN_INTERVAL)) {
        FUN_INTERVAL <- getOption(
            "marginaleffects_credible_interval",
            default = "eti"
        )
    }
    checkmate::assert_choice(FUN_INTERVAL, choices = c("eti", "hdi"))
    if (FUN_INTERVAL == "hdi") {
        FUN_INTERVAL <- get_hdi
    } else {
        FUN_INTERVAL <- get_eti
    }

    FUN_CENTER <- getOption(
        "marginaleffects_posterior_center",
        default = stats::median
    )

    checkmate::assert(
        checkmate::check_choice(FUN_CENTER, choices = c("mean", "median")),
        checkmate::check_function(FUN_CENTER)
    )

    if (identical(FUN_CENTER, "mean")) {
        FUN_CENTER <- mean
    } else if (identical(FUN_CENTER, "median")) {
        FUN_CENTER <- stats::median
    }

    # necessary for `hypothesis_apply()` when attributes are added by collapse::BY or collapse::dapply
    colnames(draws) <- row.names(draws) <- NULL

    CIs <- t(apply(draws, 1, FUN_INTERVAL, credMass = conf_level))
    Bs <- apply(draws, 1, FUN_CENTER)
    # comparison returns a single value
    if (nrow(x) < nrow(CIs)) {
        # Deduplicate the interval and the center jointly: deduplicating them
        # separately can drop different rows whenever two distinct estimands
        # coincide in one summary but not the other, silently misaligning
        # centers with intervals. If the joint deduplication does not land
        # exactly on the number of estimates, alignment is unknowable.
        keep <- !duplicated(cbind(Bs, CIs))
        CIs <- CIs[keep, , drop = FALSE]
        Bs <- Bs[keep]
        if (nrow(CIs) != nrow(x)) {
            stop_sprintf(
                "Internal error: cannot align posterior draw summaries (%s unique rows) with the %s estimates.",
                nrow(CIs),
                nrow(x)
            )
        }
    }
    x[["estimate"]] <- Bs
    x[["conf.low"]] <- CIs[, "lower"]
    x[["conf.high"]] <- CIs[, "upper"]

    return(x)
}


get_eti <- function(object, credMass = 0.95, ...) {
    checkmate::assert_numeric(object)
    checkmate::assert_number(credMass)
    checkmate::assert_true(credMass > 0)
    checkmate::assert_true(credMass < 1)
    critical <- (1 - credMass) / 2
    out <- stats::quantile(object, probs = c(critical, 1 - critical))
    out <- stats::setNames(out, c("lower", "upper"))
    return(out)
}


# this is only used for tests to match emmeans. we use ETI as default for bayesian models.
get_hdi <- function(object, credMass = 0.95, ...) {
    result <- c(NA_real_, NA_real_)
    if (is.numeric(object)) {
        attributes(object) <- NULL
        x <- sort.int(object, method = "quick") # removes NA/NaN, but not Inf
        n <- length(x)
        if (n > 0) {
            # Issue #1803: candidate windows span floor(n * credMass) + 1 sorted
            # draws, counting both endpoints. This is HDInterval's convention;
            # coda::HPDinterval() (used by emmeans, which the tests match)
            # agrees when n * credMass is an integer. The shortest window with
            # at least credMass of the draws would use ceiling(n * credMass)
            # draws, which differs by one draw when n * credMass is an integer.
            # exclude <- ceiling(n * (1 - credMass)) # Not always the same as...
            exclude <- n - floor(n * credMass) # Number of values to exclude
            low.poss <- x[1:exclude] # Possible lower limits...
            upp.poss <- x[(n - exclude + 1):n] # ... and corresponding upper limits
            best <- which.min(upp.poss - low.poss) # Combination giving the narrowest interval
            if (length(best)) {
                result <- c(low.poss[best], upp.poss[best])
            } else {
                tmp <- range(x)
                if (length(tmp) == 2) {
                    result <- tmp
                }
            }
        }
    }
    names(result) <- c("lower", "upper")
    return(result)
}
