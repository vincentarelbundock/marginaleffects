inferences_boot <- function(x, R = 1000, conf_level = 0.95, conf_type = "perc", estimator = NULL, data_train = NULL, mfx = NULL, ...) {
    insight::check_if_installed("boot")

    out <- x
    expected <- estimate_row_keys(x)

    if (!is.null(estimator)) {
        bootfun <- function(data, indices) {
            d <- data[indices, , drop = FALSE]
            boot_mfx <- check_bootstrap_rows(estimator(d), expected)
            return(boot_mfx$estimate)
        }
    } else {
        bootfun <- function(data, indices) {
            d <- data[indices, , drop = FALSE]
            boot_mfx <- refit_resample(x, d)
            boot_mfx <- check_bootstrap_rows(boot_mfx, expected)
            return(boot_mfx$estimate)
        }
    }

    args <- list("data" = data_train, "statistic" = bootfun, R = R)
    args <- c(args, list(...))
    B <- do.call(boot::boot, args)

    # extract from weird boot.ci() list (inspired from `broom::tidy.broom` under MIT)
    ci_list <- suppressWarnings(lapply(
        seq_along(B$t0),
        boot::boot.ci,
        boot.out = B,
        conf = conf_level,
        type = conf_type
    )) # extreme order statistics
    pos <- pmatch(conf_type, names(ci_list[[1]]))
    if (conf_type == "norm") {
        cols <- 2:3
    } else {
        cols <- 4:5
    }
    ci <- lapply(ci_list, function(x) x[[pos]])
    ci <- do.call("rbind", ci)[, cols]

    # add CI to original {marginaleffects} call
    if (is.matrix(ci)) {
        out$conf.low <- ci[, 1]
        out$conf.high <- ci[, 2]
    } else {
        out$conf.low <- ci[1]
        out$conf.high <- ci[2]
    }

    cols <- setdiff(names(out), c("p.value", "std.error", "statistic", "s.value", "df"))
    out <- out[, cols, drop = FALSE]

    mfx@draws <- t(B$t)
    mfx@inferences <- B
    attr(out, "marginaleffects") <- mfx

    return(out)
}


# Issue #1803: a resample (or zero bootstrap weights) can omit every row of a
# factor level. The refitted model then cannot predict the original grid, and
# the generic prediction error blamed a modified data frame. Explain the
# actual cause.
explain_dropped_level <- function(expr) {
    tryCatch(
        expr,
        error = function(e) {
            msg <- conditionMessage(e)
            pattern <- "new level|has new levels|not in the model|contrasts can be applied only to factors with 2 or more levels"
            if (grepl(pattern, msg)) {
                stop_sprintf(
                    "A bootstrap replicate omitted every observation of a factor level, so the refitted model cannot make predictions for that level. This happens with rare levels or small samples. Try a different seed, combine rare levels, or use a stratified resampling scheme (e.g., `strata` with `method = \"rsample\"`). Original error: %s",
                    msg
                )
            }
            stop(e)
        }
    )
}


refit_resample <- function(x, d) {
    explain_dropped_level(refit(x, data = d, vcov = FALSE))
}
