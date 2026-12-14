inferences_fwb <- function(x, R = 1000, conf_level = 0.95, conf_type = "perc", mfx = NULL, ...) {
    insight::check_if_installed("fwb", minimum_version = "0.5.0")

    out <- x
    expected <- estimate_row_keys(x)
    call_mfx <- mfx@call
    call_mfx[["vcov"]] <- FALSE

    # Get modeldata from mfx object, without the hidden row id, which would
    # become a regressor when the model is refit with a `y ~ .` formula
    modeldata <- drop_modeldata_rowid(mfx@modeldata)

    # Ensure parameters are embedded in the call, not just references. The rows
    # `pad()` added for missing factor levels are left out: they are not rows
    # of the model data, `wts` holds no weight for them, and the replayed call
    # pads again.
    newdata_replay <- unpad_newdata(mfx@newdata)
    if (!is.null(mfx@newdata)) {
        call_mfx[["newdata"]] <- newdata_replay
    }
    # `predictions(variables = )` stores `newdata` after expanding it to one
    # copy of each row per value of `variables`. Replaying `variables` would
    # expand it again, so the replay uses the stored rows as they are, and the
    # weights of the expanded rows.
    expanded_grid <- identical(mfx@calling_function, "predictions") &&
        length(mfx@variables) > 0 &&
        inherits(newdata_replay, "data.frame")
    if (expanded_grid) {
        call_mfx[["variables"]] <- NULL
    }
    if (!is.null(mfx@comparison)) {
        call_mfx[["comparison"]] <- mfx@comparison
    }

    # The random weights reweight the averaging over the rows of `newdata`
    # which are rows of the model data: the model data itself, in any order, a
    # subset, or a counterfactual grid. `idx` maps each row of `newdata` to its
    # row in the model data. Otherwise, the model is refit with the random
    # weights, but the averaging over `newdata` is fixed.
    wts_user <- mfx@wts
    if (expanded_grid && !is.null(wts_user) &&
        "marginaleffects_wts_internal" %in% colnames(newdata_replay)) {
        wts_user <- newdata_replay[["marginaleffects_wts_internal"]]
    }
    idx <- NULL
    if (fwb_is_averaged(mfx)) {
        idx <- fwb_row_index(mfx)
        if (is.null(idx)) {
            msg <- "`inferences(method = \"fwb\")`: the rows of `newdata` are not rows of the data used to fit the model. The bootstrap weights are used to refit the model, but not to reweight the averaging over `newdata`, which is treated as fixed. To average over a subset of the model data, use `newdata = subset(...)`. Build counterfactual grids with `datagrid(model = model, ...)` or with a `datagrid()` call in the `newdata` argument."
            warn_once(msg, "marginaleffects_fwb_newdata_fixed")
        }
    }
    # The call may refer to `wts` by name; use the resolved numeric weights.
    if (is.null(idx) && !is.null(wts_user)) {
        call_mfx[["wts"]] <- wts_user
    }

    bootfun <- function(data, w, ...) {
        caller <- parent.frame()
        # The averaging is reweighted by the random weights only: the model
        # weights enter the averaging through `wts`, as in the point estimate.
        w_fwb <- w
        # If model has weights, multiply them by random weights
        if (!is.null(w0 <- stats::weights(mfx@model))) {
            w <- w * w0
        }

        # Update the model's call and evaluate on `modeldata` (the rows the
        # weights correspond to; NA rows already dropped), in the formula
        # environment so function-local data and variables resolve.
        call_mod <- insight::get_call(mfx@model)
        if (subset_already_applied(call_mod, mfx@model, modeldata)) {
            call_mod[["subset"]] <- NULL
        }
        call_mod[["weights"]] <- w
        if ("data" %in% names(call_mod)) {
            call_mod[["data"]] <- data
        }
        env <- tryCatch(environment(stats::formula(mfx@model)), error = function(e) NULL)
        if (is.null(env)) {
            env <- parent.frame()
        }
        boot_mod <- eval(call_mod, envir = env)

        # Update marginaleffects call
        call_mfx[["model"]] <- boot_mod
        call_mfx[["modeldata"]] <- data
        if (!is.null(idx)) {
            w_avg <- w_fwb[idx]
            call_mfx[["wts"]] <- if (is.null(wts_user)) w_avg else w_avg * wts_user
        }
        boot_mfx <- check_bootstrap_rows(eval(call_mfx, envir = caller), expected)
        return(boot_mfx$estimate)
    }

    args <- list("data" = modeldata, "statistic" = bootfun, R = R)
    args <- c(args, list(...))

    # fwb default verbose is TRUE
    if (!"verbose" %in% names(args)) {
        args[["verbose"]] <- FALSE
    }

    if (
        isTRUE(getOption("marginaleffects_parallel_inferences", default = FALSE)) &&
            !"cl" %in% names(args)
    ) {
        args[["cl"]] <- "future"
    }

    B <- do.call(fwb::fwb, args)

    # Issue #1803: test against the user's null (e.g., `hypothesis = 20` or a
    # ratio null of 1), not fwb's default of 0.
    hypothesis_null <- mfx@hypothesis_null
    if (!isTRUE(checkmate::check_number(hypothesis_null, finite = TRUE))) {
        hypothesis_null <- 0
    }
    hypothesis_direction <- mfx@hypothesis_direction %||% "="

    # Extract SEs and CIs
    fwb_summary <- tidy(summary(
        B,
        conf = conf_level,
        ci.type = conf_type,
        p.value = TRUE,
        null = hypothesis_null
    ))

    out$std.error <- fwb_summary$std.error
    out$conf.low <- fwb_summary$conf.low
    out$conf.high <- fwb_summary$conf.high

    drop <- "df"

    if ("p.value" %in% names(fwb_summary)) {
        p <- fwb_summary$p.value
        # fwb p-values invert two-sided intervals. A one-sided p-value is only
        # available from the Wald statistic; otherwise report NA for those rows.
        direction <- rep_len(hypothesis_direction, length(p))
        one_sided <- direction != "="
        if (any(one_sided)) {
            if ("statistic" %in% names(fwb_summary)) {
                p[one_sided] <- p_value_direction(fwb_summary$statistic, direction)[one_sided]
            } else {
                p[one_sided] <- NA_real_
            }
        }
        out$p.value <- p
        out$s.value <- -log2(p)
    } else {
        drop <- c(drop, "s.value", "p.value")
    }

    if ("statistic" %in% names(fwb_summary)) {
        out$statistic <- fwb_summary$statistic
    } else {
        drop <- c(drop, "statistic")
    }

    # after adding the test columns, so they are kept when `x` had none
    out <- out[, setdiff(names(out), drop), drop = FALSE]

    mfx@draws <- t(B$t)
    mfx@inferences <- B
    attr(out, "marginaleffects") <- mfx

    return(out)
}


# Weights only matter when unit-level estimates are averaged.
fwb_is_averaged <- function(mfx) {
    if (!inherits(mfx@newdata, "data.frame") || nrow(mfx@newdata) == 0) {
        return(FALSE)
    }
    comparison <- mfx@comparison
    !isFALSE(mfx@by) ||
        is.function(comparison) ||
        (is.character(comparison) && any(grepl("avg", comparison)))
}


# Map each row of `newdata` to its row in the model data, or return NULL when
# some rows of `newdata` are not rows of the model data. A counterfactual grid
# overwrites the grid variables, and `predictions(variables = )` the focal
# variables, in copies of each row. The rows `pad()` added are left out, as in
# the call `inferences_fwb()` replays.
fwb_row_index <- function(mfx) {
    focal <- if (identical(mfx@calling_function, "predictions")) names(mfx@variables)
    modeldata_row_index(
        unpad_newdata(mfx@newdata),
        mfx@modeldata,
        overwritten = c(mfx@variable_names_datagrid, focal),
        model = mfx@model)
}
