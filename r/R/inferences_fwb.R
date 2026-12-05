inferences_fwb <- function(x, R = 1000, conf_level = 0.95, conf_type = "perc", mfx = NULL, ...) {
    insight::check_if_installed("fwb", minimum_version = "0.5.0")

    out <- x
    call_mfx <- mfx@call
    call_mfx[["vcov"]] <- FALSE

    # Get modeldata from mfx object
    modeldata <- mfx@modeldata

    # Ensure parameters are embedded in the call, not just references. The rows
    # `pad()` added for missing factor levels are left out: they are not rows
    # of the model data, `wts` holds no weight for them, and the replayed call
    # pads again.
    if (!is.null(mfx@newdata)) {
        call_mfx[["newdata"]] <- unpad_newdata(mfx@newdata)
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
    idx <- NULL
    if (fwb_is_averaged(mfx)) {
        idx <- fwb_row_index(mfx)
        if (is.null(idx)) {
            msg <- "`inferences(method = \"fwb\")`: the rows of `newdata` are not rows of the data used to fit the model. The bootstrap weights are used to refit the model, but not to reweight the averaging over `newdata`, which is treated as fixed. To average over a subset of the model data, use `newdata = subset(...)`."
            warn_once(msg, "marginaleffects_fwb_newdata_fixed")
        }
    }
    # The call may refer to `wts` by name; use the resolved numeric weights.
    if (is.null(idx) && !is.null(wts_user)) {
        call_mfx[["wts"]] <- wts_user
    }

    bootfun <- function(data, w, ...) {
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
        boot_mfx <- eval.parent(call_mfx)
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

    # Extract SEs and CIs
    fwb_summary <- tidy(summary(B, conf = conf_level, ci.type = conf_type, p.value = TRUE))

    out$std.error <- fwb_summary$std.error
    out$conf.low <- fwb_summary$conf.low
    out$conf.high <- fwb_summary$conf.high

    cols <- setdiff(names(out), "df")

    if ("p.value" %in% names(fwb_summary)) {
        out$p.value <- fwb_summary$p.value
        out$s.value <- -log2(out$p.value)
    } else {
        cols <- setdiff(cols, c("s.value", "p.value"))
    }

    if ("statistic" %in% names(fwb_summary)) {
        out$statistic <- fwb_summary$statistic
    } else {
        cols <- setdiff(cols, "statistic")
    }

    out <- out[, cols, drop = FALSE]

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
# some rows of `newdata` are not rows of the model data. The rows `pad()`
# added are left out, as in the call `inferences_fwb()` replays. See
# `match_modelrows()`. Candidates: the map recorded for a `subset()` or
# `filter()` call, `rowidcf` in a counterfactual grid, and `rowid` when
# `newdata` is the model data. Identical rows of the model data are paired one
# to one: each keeps its own bootstrap weight.
fwb_row_index <- function(mfx) {
    newdata <- unpad_newdata(mfx@newdata)
    modeldata <- mfx@modeldata
    if (!inherits(newdata, "data.frame") || !inherits(modeldata, "data.frame")) {
        return(NULL)
    }
    ignored <- c("rowid", "rowidcf", "rowid_dedup", "marginaleffects_wts_internal")
    common <- setdiff(intersect(colnames(newdata), colnames(modeldata)), ignored)
    # A counterfactual grid overwrites these variables in copies of each row,
    # so the rows it points to differ in them by construction.
    overwritten <- c(mfx@variable_names_datagrid, names(mfx@variables))
    is_grid <- "rowidcf" %in% colnames(newdata)
    unchanged <- if (is_grid) setdiff(common, overwritten) else common

    candidates <- list(
        list(rows = modelrows_from_map(get_newdata_modelrow(mfx), newdata), cols = unchanged))
    if (is_grid) {
        candidates[[length(candidates) + 1]] <- list(rows = newdata[["rowidcf"]], cols = unchanged)
    }
    if ("rowid" %in% colnames(newdata)) {
        candidates[[length(candidates) + 1]] <- list(rows = newdata[["rowid"]], cols = common)
    }
    match_modelrows(newdata, modeldata, candidates, cols = common, duplicates = "pair")
}
