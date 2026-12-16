sanitize_newdata_call <- function(scall, newdata = NULL, mfx = NULL, by = NULL) {
    # For mice objects, defer newdata processing to process_imputation()
    if (!is.null(mfx) && inherits(mfx@model, c("mira", "amest"))) {
        # Return the call as-is, will be processed later with actual model data
        return(scall)
    }

    if (rlang::quo_is_call(scall)) {
        df <- FALSE
        # name of the data argument, when the call is evaluated on the model data
        data_arg <- NULL
        if (grepl("^datagrid", rlang::call_name(scall))) {
            if (!"model" %in% rlang::call_args_names(scall)) {
                scall <- rlang::call_modify(scall, model = mfx@model)
            }
        } else if (isTRUE(rlang::call_name(scall) == "data.frame")) {
            df <- TRUE
        } else if (isTRUE(rlang::call_name(scall) == "subset")) {
            argnames <- rlang::call_args_names(scall)
            if (!"x" %in% argnames && length(argnames) == 1) {
                data_arg <- "x"
            }
        } else if (isTRUE(rlang::call_name(scall) == "filter")) {
            argnames <- rlang::call_args_names(scall)
            if (!".data" %in% argnames && length(argnames) == 1) {
                data_arg <- ".data"
            }
        } else if (rlang::call_name(scall) %in% "visualisation_matrix") {
            if (!"x" %in% rlang::call_args_names(scall)) {
                scall <- rlang::call_modify(scall, x = mfx@modeldata)
            }
        }
        if (is.null(data_arg)) {
            out <- rlang::eval_tidy(scall)
        } else {
            out <- eval_on_modeldata(scall, data_arg, mfx@modeldata)
        }
        # newdata=data.frame() all columns must be printed as explicit in print.R
        if (isTRUE(df)) {
            attr(out, "implicit") <- unique(c(attr(out, "implicit"), colnames(out)))
        }
    } else {
        out <- newdata
    }
    return(out)
}


# Evaluate a `subset()` or `filter()` call on the model data. The call must
# not see the hidden column which numbers the rows (see add_modeldata_rowid()):
# a predicate over every column, such as `if_all(everything(), ...)`, would
# test it too and select other rows. The rows come from an evaluation on the
# data without that column. A second evaluation, with the column, tells which
# rows of the model data they are; its ids are kept only when both evaluations
# return the same rows.
eval_on_modeldata <- function(scall, data_arg, modeldata) {
    with_data <- function(data) {
        rlang::call_modify(scall, !!!stats::setNames(list(data), data_arg))
    }
    id_col <- modeldata_rowid_col(modeldata)
    out <- rlang::eval_tidy(with_data(drop_modeldata_rowid(modeldata)))
    if (length(id_col) != 1 || !inherits(out, "data.frame")) {
        return(out)
    }
    # The call already ran once: do not repeat its warnings.
    traced <- tryCatch(
        suppressWarnings(suppressMessages(rlang::eval_tidy(with_data(modeldata)))),
        error = function(e) NULL
    )
    same_rows <- inherits(traced, "data.frame") &&
        nrow(traced) == nrow(out) &&
        id_col %in% colnames(traced) &&
        identical(setdiff(colnames(traced), id_col), colnames(out)) &&
        all(vapply(
            colnames(out),
            function(v) identical(traced[[v]], out[[v]]),
            logical(1)
        ))
    if (same_rows) {
        out[[id_col]] <- traced[[id_col]]
    }
    out
}


sanitize_newdata <- function(mfx, newdata, by, wts) {
    model <- mfx@model
    modeldata <- mfx@modeldata

    # For mice objects, defer processing - newdata might be a call
    if (inherits(model, c("mira", "amest"))) {
        # Return placeholder that will be handled in process_imputation()
        return(list(
            "newdata" = newdata, # could be a call like subset(treat == 1)
            "modeldata" = modeldata
        ))
    }

    # Input validation (skip for mice objects)
    checkmate::assert(
        checkmate::check_data_frame(newdata, null.ok = TRUE),
        checkmate::check_choice(
            newdata,
            choices = c("mean", "median", "tukey", "grid", "balanced")
        ),
        combine = "or"
    )

    # Process 'by' argument for datagrid calls
    if (isTRUE(checkmate::check_data_frame(by))) {
        by_vars <- setdiff(colnames(by), "by")
    } else if (isTRUE(checkmate::check_flag(by))) {
        by_vars <- NULL
    } else {
        by_vars <- by
    }

    # Build datagrid arguments
    args <- list(model = model)
    for (b in by_vars) {
        args[[b]] <- unique
    }

    # Process newdata input
    if (is.null(newdata)) {
        # NULL -> modeldata
        newdata <- modeldata
    } else if (identical(newdata, "mean")) {
        # string -> datagrid()
        newdata <- do.call("datagrid", args)
    } else if (identical(newdata, "median")) {
        # logicals keep their mode: `median()` of a logical returns 0.5 for even n
        args[["FUN_numeric"]] <- args[["FUN_integer"]] <-
            function(x) stats::median(x, na.rm = TRUE)
        newdata <- do.call("datagrid", args)
    } else if (identical(newdata, "tukey")) {
        args[["FUN_numeric"]] <- args[["FUN_integer"]] <-
            function(x) unique(stats::fivenum(x, na.rm = TRUE))
        newdata <- do.call("datagrid", args)
    } else if (identical(newdata, "grid")) {
        args[["FUN_numeric"]] <- args[["FUN_integer"]] <-
            function(x) unique(stats::fivenum(x, na.rm = TRUE))
        args[["FUN_factor"]] <- args[["FUN_character"]] <- args[["FUN_logical"]] <- args[["FUN_binary"]] <- unique
        newdata <- do.call("datagrid", args)
    } else if (identical(newdata, "balanced")) {
        # grid with all unique values of categorical variables, and numerics at their means
        args[["grid_type"]] <- "balanced"
        newdata <- do.call("datagrid", args)
        # Issue #580: outcome should not duplicate grid rows
        # there can be multiple response variables
        dv <- mfx@variable_names_response
        for (d in dv) {
            if (isTRUE(d %in% colnames(newdata))) {
                newdata[[d]] <- get_mean_or_mode(newdata[[d]])
                newdata <- unique(newdata)
            }
        }
    }

    # Validate that we have a data.frame
    if (!inherits(newdata, "data.frame")) {
        msg <- "Unable to extract the data from model of class `%s`. This can happen in a variety of cases, such as when a `marginaleffects` package function is called from inside a user-defined function, or using an `*apply()`-style operation on a list. Please supply a data frame explicitly via the `newdata` argument."
        msg <- sprintf(msg, class(model)[1])
        stop_sprintf(msg)
    }
    newdata_vclass <- attr(newdata, "marginaleffects_variable_class")

    # Process matrix columns
    # Issue #1327: matrix columns with single column breaks rbindlist(). See `scale()`
    newdata <- unpack_matrix_1col(newdata)

    # Issue #363: unpacking matrix columns works with {mgcv} but breaks {mclogit}
    if (inherits(model, "gam")) {
        newdata <- unpack_matrix_cols(newdata)
    }

    # setDT() below must not modify the caller's object.
    newdata <- data.table::copy(newdata)

    newdata <- restore_rowid(
        newdata,
        used = "rowid" %in% c(mfx@variable_names_predictors, by_vars, if (is.character(wts)) wts)
    )

    # Add weights column if needed
    newdata <- add_wts_column(wts, newdata, model)

    # Convert to data.table
    # setDT() raises warnings and breaks mergin with mlogit index columns
    # but as.data.table() breaks a bunch of other models, for reasons I can't
    # quite figure out
    if (inherits(model, "mlogit")) {
        newdata <- as.data.table(newdata)
    } else {
        data.table::setDT(newdata)
    }

    # A previous result can be reused as `newdata`. Its inference columns would
    # pass for new results. Genuine predictors with these names are left for
    # sanity_reserved() to reject.
    stale <- setdiff(
        intersect(reserved_inference_names(), colnames(newdata)),
        mfx@variable_names_predictors
    )
    if (length(stale) > 0) {
        data.table::set(newdata, j = stale, value = NULL)
    }

    safe <- isTRUE(getOption("marginaleffects_safe", default = TRUE))
    nc <- ncol(newdata) - length(modeldata_rowid_col(newdata))
    if (safe && isTRUE(nc > 100)) {
        warn_sprintf("The `newdata` data frame has %s columns. This can slow down computation and increase memory costs. Please supply a data frame with fewer columns to the `newdata` argument, or set `options('marginaleffects_safe'=FALSE)` to silence this warning.", nc)
    }
    if (!is.null(newdata_vclass)) {
        attr(newdata, "marginaleffects_variable_class") <- newdata_vclass
    }

    return(newdata)
}


# Name under which results display an input column called `rowid`.
rowid_display_name <- function(columns) {
    utils::tail(make.unique(c(columns, "rowid_predictor")), 1L)
}


# Undo the renaming of `rowid` in a result which is reused as `newdata`. The
# result records the new name. Without a record, the generated `rowid` of a
# converted result cannot be told apart from an ordinary column, which matters
# if `rowid` is used in the computation.
restore_rowid <- function(newdata, used) {
    alias <- attr(newdata, "marginaleffects_rowid_name")
    attr(newdata, "marginaleffects_rowid_name") <- NULL
    cols <- colnames(newdata)
    if (isTRUE(alias %in% cols)) {
        newdata[["rowid"]] <- newdata[[alias]]
        newdata[[alias]] <- NULL
    } else if (
        used && all(c("rowid", "estimate") %in% cols) &&
            any(grepl("^rowid_predictor(\\.[0-9]+)?$", cols))
    ) {
        stop_sprintf(paste(
            "`newdata` looks like a converted `marginaleffects` result, whose `rowid`",
            "column may hold row numbers instead of the original variable. Supply the",
            "result itself, or remove the `estimate` column if `rowid` is correct."
        ))
    }
    newdata
}


add_wts_column <- function(wts, newdata, model) {
    # weights must be available in the `comparisons()` function, NOT in
    # `tidy()`, because comparisons will often duplicate newdata for
    # multivariate outcomes and the like. We need to track which row matches
    # which.
    if (isFALSE(wts)) {
        if ("marginaleffects_wts_internal" %in% colnames(newdata)) {
            newdata[["marginaleffects_wts_internal"]] <- NULL
        }
        return(newdata)
    }

    if (isTRUE(wts)) {
        wtsname <- insight::find_weights(model)
        # insight cannot find the weights of svyglm models fitted on some
        # designs, such as subsets, but their model frame always stores the
        # survey weights in "(weights)".
        if (is.null(wtsname) && inherits(model, "svyglm") && "(weights)" %in% colnames(newdata)) {
            wtsname <- "(weights)"
        }
        if (
            !is.character(wtsname) ||
                length(wtsname) != 1 ||
                !wtsname %in% colnames(newdata)
        ) {
            msg <- "Unable to retrieve weights automatically from the model. Please specify `wts` argument explicitly."
            stop_sprintf(msg)
        } else {
            newdata[["marginaleffects_wts_internal"]] <- newdata[[wtsname]]
            return(newdata)
        }
    }

    flag1 <- isTRUE(checkmate::check_string(wts)) &&
        isTRUE(wts %in% colnames(newdata))
    flag2 <- isTRUE(checkmate::check_numeric(wts, len = nrow(newdata)))
    if (!flag1 && !flag2) {
        if (is.numeric(wts)) {
            stop_sprintf(
                "`wts` has length %s, but `newdata` has %s rows. Supply one weight per row in the same order. If the model omitted observations with missing values, exclude their weights too.",
                length(wts), nrow(newdata)
            )
        }
        stop_sprintf("Supply `wts` as a numeric vector of length %s or the name of a column in `newdata`.", nrow(newdata))
    }

    # weights: before sanitize_variables
    if (isTRUE(checkmate::check_string(wts))) {
        newdata[["marginaleffects_wts_internal"]] <- newdata[[wts]]
    } else {
        newdata[["marginaleffects_wts_internal"]] <- wts
    }

    return(newdata)
}



add_newdata <- function(mfx, scall, newdata = NULL, by = FALSE, wts = FALSE) {
    # For mice objects, defer all processing to process_imputation()
    if (inherits(mfx@model, c("mira", "amest"))) {
        # Store the raw newdata (could be a call) for later processing
        mfx@newdata <- scall
        return(mfx)
    }

    # Step 1: Handle quoted calls to datagrid, subset, etc.
    newdata <- sanitize_newdata_call(scall, newdata, mfx = mfx, by = by)

    # Issue #1803: a counterfactual grid built from this model data stores its
    # model-data row ids in `rowidcf`, or the model-data row of each `rowidcf`
    # in an attribute (see datagrid())
    id_col <- attr(newdata, "marginaleffects_rowidcf_modeldata")
    if (inherits(newdata, "data.frame") && "rowidcf" %in% colnames(newdata) &&
        length(id_col) == 1 && identical(id_col, modeldata_rowid_col(mfx@modeldata))) {
        rows <- attr(newdata, "marginaleffects_rowidcf_rows")
        newdata[[id_col]] <- if (is.null(rows)) newdata[["rowidcf"]] else rows[newdata[["rowidcf"]]]
    } else if (is.null(id_col) && !is.null(attr(newdata, "marginaleffects_rowidcf_source"))) {
        # Match only the original observations, never the assigned grid values.
        source <- attr(newdata, "marginaleffects_rowidcf_source")
        idx <- newdata[["rowidcf"]]
        id_col <- modeldata_rowid_col(mfx@modeldata)
        if (length(id_col) == 1L && is.integer(idx) && all(idx %in% seq_len(nrow(source)))) {
            rows <- modeldata_row_index(source, mfx@modeldata, model = mfx@model)
            if (!is.null(rows)) newdata[[id_col]] <- rows[idx]
        }
        attr(newdata, "marginaleffects_rowidcf_source") <- NULL
    }

    # Step 2: Streamlined newdata processing (combines sanitize_newdata + build_newdata)
    newdata <- sanitize_newdata(
        mfx = mfx,
        newdata = newdata,
        by = by,
        wts = wts
    )

    # Step 3: Extract numeric weights from newdata and store in @wts slot
    if ("marginaleffects_wts_internal" %in% colnames(newdata)) {
        mfx@wts <- newdata[["marginaleffects_wts_internal"]]
    } else {
        mfx@wts <- NULL
    }

    # Store processed newdata in the mfx object
    mfx@newdata <- newdata

    # Merge variable class info from newdata to handle workflows that drop raw predictors
    newdata_vclass <- attr(newdata, "marginaleffects_variable_class")
    if (is.null(newdata_vclass)) {
        if (length(mfx@variable_class) == 0) {
            newdata_vclass <- detect_variable_class(newdata, model = mfx@model)
        } else {
            missing <- setdiff(colnames(newdata), names(mfx@variable_class))
            if (length(missing) > 0) {
                newdata_vclass <- detect_variable_class(subset(newdata, select = missing))
            }
        }
    }
    if (length(newdata_vclass) > 0) {
        if (length(mfx@variable_class) == 0) {
            mfx@variable_class <- newdata_vclass
        } else {
            missing <- setdiff(names(newdata_vclass), names(mfx@variable_class))
            if (length(missing) > 0) {
                mfx@variable_class[missing] <- newdata_vclass[missing]
            }
        }
    }

    # Extract and store variable_names_datagrid attribute from newdata
    datagrid_vars <- attr(newdata, "variable_names_datagrid")
    if (!is.null(datagrid_vars)) {
        mfx@variable_names_datagrid <- datagrid_vars
    }

    # if `modeldata` is unavailable, we default to `newdata`
    flag1 <- isTRUE(checkmate::check_data_frame(mfx@modeldata, min.rows = 1))
    flag2 <- isTRUE(checkmate::check_data_frame(newdata, min.rows = 1))
    if (!flag1 && flag2) {
        mfx@modeldata <- newdata
        mfx@modeldata_available <- FALSE
        if (is.null(newdata_vclass)) {
            newdata_vclass <- detect_variable_class(newdata, model = mfx@model)
        }
        mfx@variable_class <- newdata_vclass
    }

    # Return the updated mfx object
    return(mfx)
}
