process_imputation <- function(mfx) {
    insight::check_if_installed("mice")

    model <- mfx@model
    mfxcall <- mfx@call

    micedata <- tryCatch(get_modeldata_mids(model), error = function(e) NULL)

    # Issue #1803: mice::pool() matches estimates by position. Tag rows with
    # their index in the completed data so that, when `newdata` selects rows
    # using imputed values, we can verify that row k is the same observation in
    # every imputation. sanitize_newdata() keeps an existing `rowid` column.
    if (!is.null(micedata)) {
        micedata <- lapply(micedata, function(d) {
            if (is.data.frame(d) && !"rowid" %in% colnames(d)) {
                d[["rowid"]] <- seq_len(nrow(d))
            }
            d
        })
    }

    # issue #1269: transforms must be applied after pooling
    if ("transform" %in% names(mfxcall)) {
        tr <- eval.parent(mfxcall[["transform"]])
        mfxcall[["transform"]] <- NULL
    } else {
        tr <- NULL
    }

    if (inherits(model, "mira")) {
        modellist <- model$analyses
    } else if (inherits(model, "amest")) {
        # amest already in the right format
        modellist <- model
    } else {
        stop_sprintf("MI class not implemented yet.")
    }

    # Issue #1682: Warn once if we can't recover the mids data and newdata is NULL
    if (is.null(micedata) && is.null(mfxcall[["newdata"]])) {
        warning("Could not recover the original data from the `mids` object. ",
                "When the model formula contains in-formula transformations (e.g., `bs()`, `poly()`, `log()`), ",
                "results may be incorrect. Please supply an explicit `newdata` argument or use `set_modeldata()` to attach the original data to the model.",
                call. = FALSE)
    }

    mfxlist <- vector("list", length(modellist))
    keylist <- vector("list", length(modellist))
    for (i in seq_along(modellist)) {
        calltmp <- mfxcall
        calltmp[["model"]] <- modellist[[i]]

        # Issue #1682: When newdata is NULL, provide the correct completed dataset
        # so individual models don't fall back on insight::get_data() which can
        # fail for with.mids() models (e.g., bs() gets expanded into basis columns).
        if (is.null(calltmp[["newdata"]]) && !is.null(micedata)) {
            nd <- micedata[[i]]
            # Apply subset from the original model call if present.
            # Use the formula environment as enclos so external variables
            # (e.g., subset = year >= cutoff_year) resolve correctly.
            # Use which() to drop NA rows, matching model.frame() behavior.
            subcall <- modellist[[i]]$call$subset
            if (!is.null(subcall)) {
                fallback_env <- parent.frame()
                enclos <- tryCatch(environment(stats::formula(modellist[[i]])), error = function(e) fallback_env)
                nd <- nd[which(eval(subcall, envir = nd, enclos = enclos)), , drop = FALSE]
            }
            calltmp[["newdata"]] <- nd
        }

        # Handle deferred newdata processing for calls like subset(treat == 1)
        if ("newdata" %in% names(calltmp) && rlang::is_call(calltmp[["newdata"]])) {
            newdata_call <- calltmp[["newdata"]]
            if (rlang::call_name(newdata_call) == "subset") {
                # Add the model data as the 'x' argument for subset
                if (!"x" %in% rlang::call_args_names(newdata_call)) {
                    newdata_call <- rlang::call_modify(newdata_call, x = micedata[[i]])
                }
            } else if (rlang::call_name(newdata_call) == "filter") {
                # Add the model data as the '.data' argument for filter
                if (!".data" %in% rlang::call_args_names(newdata_call)) {
                    newdata_call <- rlang::call_modify(newdata_call, .data = micedata[[i]])
                }
            } else if (grepl("^datagrid", rlang::call_name(newdata_call))) {
                # datagrid() needs the individual model to recover its data
                if (!any(c("model", "newdata") %in% rlang::call_args_names(newdata_call))) {
                    newdata_call <- rlang::call_modify(newdata_call, model = modellist[[i]])
                }
            }
            # Evaluate the newdata call with the individual model's data
            calltmp[["newdata"]] <- eval(newdata_call)
        }

        mfxlist[[i]] <- eval.parent(calltmp)

        # save the S4 structure of a single model to host the eventual output
        if (i == 1) {
            out <- mfxlist[[i]]
        }

        # before `term` is overwritten below
        keylist[[i]] <- estimate_row_keys(mfxlist[[i]])

        # needed for mice::pool(); after saving `out`
        mfxlist[[i]]$term <- seq_len(nrow(mfxlist[[i]]))

        # Needed for mice::pool() to get dfcom, even when lean = TRUE
        attr(mfxlist[[i]], "marginaleffects")@model <- modellist[[i]]
        class(mfxlist[[i]]) <- c("marginaleffects_mids", class(mfxlist[[i]]))
    }

    aligned <- vapply(keylist, same_row_keys, logical(1), b = keylist[[1]])
    if (!all(aligned)) {
        stop_sprintf(paste(
            "The rows of the estimates differ across imputations, because",
            "`newdata` or `by` depends on imputed values, so they cannot be",
            "pooled row by row. Aggregate with `avg_*()` or `by`, or select rows",
            "using variables that are not imputed."
        ))
    }

    mipool <- mice::pool(mfxlist)

    ti <- mice::tidy(mipool)
    for (col in c("estimate", "std.error", "statistic", "p.value", "conf.low", "conf.high", "df")) {
        if (col %in% colnames(ti)) {
            out[[col]] <- ti[[col]]
        } else {
            out[[col]] <- NULL
        }
    }

    out$df <- mipool$pooled$df

    # TODO: change this once we store the metadata in its final place
    out <- get_ci(out, attr(mfxlist[[1]], "marginaleffects"))

    out <- backtransform(out, transform_function(sanitize_transform(tr)))

    # `out` holds the first imputation's jacobian and vcov, which ignore the
    # between-imputation variance. Covariance-based post-processing would be
    # overconfident, so we disable it instead of returning wrong answers.
    mfx <- attr(out, "marginaleffects")
    mfx@inference_unavailable <- paste(
        "Covariance-based inference is not available for results pooled across",
        "multiple imputations: the stored jacobian and covariance matrix come",
        "from a single imputation and ignore between-imputation variance. Pass",
        "the `hypothesis` argument in the original call instead, so that it is",
        "applied within each imputation and pooled using Rubin's rules."
    )
    attr(out, "marginaleffects") <- mfx

    return(out)
}

#' tidy helper
#'
#' @noRd
#' @export
tidy.marginaleffects_mids <- function(x, ...) {
    if (!"std.error" %in% colnames(x)) {
        stop_sprintf(
            'The output does not include a `std.error` column. Some models do not generate standard errors when estimates are backtransformed (e.g., GLM models). One solution is to use `type="response"` for those models.'
        )
    }
    out <- as.data.frame(x[, c("estimate", "std.error")])
    out$term <- seq_len(nrow(out))
    return(out)
}


#' glance helper
#'
#' @noRd
#' @export
glance.marginaleffects_mids <- function(x, ...) {
    data.frame()
}
