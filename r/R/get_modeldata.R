#' Get or set the dataset used to fit a model
#'
#' `get_modeldata()` retrieves the data used to fit a model. If the data was
#' previously attached via `set_modeldata()`, it is returned directly. Otherwise,
#' the data is retrieved from the model object or the environment using
#' `insight::get_data()`.
#'
#' `set_modeldata()` attaches a dataset to a model object as an attribute. This
#' is useful when the training data may not be available in the environment where
#' `marginaleffects` functions are called, such as inside `lapply()`, in Shiny
#' apps, or in nested function calls. By attaching the data explicitly, you ensure
#' that `marginaleffects` always uses the correct dataset.
#'
#' @inheritParams slopes
#' @param newdata A data frame to attach to the model object.
#' @return `get_modeldata()` returns a data frame of the original data used to
#'   fit the model, or `NULL` if not available. `set_modeldata()` returns the
#'   model with the data attached as an attribute.
#' @rdname get_modeldata
#' @export
get_modeldata <- function(model, ...) {
    # Check for user-supplied data via set_modeldata()
    modeldata <- attr(model, "marginaleffects_modeldata")

    if (is.null(modeldata)) {
        # Fall back to insight, capturing any warnings
        insight_warnings <- NULL
        modeldata <- tryCatch(
            withCallingHandlers(
                insight::get_data(model, verbose = TRUE, additional_variables = TRUE),
                warning = function(w) {
                    insight_warnings <<- c(insight_warnings, conditionMessage(w))
                    invokeRestart("muffleWarning")
                }
            ),
            error = function(e) NULL
        )
        modeldata <- restore_survey_variables(model, modeldata)
        if (inherits(model, "lavaan")) {
            modeldata <- lavaan_modeldata(model, modeldata)
        }
        # Issue #1803: insight re-evaluates `subset` with base::subset(), which
        # fails for index subsets such as `1:10`, and then returns the full
        # data. Recover the fitted rows when the model stores its frame;
        # otherwise warn every time, because the default `newdata` would
        # include observations that were not used in fitting.
        subset_warning <- grepl(
            "could not retrieve the subset",
            gsub("[[:space:]]+", " ", insight_warnings),
            fixed = TRUE
        )
        if (!is.null(modeldata) && any(subset_warning)) {
            insight_warnings <- insight_warnings[!subset_warning]
            recovered <- recover_fitted_rows(model, modeldata)
            if (is.null(recovered)) {
                warning(paste(
                    "The subset of observations used to fit this model could not be",
                    "recovered reliably. Default predictions may include observations",
                    "not used in fitting. Supply `newdata` or use `set_modeldata()`."
                ), call. = FALSE)
            } else {
                modeldata <- recovered
            }
        }

        # If insight raised warnings, re-emit once with recommendation
        if (!is.null(modeldata) && length(insight_warnings) > 0) {
            msg <- paste(
                "The training data could not be extracted reliably from the model object.",
                "Column types, factor levels, or values may have been coerced or altered.",
                "It is safer to use `set_modeldata(model, data)` to attach the training data explicitly.",
                paste("Original warning from `insight::get_data()`:", insight_warnings, collapse = " ")
            )
            warn_once(msg, "marginaleffects_modeldata_from_environment")
        }
    }

    modeldata <- unpack_matrix_1col(modeldata)
    if (is.null(modeldata)) {
        return(NULL)
    }
    # Avoid mutating a data.table returned by reference (would affect the model's
    # original data.table object).
    modeldata <- data.table::copy(modeldata)
    data.table::setDF(modeldata)
    return(modeldata)
}


# Hidden column numbering the rows of the model data. It is added once, when
# the model data is stored in `mfx@modeldata`, and travels with every row
# copied from it: the default `newdata`, `subset()` and `filter()` calls,
# counterfactual grids, and `variables` expansions. Nothing else creates it.
# Row identifiers such as `rowid` number the rows of `newdata`, not the model
# data. The column name ends with a hash of the model data, so ids carried
# over from another model data (e.g., a grid built for another model) are
# never mistaken for ids of this one.
modeldata_rowid_prefix <- "marginaleffects_rowid_"


modeldata_rowid_col <- function(x) {
    # prefix and hash: a user column which merely starts alike is not internal
    grep(paste0("^", modeldata_rowid_prefix, "[0-9a-f]{32}$"), colnames(x), value = TRUE)
}


add_modeldata_rowid <- function(modeldata) {
    if (!inherits(modeldata, "data.frame") || nrow(modeldata) == 0) {
        return(modeldata)
    }
    modeldata <- drop_modeldata_rowid(modeldata)
    col <- paste0(modeldata_rowid_prefix, rlang::hash(modeldata))
    modeldata[[col]] <- seq_len(nrow(modeldata))
    modeldata
}


drop_modeldata_rowid <- function(x) {
    # `[[<-` keeps the other attributes and works on data.tables
    if (inherits(x, "data.frame")) {
        for (col in modeldata_rowid_col(x)) {
            x[[col]] <- NULL
        }
    }
    x
}


# Map each row of `x` to its row in `modeldata`, or return NULL.
# 1. The hidden id column of this model data, when every row carries it.
# 2. Otherwise, an exact match on the values of the shared columns, except
#    `overwritten` columns (counterfactual values). Each row of `x` must match
#    exactly one row of the model data. Counterfactual grids (`rowidcf`) are
#    never matched by value. Rows of the model data which tie on every column
#    are interchangeable only if `model` gave them the same fitting weight.
modeldata_row_index <- function(x, modeldata, overwritten = character(), model = NULL) {
    if (!inherits(x, "data.frame") || !inherits(modeldata, "data.frame") || nrow(modeldata) == 0) {
        return(NULL)
    }
    col <- modeldata_rowid_col(modeldata)
    if (length(col) == 1 && col %in% colnames(x) && !anyNA(x[[col]])) {
        return(as.integer(x[[col]]))
    }

    # In a counterfactual grid, assigned values look like observed ones, and
    # the record of which columns were overwritten is easily lost (e.g., by
    # selecting columns, or nesting grids). Its rows are never matched by
    # value: only ids inherited from the model data identify them.
    if ("rowidcf" %in% colnames(x)) {
        return(NULL)
    }

    # A column named rowid in the fitted data can itself be a predictor.
    ignored <- c("rowidcf", "marginaleffects_wts_internal")
    common <- setdiff(intersect(colnames(x), colnames(modeldata)), c(ignored, overwritten))
    common <- setdiff(common, modeldata_rowid_col(modeldata))
    # Columns of a class which exact_key() cannot compare (e.g., list columns)
    # are left out of the match, and checked afterwards: the matched rows must
    # hold identical values.
    keys_of <- function(dat, cols) {
        out <- lapply(stats::setNames(cols, cols), function(v) {
            tryCatch(exact_key(dat[[v]]), error = function(e) NULL)
        })
        Filter(Negate(is.null), out)
    }
    key_model <- keys_of(modeldata, common)
    key_x <- keys_of(x, common)
    keyed <- intersect(names(key_model), names(key_x))
    if (length(keyed) == 0) {
        return(NULL)
    }
    keys <- sprintf("k%s", seq_along(keyed))
    out <- tryCatch(
        {
            tab_model <- data.table::as.data.table(stats::setNames(key_model[keyed], keys))
            tab_x <- data.table::as.data.table(stats::setNames(key_x[keyed], keys))
            # Model rows that tie on every column are interchangeable: pair the
            # k-th copy in `x` with the k-th copy in the model data, starting
            # over when `x` repeats a row more often. Rows that tie only on the
            # matched columns stay ambiguous, as do ties when some column of
            # the model data cannot be compared.
            all_cols <- setdiff(colnames(modeldata), c(ignored, modeldata_rowid_col(modeldata)))
            key_all <- keys_of(modeldata, all_cols)
            comparable <- length(key_all) == length(all_cols)
            # Fitting weights supplied outside the data (`weights = w`) make
            # otherwise identical rows contribute differently to the fit.
            fit_wts <- get_modeldata_fit_weights(model, nrow(modeldata))
            if (!is.null(fit_wts)) {
                key_all[["marginaleffects_fit_weights"]] <- fit_wts
            }
            if (
                comparable &&
                    nrow(unique(tab_model)) == nrow(unique(data.table::as.data.table(key_all)))
            ) {
                tab_model[, "copy" := data.table::rowidv(tab_model, cols = keys)]
                n_model <- tab_model[, list(marginaleffects_n = .N), by = keys]
                tab_x <- n_model[tab_x, on = keys]
                # A row repeated in `x` more often than the model data holds
                # copies of it is only unambiguous when every copy is repeated
                # equally, as in a grid which repeats each row once per
                # counterfactual value. Otherwise, which copies were repeated
                # is a guess, and it changes the standard errors.
                n_x <- tab_x[, list(marginaleffects_nx = .N), by = keys]
                n_x <- n_model[n_x, on = keys]
                ambiguous <- n_x[["marginaleffects_nx"]] > n_x[["marginaleffects_n"]] &
                    n_x[["marginaleffects_nx"]] %% n_x[["marginaleffects_n"]] != 0L
                if (any(ambiguous, na.rm = TRUE)) {
                    stop("ambiguous repeated rows")
                }
                copy <- (data.table::rowidv(tab_x, cols = keys) - 1L) %% tab_x[["marginaleffects_n"]] + 1L
                data.table::set(tab_x, j = "copy", value = copy)
                keys <- c(keys, "copy")
            }
            tab_model[, "marginaleffects_row" := seq_len(.N)]
            # several matches for one row make the result too long
            tab_model[tab_x, on = keys, allow.cartesian = TRUE][["marginaleffects_row"]]
        },
        error = function(e) NULL
    )
    if (is.null(out) || length(out) != nrow(x) || anyNA(out)) {
        return(NULL)
    }
    for (v in setdiff(common, keyed)) {
        same <- tryCatch(
            identical(x[[v]], modeldata[[v]][out], num.eq = FALSE),
            error = function(e) FALSE
        )
        if (!same) {
            return(NULL)
        }
    }
    as.integer(out)
}


# Prior weights of `model`, one per row of the model data, or NULL when the
# model has none. Weights which cannot be aligned with the rows are replaced by
# distinct values, which keeps tied rows ambiguous.
get_modeldata_fit_weights <- function(model, n) {
    if (is.null(model)) {
        return(NULL)
    }
    w <- tryCatch(stats::weights(model), error = function(e) NULL)
    if (is.null(w)) {
        w <- tryCatch(model[["model"]][["(weights)"]], error = function(e) NULL)
    }
    if (is.null(w)) {
        return(NULL)
    }
    w <- tryCatch(as.numeric(w), error = function(e) NULL)
    if (length(w) != n) {
        return(seq_len(n))
    }
    w
}


# Column values for exact row matching: numbers (including dates, date-times,
# durations in seconds, and labelled numbers) as doubles, and categories as
# text. Other classes (e.g., measurement units) cannot be compared safely and
# raise an error.
exact_key <- function(z) {
    if (!is.atomic(z) || !is.null(dim(z))) {
        stop("unsupported column")
    }
    # labelled vectors (haven) compare on their underlying values
    if (inherits(z, "haven_labelled")) {
        z <- unclass(z)
    }
    if (inherits(z, "POSIXlt")) {
        z <- as.POSIXct(z)
    }
    if (inherits(z, "difftime")) {
        return(as.numeric(z, units = "secs"))
    }
    if (is.factor(z) || is.character(z)) {
        return(as.character(z))
    }
    if (!is.null(oldClass(z)) && !inherits(z, c("Date", "POSIXct"))) {
        stop("unsupported column")
    }
    as.numeric(unclass(z))
}


# Match the row names of the model frame stored by lm(), glm() and similar
# models (no model.frame() call) to the recovered data. Return NULL unless the
# match is complete, unique, and consistent with the values of shared columns.
# The fitted rows may be every row in another order, as with `subset = n:1`:
# the scores follow the fitted order, so the model data must too.
recover_fitted_rows <- function(model, modeldata) {
    mf <- tryCatch(model[["model"]], error = function(e) NULL)
    if (!is.data.frame(mf) || nrow(mf) == 0 || nrow(mf) > nrow(modeldata)) {
        return(NULL)
    }
    modeldata <- as.data.frame(modeldata)
    idx <- match(row.names(mf), row.names(modeldata))
    if (anyNA(idx) || anyDuplicated(idx) > 0) {
        return(NULL)
    }
    out <- modeldata[idx, , drop = FALSE]
    for (col in intersect(colnames(mf), colnames(out))) {
        a <- mf[[col]]
        b <- out[[col]]
        if (is.atomic(a) && is.null(dim(a)) && is.atomic(b) && is.null(dim(b))) {
            if (!isTRUE(all.equal(as.vector(a), as.vector(b), check.attributes = FALSE))) {
                return(NULL)
            }
        }
    }
    out
}


#' @rdname get_modeldata
#' @export
set_modeldata <- function(model, newdata) {
    checkmate::assert_data_frame(newdata)
    # Deep copy to protect against data.table reference semantics
    attr(model, "marginaleffects_modeldata") <- data.table::copy(newdata)
    model
}
