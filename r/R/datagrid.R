mean_i <- function(x) as.integer(round(mean(x, na.rm = TRUE)))
mean_na <- function(x) mean(x, na.rm = TRUE)
unique_s <- function(x) sort(unique(x))


#' Data grids
#'
#' @description
#' Generate a data grid of user-specified values for use in the `newdata` argument of the `predictions()`, `comparisons()`, and `slopes()` functions. This is useful to define where in the predictor space we want to evaluate the quantities of interest. Ex: the predicted outcome or slope for a 37 year old college graduate.
#'
#' @param ... named arguments with vectors of values or functions for user-specified variables.
#' + Functions are applied to the variable in the `model` dataset or `newdata`, and must return a vector of the appropriate type.
#' + Character vectors are automatically transformed to factors if necessary.
#' + The output will include all combinations of these variables (see Examples below.)
#' @param model Model object
#' @param newdata data.frame (one and only one of the `model` and `newdata` arguments can be used.)
#' @param by character vector with grouping variables within which `FUN_*` functions are applied to create "sub-grids" with unspecified variables.
#' @param response Logical should the response variable be included in the grid, even if it is not specified explicitly.
#' @param FUN a function to be applied to all variables in the grid. This is useful when you want to apply the same function to all variables, such as `mean` or `median`. If you specify `FUN`, it will override the `grid_type` defaults, but not other `FUN_*` arguments below.
#' @param FUN_character the function to be applied to character variables.
#' @param FUN_factor the function to be applied to factor variables, including variables converted to factor in the model-fitting formula (e.g., `factor(cyl)`).
#' @param FUN_logical the function to be applied to logical variables.
#' @param FUN_integer the function to be applied to integer-ish variables (including columns without decimal places).
#' @param FUN_binary the function to be applied to binary variables.
#' @param FUN_numeric the function to be applied to numeric variables.
#' @param FUN_other the function to be applied to other variable types.
#' @param grid_type character. Determines the functions to apply to each variable. The defaults can be overridden by defining individual variables explicitly in `...`, or by supplying a function to one of the `FUN_*` arguments.
#'   * "mean_or_mode": Character, factor, logical, and binary variables are set to their modes. Numeric, integer, and other variables are set to their means.
#'   * "balanced": Each unique level of character, factor, logical, and binary variables are preserved. Numeric, integer, and other variables are set to their means. Warning: When there are many variables and many levels per variable, a balanced grid can be very large. In those cases, it is better to use `grid_type="mean_or_mode"` and to specify the unique levels of a subset of named variables explicitly.
#'   * "dataframe": Similar to "mean_or_mode" but creates a data frame by binding columns element-wise rather than taking the cross-product. All explicitly specified vectors must have the same length (or length 1), and the result has as many rows as the longest vector. This differs from other grid types which use `expand.grid()` or `data.table::CJ()` to create all combinations.
#'   * "counterfactual": the entire dataset is duplicated for each combination of the variable values specified in `...`. Variables not explicitly supplied to `datagrid()` are set to their observed values in the original dataset.
#' @details
#' If `datagrid` is used in a `predictions()`, `comparisons()`, or `slopes()` call as the
#' `newdata` argument, the model is automatically inserted in the `model` argument of `datagrid()`
#' call, and users do not need to specify either the `model` or `newdata` arguments. The same behavior will occur when the value supplied to `newdata=` is a function call which starts with "datagrid". This is intended to allow users to create convenience shortcuts like:
#'
#' **Warning about hierarchical grouping variables:** When using the default `grid_type = "mean_or_mode"` with hierarchical models (such as mixed models with nested grouping factors), `datagrid()` may create invalid combinations of grouping variables. For example, if you have students nested within schools, or countries nested within regions, the modal values of each grouping variable may not correspond to valid nested relationships in the data. This can cause prediction errors. To avoid this issue, explicitly specify valid combinations of hierarchical grouping variables in the `datagrid()` call, or use `grid_type = "counterfactual"` to preserve the original data structure.
#'
#' \preformatted{
#' mod <- lm(mpg ~ am + vs + factor(cyl) + hp, mtcars)
#' datagrid_bal <- function(...) datagrid(..., grid_type = "balanced")
#' predictions(model, newdata = datagrid_bal(cyl = 4))
#' }
#'
#'
#' If users supply a model, the data used to fit that model is retrieved using
#' [get_modeldata()]. Consider using [set_modeldata()] to attach the training
#' data explicitly when working in non-standard environments (e.g., `lapply()`,
#' Shiny, nested functions).
#' @return
#' A `data.frame` in which each row corresponds to one combination of the named
#' predictors supplied by the user via the `...` dots. Variables which are not
#' explicitly defined are held at their mean or mode.
#' @export
#' @examples
#' # The output only has 2 rows, and all the variables except `hp` are at their
#' # mean or mode.
#' datagrid(newdata = mtcars, hp = c(100, 110))
#'
#' # We get the same result by feeding a model instead of a data.frame
#' mod <- lm(mpg ~ hp, mtcars)
#' datagrid(model = mod, hp = c(100, 110))
#'
#' # Use in `marginaleffects` to compute "Typical Marginal Effects". When used
#' # in `slopes()` or `predictions()` we do not need to specify the
#' # `model` or `newdata` arguments.
#' slopes(mod, newdata = datagrid(hp = c(100, 110)))
#'
#' # datagrid accepts functions
#' datagrid(hp = range, cyl = unique, newdata = mtcars)
#' comparisons(mod, newdata = datagrid(hp = fivenum))
#'
#' # The full dataset is duplicated with each observation given counterfactual
#' # values of 100 and 110 for the `hp` variable. The original `mtcars` includes
#' # 32 rows, so the resulting dataset includes 64 rows.
#' dg <- datagrid(newdata = mtcars, hp = c(100, 110), grid_type = "counterfactual")
#' nrow(dg)
#'
#' # We get the same result by feeding a model instead of a data.frame
#' mod <- lm(mpg ~ hp, mtcars)
#' dg <- datagrid(model = mod, hp = c(100, 110), grid_type = "counterfactual")
#' nrow(dg)
#'
#' # Use `by` to hold variables at group-specific values
#' mod2 <- lm(mpg ~ hp + cyl, mtcars)
#' datagrid(model = mod2, hp = mean, by = "cyl")
#'
#' # Use `FUN` to apply function to all variables
#' datagrid(model = mod2, FUN = median)
#'
#' # Use `grid_type="dataframe"` for column-wise binding instead of cross-product
#' datagrid(model = mod2, hp = c(100, 200), cyl = c(4, 6), grid_type = "dataframe")
datagrid <- function(
    ...,
    model = NULL,
    newdata = NULL,
    by = NULL,
    grid_type = "mean_or_mode",
    response = FALSE,
    FUN = NULL,
    FUN_character = NULL,
    FUN_factor = NULL,
    FUN_logical = NULL,
    FUN_numeric = NULL,
    FUN_integer = NULL,
    FUN_binary = NULL,
    FUN_other = NULL) {
    checkmate::assert_choice(
        grid_type,
        choices = c("mean_or_mode", "balanced", "counterfactual", "dataframe")
    )
    checkmate::assert_function(FUN, null.ok = TRUE)
    checkmate::assert_function(FUN_character, null.ok = TRUE)
    checkmate::assert_function(FUN_factor, null.ok = TRUE)
    checkmate::assert_function(FUN_logical, null.ok = TRUE)
    checkmate::assert_function(FUN_binary, null.ok = TRUE)
    checkmate::assert_function(FUN_integer, null.ok = TRUE)
    checkmate::assert_function(FUN_numeric, null.ok = TRUE)
    checkmate::assert_function(FUN_other, null.ok = TRUE)
    checkmate::assert_character(by, null.ok = TRUE)
    checkmate::assert_data_frame(newdata, null.ok = TRUE)
    checkmate::assert_flag(response)

    if (is.null(newdata) && is.null(model)) {
        stop_sprintf("One of `newdata` and `model` must not be `NULL`.")
    }

    # internal model settings are useful if available
    internal <- "marginaleffects_internal" %in% ...names()
    if (internal) {
        mfx <- ...get("marginaleffects_internal")
    } else {
        mfx <- new_marginaleffects_internal(
            model = model,
            call = call("predictions"))
    }

    # Issue #1803: a nested counterfactual grid keeps the variables that the
    # earlier grid overwrote, so that their assigned values are never taken
    # for observations.
    grid_summaries <- list()
    previous_datagrid <- if (identical(grid_type, "counterfactual")) {
        grid_summaries <- attr(newdata, "marginaleffects_grid_summaries") %||% list()
        attr(newdata, "variable_names_datagrid")
    }

    # name of the hidden model-data id column whose values a counterfactual
    # grid stores in `rowidcf`, or finds in `previous_rows` (see below)
    previous_ids <- attr(newdata, "marginaleffects_rowidcf_modeldata")
    previous_rows <- attr(newdata, "marginaleffects_rowidcf_rows")
    source <- attr(newdata, "marginaleffects_rowidcf_source")

    # Issue #1803: a counterfactual grid overwrites observed values, after
    # which its rows cannot be matched to the model data by value. Identify
    # the rows of a user-supplied `newdata` now, while every value is observed.
    if (
        identical(grid_type, "counterfactual") &&
            inherits(newdata, "data.frame") &&
            !"rowidcf" %in% colnames(newdata) &&
            !internal
    ) {
        # A standalone grid has no model yet. Save the observed rows
        # once, indexed by rowidcf, before any intervention replaces values.
        if (is.null(model)) source <- as.data.frame(newdata)
        id_col <- modeldata_rowid_col(mfx@modeldata)
        if (length(id_col) == 1 && !id_col %in% colnames(newdata)) {
            ids <- modeldata_row_index(newdata, mfx@modeldata, model = mfx@model)
            if (!is.null(ids)) {
                newdata[[id_col]] <- ids
            }
        }
    }

    # priority: newdata. fallback: modeldata
    if (is.null(newdata)) {
        newdata <- mfx@modeldata
    }

    # sanity checks
    if (!is.null(by)) {
        checkmate::assert_subset(by, colnames(newdata), .var.name = "by")
    }

    # prune data, otherwise it can be very expensive to summarize all columns
    # hack because prune works on final marginaleffects objects
    if (!is.null(mfx@model)) {
        variable_names <- c(
            hush(insight::find_variables(mfx@model, flatten = TRUE)),
            hush(insight::find_weights(mfx@model, flatten = TRUE)),
            "marginaleffects_wts_internal",
            # counterfactual rows are copies of the original rows
            if (grid_type == "counterfactual") c("rowidcf", modeldata_rowid_col(newdata)),
            if (internal) mfx@variable_names_by,
            by)
        variable_names <- intersect(sort(unique(variable_names)), colnames(newdata))
        if (length(variable_names) > 0) {
            newdata <- subset(newdata, select = variable_names)
        }
    }
    # summary grids (means, modes, ...) are not rows of the model data
    if (grid_type != "counterfactual") {
        newdata <- drop_modeldata_rowid(newdata)
    }

    variable_class <- mfx@variable_class
    missing <- setdiff(colnames(newdata), c(names(variable_class), modeldata_rowid_col(newdata)))
    if (length(missing) > 0) {
        variable_class[missing] <- detect_variable_class(subset(newdata, select = missing))
    }

    # Counterfactual grids must identify the original row across `by` groups:
    # assign `rowidcf` before splitting, otherwise it restarts in each group.
    if (grid_type == "counterfactual" && !"rowidcf" %in% colnames(newdata)) {
        previous_ids <- NULL
        previous_rows <- NULL
        newdata <- as.data.frame(newdata)
        newdata <- cbind(data.frame(rowidcf = seq_len(nrow(newdata))), newdata)
    }

    groups <- datagrid_split(newdata, by)
    explicit <- list(...)
    focal <- setdiff(names(explicit), "marginaleffects_internal")

    # A class-specific override takes precedence over FUN and the grid default.
    default <- FUN
    if (is.null(default) && grid_type == "counterfactual") default <- identity
    categorical <- default %||% (if (grid_type == "balanced") unique_s else get_mode)
    summaries <- list(
        character = FUN_character %||% categorical,
        factor = FUN_factor %||% categorical,
        logical = FUN_logical %||% categorical,
        binary = FUN_binary %||% categorical,
        numeric = FUN_numeric %||% default %||% mean_na,
        integer = FUN_integer %||% default %||% mean_i,
        other = FUN_other %||% default %||% mean_na
    )

    # Resolve the summary for each column once, then apply it within groups.
    implicit <- setdiff(names(newdata), names(explicit))
    response_names <- datagrid_response_names(model)
    if (!response) implicit <- setdiff(implicit, response_names)
    summarize <- lapply(implicit, function(i) {
        if (grid_type == "balanced" && i %in% response_names) return(get_mean_or_mode)
        kind <- variable_class[i]
        if (kind %in% c("strata", "cluster")) kind <- "factor"
        summaries[[kind]] %||% summaries$other
    })
    names(summarize) <- implicit

    modeldata <- if (NROW(mfx@modeldata) > 0) mfx@modeldata
    level_cols <- intersect(focal, names(modeldata))
    # Keep the original order and ties before unique() and CJ() change them.
    # A later counterfactual intervention can replace an earlier summary.
    grid_summaries[focal] <- NULL
    summary_names <- character()
    if (internal) {
        for (v in mfx@variables) {
            if (isTRUE(v$summary_grid)) grid_summaries[[v$name]] <- v$value
        }
    } else {
        candidates <- explicit
        if (grid_type != "counterfactual") candidates <- c(candidates, summarize)
        summary_names <- setdiff(names(Filter(grid_summary_function, candidates)), by)
    }
    out_split <- vector("list", length(groups))
    for (k in seq_along(groups)) {
        group <- groups[[k]]
        values <- list()
        for (e in focal) {
            value <- explicit[[e]]
            if (is.function(value)) {
                if (!e %in% names(group)) {
                    warn_sprintf("The variable '%s' is not in the newdata.", e)
                }
                values[[e]] <- value(group[[e]])
            } else if (isTRUE(checkmate::check_atomic_vector(value))) {
                # Dataframe grids preserve pairings, including repeated values.
                values[[e]] <- if (grid_type == "dataframe") value else unique(value)
            } else {
                stop_sprintf("The value for '%s' must be a vector or a function.", e)
            }
        }

        held <- list()
        for (i in implicit) {
            held[[i]] <- summarize[[i]](group[[i]])
        }
        for (e in names(values)) {
            values[[e]] <- sanitize_datagrid_factor(
                values[[e]], group[[e]], variable_class, e,
                modeldata_col = if (e %in% level_cols) modeldata[[e]]
            )
        }
        out_split[[k]] <- datagrid_bind(group, held, values, grid_type)
        for (e in summary_names) {
            raw <- values[[e]] %||% held[[e]]
            if (!is.numeric(raw)) next
            if (length(by)) {
                grid_summaries[[e]][[k]] <- raw
            } else {
                grid_summaries[[e]] <- raw
            }
        }
    }
    # Equal summaries in different groups are separate positions.
    if (length(by) && length(summary_names)) {
        labels <- lapply(groups, function(g) as.data.frame(g)[1L, by, drop = FALSE])
        for (e in intersect(summary_names, names(grid_summaries))) {
            attr(grid_summaries[[e]], "groups") <- labels
        }
    }
    out <- data.frame(data.table::rbindlist(out_split), check.names = FALSE)

    if (length(grid_summaries)) attr(out, "marginaleffects_grid_summaries") <- grid_summaries
    attr(out, "variable_names_datagrid") <- unique(c(previous_datagrid, focal))
    attr(out, "marginaleffects_variable_class") <- variable_class

    # Grids returned to the user do not show the hidden model-data id column
    # (see add_modeldata_rowid()). Its values are in `rowidcf` when the grid
    # holds the model data, and otherwise in an attribute with the model-data
    # row of each `rowidcf`. Its name, which identifies the model data, is kept
    # in another attribute. add_newdata() restores the column. Row subsets keep
    # the attributes; selecting columns drops them, and the rows are then not
    # identified.
    if (grid_type == "counterfactual" && !internal) {
        id_col <- modeldata_rowid_col(out)
        if (length(id_col) == 1 && nrow(out) > 0 && !anyNA(out[[id_col]])) {
            previous_ids <- id_col
            previous_rows <- NULL
            if (!identical(out[[id_col]], out[["rowidcf"]])) {
                idx <- match(seq_len(max(out[["rowidcf"]])), out[["rowidcf"]])
                previous_rows <- out[[id_col]][idx]
            }
        }
        out <- drop_modeldata_rowid(out)
        attr(out, "marginaleffects_rowidcf_modeldata") <- previous_ids
        attr(out, "marginaleffects_rowidcf_rows") <- previous_rows
        attr(out, "marginaleffects_rowidcf_source") <- source
    }

    return(out)
}


datagrid_split <- function(newdata, by) {
    if (!length(by)) return(list(newdata))
    # A data.table would interpret `by` as a column symbol.
    idx <- as.data.frame(newdata)[, by, drop = FALSE]
    if (anyNA(idx)) {
        warn_sprintf("Rows with missing values in the `by` variable(s) are dropped from the grid.")
    }
    # Issue #1803: splitting by labels joins them with ".", which can merge
    # distinct strata. Preserve factor order and full numeric precision.
    codes <- lapply(idx, function(x) {
        if (is.factor(x)) as.integer(droplevels(x)) else match(x, sort(unique(x)))
    })
    unname(split(newdata, codes, drop = TRUE))
}


datagrid_bind <- function(group, held, values, grid_type) {
    if (grid_type == "counterfactual") {
        explicit <- do.call(data.table::CJ, values)
        implicit <- as_data_table_select(group, setdiff(names(group), names(explicit)))
        return(scenario_grid(implicit, explicit))
    }

    x <- c(held, values, use.names = TRUE)
    if (grid_type != "dataframe") return(do.call(data.table::CJ, x))
    if (length(setdiff(unique(lengths(x)), 1)) > 1) {
        stop_sprintf('With `grid_type="dataframe"`, the length of each vector must be 1 or be the same for every variable.')
    }
    as.data.frame(x, check.names = FALSE)
}


datagrid_response_names <- function(model) {
    # `response = FALSE` drops the response unless the user named it explicitly.
    # A balanced grid must never balance on the response, which would
    # multiply the rows; with `response = TRUE` it is held at its mean or mode.
    response_names <- hush(insight::find_response(model, flatten = TRUE))
    # For brms, `find_response()` also returns auxiliary variables from the
    # left-hand side, such as the denominator in `y | trials(n)`. Those are
    # required in `newdata`; only the modeled outcome itself should be dropped.
    # brms strips `.` and `_` from response names (`vote_1992` -> `vote1992`),
    # so we compare on names sanitized the same way. Issue #1768.
    if (inherits(model, "brmsfit")) {
        brms_response_names <- c(model$formula$resp, model$formula$responses)
        if (length(brms_response_names) > 0) {
            sanitized <- gsub("\\.|_", "", make.names(response_names))
            response_names <- response_names[sanitized %in% brms_response_names]
        }
    }
    response_names
}


sanitize_datagrid_factor <- function(values, newdata_col, variable_class, var_name, modeldata_col = NULL) {
    if (
        is.factor(newdata_col) ||
            is.factor(modeldata_col) ||
            isTRUE(check_variable_class(variable_class, var_name, "factor"))
    ) {
        level_source <- newdata_col
        if (!is.null(modeldata_col) && length(modeldata_col) > 0) {
            level_source <- modeldata_col
        }
        if (is.factor(level_source)) {
            levs <- levels(level_source)
        } else {
            levs <- as.character(sort(unique(level_source)))
        }
        values <- as.character(values)
        if (!all(values %in% c(levs, NA))) {
            msg <- sprintf(
                'The "%s" element corresponds to a factor variable. The values supplied must be one of the factor levels: %s.',
                var_name,
                toString(dQuote(levs, NULL))
            )
            stop(msg, call. = FALSE)
        }

        values <- factor(values, levels = levs)
    }
    return(values)
}
