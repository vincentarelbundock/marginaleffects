# Helper functions for add_variables()

get_predictors <- function(variables, mfx) {
    model <- mfx@model
    newdata <- mfx@newdata

    stop_zero <- function(predictors) {
        if (length(predictors) == 0) {
            msg <- "There is no valid predictor variable. Please change the `variables` argument or supply an alternative data frame to the `newdata` argument."
            stop_sprintf(msg)
        }
    }

    # variables -> predictors (named list)
    if (isTRUE(checkmate::check_list(variables, names = "unique"))) {
        predictors <- variables
    } else if (isTRUE(checkmate::check_character(variables))) {
        predictors <- stats::setNames(
            rep(list(NULL), length(variables)),
            variables)
    } else {
        # we don't want group ids in multi-level models and other weirdness
        predictors <- insight::find_predictors(mfx@model, component = "all")

        # mhurdle names variables weirdly
        if (inherits(model, "mhurdle")) {
            predictors <- unlist(predictors)
            predictors <- list(conditional = predictors)
        }

        known <- c("fixed", "conditional", "zero_inflated", "scale", "nonlinear")
        if (any(known %in% names(predictors))) {
            predictors <- predictors[known]
        }
        predictors <- unlist(predictors)
        predictors <- setdiff(predictors, mfx@variable_names_response)
        predictors <- stats::setNames(
            rep(list(NULL), length(predictors)),
            predictors)
    }
    stop_zero(predictors)

    # warn if missing from `newdata`
    miss <- setdiff(names(predictors), colnames(newdata))
    if (length(miss) > 0) {
        msg <- sprintf("Variable(s) not found in `newdata`: %s.", toString(miss))
        warn_sprintf(msg)
        predictors <- predictors[names(predictors) %in% colnames(newdata)]
    }
    stop_zero(predictors)

    # warn if matrix column
    mat <- names(predictors)[mfx@variable_class[names(predictors)] %in% "matrix"]
    if (length(mat)) {
        warn_sprintf("Matrix columns are not supported: %s. Use the `variables` argument to specify valid predictors, or use a function like `drop()` to convert your matrix columns into vectors.", toString(mat))
        predictors <- predictors[setdiff(names(predictors), mat)]
    }
    stop_zero(predictors)

    # sometimes `insight` returns interaction component as if
    # it were a constituent variable
    idx <- grepl(":", names(predictors))
    predictors <- predictors[!idx]
    stop_zero(predictors)

    return(predictors)
}

add_prediction_functions <- function(predictors, modeldata) {
    # functions to values
    # only for predictions; get_comparisons_data_numeric handles this for comparisons()
    # do this before NULL-to-defaults so we can fill it in with default in case of failure
    for (v in names(predictors)) {
        if (is.function(predictors[[v]])) {
            tmp <- hush(predictors[[v]](modeldata[[v]]))
            if (is.null(tmp)) {
                msg <- sprintf(
                    "The `%s` function produced invalid output when applied to the dataset used to fit the model.",
                    v
                )
                warn_sprintf(msg)
            }
            predictors[[v]] <- tmp
        }
    }
    predictors
}

# string shortcuts for numeric variables in predictions()
# returns NULL when `value` is not a known shortcut
numeric_shortcut_values <- function(value, x) {
    if (identical(value, "iqr")) {
        stats::quantile(x, probs = c(0.25, 0.75), na.rm = TRUE)
    } else if (identical(value, "minmax")) {
        c(min(x, na.rm = TRUE), max(x, na.rm = TRUE))
    } else if (identical(value, "sd")) {
        s <- stats::sd(x, na.rm = TRUE)
        m <- mean(x, na.rm = TRUE)
        c(m - s / 2, m + s / 2)
    } else if (identical(value, "2sd")) {
        s <- stats::sd(x, na.rm = TRUE)
        m <- mean(x, na.rm = TRUE)
        c(m - s, m + s)
    } else if (identical(value, "threenum")) {
        s <- stats::sd(x, na.rm = TRUE)
        m <- mean(x, na.rm = TRUE)
        c(m - s, m, m + s)
    } else if (identical(value, "fivenum")) {
        stats::fivenum(x)
    } else {
        NULL
    }
}

# Replace a numeric string shortcut (e.g., "iqr") by its values, or error on an
# unknown string. Non-string values are returned unchanged.
apply_numeric_shortcut <- function(value, x, name) {
    tmp <- numeric_shortcut_values(value, x)
    if (!is.null(tmp)) {
        return(tmp)
    }
    if (is.character(value)) {
        msg <- sprintf(
            '%s is a numeric variable. The summary shortcuts supported by the variables argument are: "iqr", "minmax", "sd", "2sd", "threenum", "fivenum".',
            name
        )
        stop_sprintf(msg)
    }
    value
}

default_predictor_value <- function(type, x, comparisons) {
    if (type %in% "binary") return(0:1)
    if (type %in% "numeric") {
        if (comparisons) return(1)
        observed <- unique(x)
        if (length(observed) < 6L) return(observed)
        return(stats::fivenum(x))
    }
    if (comparisons) return("reference")
    if (is.factor(x) && !is.null(levels(x))) return(as.factor(levels(x)))
    unique(x)
}

# A shortcut can also be a literal level. Check observed values and unused
# factor levels before suggesting that the user meant a comparison.
check_prediction_levels <- function(value, x, name, shortcuts) {
    if (!is.character(value) && !is.factor(value)) return(invisible(NULL))
    valid <- as.character(x)
    if (is.factor(x)) valid <- union(valid, levels(x))
    requested <- as.character(value)
    if (all(requested %in% valid)) return(invisible(NULL))

    invalid <- intersect(requested, shortcuts)
    if (length(invalid)) {
        stop_sprintf(
            "These values are only supported by the `variables` argument in the `comparisons()` function: %s",
            toString(invalid)
        )
    }
    stop_sprintf(
        "Some elements of the `variables` argument are not in their original data. Check this variable: %s",
        name
    )
}


# Classify the supplied value once. Functions are evaluated against the
# actual comparison grid later, after padding and any row expansion.
predictor_shape <- function(value, type, x, v, comparisons, n) {
    if (is.data.frame(value) && nrow(value) == n) return("manual")
    if (type %in% "binary") {
        if (!isTRUE(checkmate::check_numeric(value)) || !is_binary(value)) {
            stop_sprintf(
                "The `%s` variable is binary. The corresponding entry in the `variables` argument must be 0 or 1.",
                v
            )
        }
        if (comparisons && length(value) != 2L) {
            stop_sprintf(
                "The `%s` variable is binary. The corresponding entry in the `variables` argument must be a vector of length 2.",
                v
            )
        }
        return(if (comparisons) "pair" else "values")
    }

    shortcuts <- c(
        "reference", "sequential", "pairwise", "all",
        "revpairwise", "revsequential", "revreference"
    )
    if (!comparisons) {
        if (!type %in% "numeric") check_prediction_levels(value, x, v, setdiff(shortcuts, "all"))
        return("values")
    }
    if (is.function(value)) return("custom")
    if (type %in% "numeric") {
        if (isTRUE(checkmate::check_numeric(value, min.len = 1, max.len = 2))) {
            return(if (length(value) == 1L) "increment" else "pair")
        }
        if (isTRUE(checkmate::check_choice(value, c("iqr", "minmax", "sd", "2sd")))) {
            return(as.character(value))
        }
        stop_sprintf("The %s element of the `variables` argument is invalid.", v)
    }

    # Categorical manual frames are checked against the final grid.
    if (is.data.frame(value)) return("manual")
    if (isTRUE(checkmate::check_vector(value, len = 2))) return("pair")
    valid <- c(shortcuts, if (is.factor(x) || identical(type, "logical")) "minmax")
    if (!isTRUE(checkmate::check_choice(value, valid))) {
        stop_sprintf(
            "The %s element of the `variables` argument must be a vector of length 2 or one of: %s",
            v, toString(valid)
        )
    }
    "shortcut"
}

comparison_is_slope <- function(key) {
    "eps" %in% comparison_registry[[key %||% NA_character_]]$arguments
}


# A predictor mapping must use the same ratio of means as grouping by
# column name. Output-label mappings rely on the unit contrast labels.
resolve_comparison <- function(mfx) {
    key <- mfx@comparison
    if (!is.character(key)) return(key)
    entry <- comparison_registry[[key]]
    by <- mfx@by
    grouped <- isTRUE(by) || is.character(by) ||
        (isTRUE(entry$nonlinear) && by_maps_predictors(by, names(mfx@newdata)))
    if (!grouped && entry$reduction == "unit") return(key)
    if ("marginaleffects_wts_internal" %in% names(mfx@newdata)) {
        entry$weighted
    } else {
        entry$average
    }
}


# Resolve each predictor once. Built-ins take their operation, label and
# categorical alternative from the same entry, including weighted averages.
compile_variables <- function(predictors, mfx) {
    comparisons <- mfx@calling_function == "comparisons"
    comparison <- resolve_comparison(mfx)
    custom <- is.function(comparison)
    requested <- if (custom) NA_character_ else comparison %||% "difference"
    entry <- if (custom) {
        list(fun = comparison, arguments = names(formals(comparison)), label = "custom", categorical = requested)
    } else {
        comparison_registry[[requested]]
    }

    for (v in names(predictors)) {
        type <- unname(mfx@variable_class[v]) %||% NA_character_
        if (type %in% "integer") type <- "numeric"
        x <- mfx@modeldata[[v]]
        value <- predictors[[v]] %||% default_predictor_value(type, x, comparisons)
        if (!comparisons && type %in% "numeric" && is.character(value)) {
            value <- apply_numeric_shortcut(value, x, v)
        }
        shape <- predictor_shape(value, type, x, v, comparisons, nrow(mfx@newdata))
        key <- requested
        op <- entry
        if (!identical(entry$categorical, requested) && !type %in% "numeric") {
            key <- entry$categorical
            op <- comparison_registry[[key]]
        }
        if (comparisons && type %in% "numeric" && shape != "manual" && comparison_is_slope(key)) {
            shape <- "slope"
        }
        eps <- mfx@eps
        if (is.null(eps) && is.numeric(x)) {
            eps <- 1e-4 * diff(range(x, na.rm = TRUE, finite = TRUE))
            if (eps == 0) eps <- 1e-4
            check_eps_representable(eps, c(x, mfx@newdata[[v]]), v, key)
        }
        predictors[[v]] <- list(
            name = v, "function" = op$fun, label = op$label,
            value = value, comparison = comparison, fun_key = key, eps = eps,
            type = type, shape = shape, arguments = op$arguments
        )
    }
    predictors
}


# Issue #1803: x +/- eps / 2 is evaluated at the magnitude of x. When the
# default step is below the spacing of representable values there (e.g., a
# timestamp-like predictor with a tiny range), the perturbation is rounded away
# and slopes collapse to 0. Error instead of returning wrong slopes. Only
# slopes use the step; contrasts are unaffected.
check_eps_representable <- function(eps, x, variable, key) {
    if (!comparison_is_slope(key) || !is.numeric(x)) {
        return(invisible(NULL))
    }
    x <- x[is.finite(x)]
    if (length(x) == 0) {
        return(invisible(NULL))
    }
    a <- max(abs(x))
    if (a + eps / 2 == a) {
        stop_sprintf(
            "The finite-difference step for `%s` (%s) is lost to floating-point rounding at the magnitude of its values (up to %s). Rescale or center this predictor, or supply a larger `eps`.",
            variable,
            format(eps, digits = 3),
            format(a, digits = 3)
        )
    }
    invisible(NULL)
}

sanitize_internal_variables <- function(predictors, mfx) {
    model <- mfx@model
    # can't take the slope of an outcome, except in weird brms models (issue #1006)
    if (!inherits(model, "brmsfit") || !isTRUE(length(model$formula$forms) > 1)) {
        dv <- mfx@variable_names_response
        # sometimes insight doesn't work
        if (length(dv) > 0) {
            predictors <- predictors[setdiff(names(predictors), dv)]
        }
    }
    if (length(predictors) == 0) {
        stop_sprintf(
            "There is no valid predictor variable. Please make sure your model includes predictors and use the `variables` argument."
        )
    }

    # sort variables alphabetically
    predictors <- predictors[sort(names(predictors))]

    # internal variables are not predictors
    predictors <- predictors[
        !names(predictors) %in% c("marginaleffects_wts_internal", "rowid_dedup")
    ]
    if (length(predictors) == 0 && mfx@calling_function == "comparisons") {
        stop_sprintf("No valid predictor variable.")
    }

    predictors
}

# input: character vector or named list
# output: named list of lists where each element represents a variable with: name, value, function, label
add_variables <- function(
    variables,
    mfx) {
    if (is.null(variables) && mfx@calling_function == "predictions") return(mfx)
    checkmate::assert(
        checkmate::check_null(variables),
        checkmate::check_character(variables, min.len = 1, names = "unnamed"),
        checkmate::check_list(variables, min.len = 1, names = "unique"),
        combine = "or"
    )

    # Extract and normalize predictors
    predictors <- get_predictors(variables, mfx)
    if (mfx@calling_function == "predictions") {
        predictors <- add_prediction_functions(predictors, mfx@modeldata)
    }
    predictors <- compile_variables(predictors, mfx)
    mfx@variables <- sanitize_internal_variables(predictors, mfx)
    return(mfx)
}


detect_variable_class <- function(modeldata, model = NULL) {
    if (is.null(modeldata)) {
        return(character())
    }

    # this can be costly on large datasets, when only a portion of
    # variables are used in the model
    variables <- NULL
    variables_list <- NULL
    if (!is.null(model)) {
        variables_list <- tryCatch(
            insight::find_variables(model, flatten = FALSE, verbose = FALSE),
            error = function(e) NULL
        )
        variables <- unlist(variables_list, use.names = FALSE)
        # Always include all columns that are actually present in modeldata
        # This ensures that variables used in 'by' arguments get properly classified
        if (!is.null(variables)) {
            variables <- union(variables, colnames(modeldata))
        }
    }
    if (is.null(variables)) variables <- colnames(modeldata)

    out <- modeldata

    cl <- NULL
    for (col in variables) {
        if (is.matrix(out[[col]])) {
            cl[col] <- "matrix"
        } else if (is.logical(out[[col]])) {
            cl[col] <- "logical"
        } else if (is.character(out[[col]])) {
            cl[col] <- "character"
        } else if (is.factor(out[[col]])) {
            cl[col] <- "factor"
        } else if (inherits(out[[col]], "Surv")) {
            # is numeric but breaks the %in% 0:1 check
            cl[col] <- "other"
        } else if (isTRUE(checkmate::check_integerish(out[[col]]))) {
            if (is_binary(out[[col]])) {
                cl[col] <- "binary"
            } else {
                cl[col] <- "integer"
            }
        } else if (is.numeric(out[[col]])) {
            cl[col] <- "numeric"
        } else {
            cl[col] <- "other"
        }
    }

    if (is.null(model)) {
        return(cl)
    }

    te <- hush(insight::find_terms(model, flatten = TRUE))

    # in-formula conversions: `factor(x, levels = ...)`, `as.numeric(x)`, ...
    # Parsing handles extra arguments and nested parentheses which a regex
    # on the term string silently mishandled.
    cl[names(cl) %in% in_formula_wrapped(te, c("factor", "as.factor"))] <- "factor"
    cl[names(cl) %in% in_formula_wrapped(te, c("mo", "strata"))] <- "strata"
    cl[names(cl) %in% in_formula_wrapped(te, c("numeric", "as.numeric"))] <- "numeric"
    cl[names(cl) %in% in_formula_wrapped(te, c("logical", "as.logical"))] <- "logical"

    # in-formula: fixest::i()
    fi <- NULL
    idx <- grepl("^i\\(.*\\)$", te)
    if (sum(idx) > 0) {
        arg1 <- lapply(te[idx], function(x) hush(as.character(str2lang(x)[[2]])))
        arg2 <- lapply(te[idx], function(x) hush(as.character(str2lang(x)[[3]])))
        arg1 <- unlist(arg1, recursive = TRUE)
        arg2 <- unlist(arg2, recursive = TRUE)
        arg2 <- gsub("^i\\.", "", arg2[grepl("^i\\.", arg2)])
        fi <- unique(c(arg1, arg2))
    }
    for (f in fi) {
        cl[f] <- "cluster"
    }

    # random effects groups
    re <- hush(insight::find_random(model, flatten = TRUE))
    cl[names(cl) %in% re] <- "cluster"

    # cluster variables reported by insight (e.g., fixest fixed effects via `|`)
    if (!is.null(variables_list[["cluster"]])) {
        cl[names(cl) %in% variables_list[["cluster"]]] <- "cluster"
    }

    return(cl)
}


check_variable_class <- function(newdata, variable = NULL, compare = NULL) {
    if (inherits(newdata, "marginaleffects_internal")) {
        cl <- newdata@variable_class
    } else if ("marginaleffects_variable_class" %in% names(attributes(newdata))) {
        cl <- attributes(newdata)$marginaleffects_variable_class
    } else if (isTRUE(checkmate::check_character(newdata))) {
        cl <- newdata
    } else {
        cl <- character()
    }

    if (is.null(compare) && is.null(variable)) {
        out <- cl
    } else if (is.null(compare)) {
        # Handle vector of variables
        out <- cl[variable]
        out[!names(out) %in% names(cl)] <- NA
    } else if (is.null(variable)) {
        if (isTRUE(compare == "categorical")) {
            out <- cl[
                cl %in%
                    c("factor", "character", "logical", "strata", "cluster", "binary")
            ]
        } else {
            out <- cl[cl %in% compare]
        }
    } else {
        # Handle vector of variables: use any() to check if ANY variable matches
        vars_in_cl <- variable %in% names(cl)
        if (any(vars_in_cl)) {
            if (isTRUE(compare == "categorical")) {
                out <- any(cl[variable[vars_in_cl]] %in%
                    c("factor", "character", "logical", "strata", "cluster", "binary"))
            } else {
                out <- any(cl[variable[vars_in_cl]] %in% compare)
            }
        } else {
            out <- FALSE
        }
    }

    return(out)
}


# Names of the variables wrapped by one of `funs` in formula terms, e.g.
# "factor(x, levels = c(1, 2))" -> "x". Only a bare symbol as first argument
# is recognized; anything else is left for the caller to treat as-is.
in_formula_wrapped <- function(te, funs) {
    out <- character(0)
    for (term in te) {
        e <- tryCatch(str2lang(term), error = function(e) NULL)
        if (
            is.call(e) &&
                length(e) >= 2 &&
                is.name(e[[1]]) &&
                as.character(e[[1]]) %in% funs &&
                is.name(e[[2]])
        ) {
            out <- c(out, as.character(e[[2]]))
        }
    }
    out
}


# TRUE for a `by` data frame whose merging columns are predictors (columns of
# `newdata`) or `term`, whose labels do not depend on the comparison function.
# Output labels such as `contrast` and `group` are excluded: contrast labels
# change under the avg variants, and outcome-level mappings follow the
# documented aggregation.
by_maps_predictors <- function(by, newdata_cols = character(0)) {
    if (!is.data.frame(by)) {
        return(FALSE)
    }
    keys <- setdiff(colnames(by), "by")
    label <- grepl("^contrast|^group$", keys) & !keys %in% newdata_cols
    length(keys) > 0 && !any(label) && !all(keys == "term")
}
