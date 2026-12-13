get_comparisons_data_factor <- function(
    model,
    newdata,
    variable,
    cross,
    first_cross,
    modeldata,
    mfx,
    ...) {
    if (is.factor(newdata[[variable$name]])) {
        levs <- levels(newdata[[variable$name]])
        convert_to_factor <- TRUE
    } else if (check_variable_class(mfx, variable$name, "binary")) {
        levs <- variable$value
        convert_to_factor <- FALSE
    } else {
        if (isTRUE(getOption("marginaleffects_safe", default = TRUE))) {
            msg <- "The `%s` variable is treated as a categorical (factor) variable, but the original data is of class %s. It is safer and faster to convert such variables to factor before fitting the model and calling a `marginaleffects` function."
            msg <- sprintf(msg, variable$name, class(newdata[[variable$name]])[1])
            warn_once(msg, "marginaleffects_warning_factor_on_the_fly_conversion")
        }
        if (is.factor(modeldata[[variable$name]])) {
            levs <- levels(modeldata[[variable$name]])
            convert_to_factor <- TRUE
        } else {
            levs <- sort(unique(modeldata[[variable$name]]))
            convert_to_factor <- FALSE
        }
    }

    numeric_pair <- if (convert_to_factor) {
        function(v) {
            flevs <- levels(newdata[[variable$name]])
            data.table::data.table(
                lo = factor(as.character(v[1]), levels = flevs),
                hi = factor(as.character(v[2]), levels = flevs)
            )
        }
    } else {
        function(v) data.table::data.table(lo = v[1], hi = v[2])
    }

    contrast_categories(
        variable = variable,
        levs = levs,
        newdata = newdata,
        modeldata = modeldata,
        first_cross = first_cross,
        as_factor = convert_to_factor,
        numeric_pair = numeric_pair
    )
}


# Shared by the character and factor paths: build the lo/hi grid for a
# categorical contrast and assemble the output list.
# `numeric_pair` builds the lo/hi data.table when `variable$value` is a
# numeric vector of length 2; `as_factor` controls whether the contrasted
# column is returned as a factor with levels `levs`.
contrast_categories <- function(
    variable,
    levs,
    newdata,
    modeldata,
    first_cross,
    as_factor,
    numeric_pair) {
    shortcuts <- c(
        "reference",
        "revreference",
        "pairwise",
        "revpairwise",
        "sequential",
        "revsequential",
        "all",
        "minmax"
    )
    value <- variable$value

    if (isTRUE(checkmate::check_choice(value, shortcuts))) {
        levs_idx <- contrast_categories_shortcuts(levs, variable)
    } else if (
        isTRUE(checkmate::check_function(value)) ||
            isTRUE(checkmate::check_data_frame(value))
    ) {
        return(contrast_categories_custom(variable, newdata))
    } else if (isTRUE(checkmate::check_atomic_vector(value, len = 2))) {
        if (is.character(value)) {
            tmp <- modeldata[[variable$name]]
            if (!all(value %in% as.character(tmp))) {
                msg <- "Some of the values supplied to the `variables` argument were not found in the dataset."
                stop_sprintf(msg)
            }
            idx <- match(value, as.character(tmp))
            levs_idx <- data.table::data.table(lo = tmp[idx[1]], hi = tmp[idx[[2]]])
        } else if (is.numeric(value)) {
            levs_idx <- numeric_pair(value)
        } else {
            levs_idx <- data.table::data.table(lo = value[1], hi = value[2])
        }
    }

    tmp <- contrast_categories_processing(
        first_cross,
        levs_idx,
        levs,
        variable,
        newdata
    )
    lo <- tmp[[1]]
    hi <- tmp[[2]]
    original <- tmp[[3]]

    if (isTRUE(as_factor)) {
        lo[[variable$name]] <- factor(lo[["marginaleffects_contrast_lo"]], levels = levs)
        hi[[variable$name]] <- factor(hi[["marginaleffects_contrast_hi"]], levels = levs)
    } else {
        lo[[variable$name]] <- lo[["marginaleffects_contrast_lo"]]
        hi[[variable$name]] <- hi[["marginaleffects_contrast_hi"]]
    }

    contrast_label <- hi$marginaleffects_contrast_label
    contrast_null <- hi$marginaleffects_contrast_hi == hi$marginaleffects_contrast_lo

    keep <- !grepl("^marginaleffects_contrast", colnames(lo))
    lo <- lo[, keep, with = FALSE]
    hi <- hi[, keep, with = FALSE]

    list(
        rowid = original$rowid,
        lo = lo,
        hi = hi,
        original = original,
        ter = rep(variable$name, nrow(lo)), # lo can be different dimension than newdata
        lab = contrast_label,
        contrast_null = contrast_null
    )
}


contrast_categories_shortcuts <- function(levs, variable) {
    # index contrast orders based on variable$value
    if (isTRUE(variable$value %in% c("reference", "revreference"))) {
        levs_idx <- data.table::data.table(
            lo = levs[1],
            hi = levs[2:length(levs)]
        )
    } else if (isTRUE(variable$value %in% c("pairwise", "revpairwise"))) {
        nlev <- length(levs)
        if (nlev < 2L) {
            levs_idx <- data.table::data.table(lo = levs[FALSE], hi = levs[FALSE])
        } else {
            n_remaining <- seq.int(nlev - 1L, 1L)
            lo_idx <- rep.int(seq_len(nlev - 1L), n_remaining)
            hi_idx <- sequence(n_remaining, from = seq.int(2L, nlev))
            levs_idx <- data.table::data.table(
                lo = levs[lo_idx],
                hi = levs[hi_idx]
            )
        }
    } else if (isTRUE(variable$value %in% c("sequential", "revsequential"))) {
        levs_idx <- data.table::data.table(
            lo = levs[1:(length(levs) - 1)],
            hi = levs[2:length(levs)]
        )
    } else if (isTRUE(variable$value == "all")) {
        levs_idx <- CJ(lo = levs, hi = levs, sorted = FALSE)
    } else if (isTRUE(variable$value == "minmax")) {
        levs_idx <- data.table::data.table(lo = levs[1], hi = levs[length(levs)])
    }

    if (
        isTRUE(
            variable$value %in% c("revreference", "revpairwise", "revsequential")
        )
    ) {
        levs_idx <- levs_idx[, .(lo = hi, hi = lo)]
    }

    return(levs_idx)
}


contrast_categories_processing <- function(
    first_cross,
    levs_idx,
    levs,
    variable,
    newdata) {
    # internal option applied to the first of several contrasts when
    # cross=TRUE to avoid duplication. when only the first contrast
    # flips, we get a negative sign, but if first increases and second
    # decreases, we get different total effects.
    if (isTRUE(first_cross)) {
        idx <- match(levs_idx$hi, levs) >= match(levs_idx$lo, levs)
        if (sum(idx) > 0) {
            levs_idx <- levs_idx[idx, , drop = FALSE]
        }
    }

    levs_idx$isNULL <- levs_idx$hi == levs_idx$lo
    levs_idx$label <- suppressWarnings(tryCatch(
        sprintf(variable$label, levs_idx$hi, levs_idx$lo),
        error = function(e) variable$label
    ))
    levs_idx <- stats::setNames(
        levs_idx,
        paste0("marginaleffects_contrast_", colnames(levs_idx))
    )
    if (
        !"marginaleffects_contrast_label" %in% colnames(levs_idx) ||
            all(levs_idx$marginaleffects_contrast_label == "custom")
    ) {
        levs_idx[
            ,
            "marginaleffects_contrast_label" := paste0(
                marginaleffects_contrast_hi,
                ", ",
                marginaleffects_contrast_lo
            )
        ]
    }
    # Issue #1803: labels are grouping keys downstream, so distinct contrasts
    # must not share a label (e.g., levels "a - b" & "c" vs. "a" & "b - c").
    if (identical(variable$label, "custom") || grepl("%s", variable$label, fixed = TRUE)) {
        pair <- paste(
            match(levs_idx$marginaleffects_contrast_hi, levs),
            match(levs_idx$marginaleffects_contrast_lo, levs)
        )
        n_pairs <- tapply(pair, levs_idx$marginaleffects_contrast_label, function(p) length(unique(p)))
        if (any(n_pairs > 1)) {
            msg <- sprintf(
                "Distinct contrasts share the same label: %s. Please rename the levels of `%s` so that they do not contain the contrast separator.",
                toString(names(n_pairs)[n_pairs > 1]),
                variable$name
            )
            stop_sprintf(msg)
        }
    }

    lo <- hi <- cjdt(list(newdata, levs_idx))
    original <- data.table::rbindlist(rep(list(newdata), nrow(levs_idx)))
    return(list(lo, hi, original))
}


contrast_categories_custom <- function(variable, newdata) {
    original <- newdata
    if (!"rowid" %in% colnames(original)) {
        original$rowid <- seq_len(nrow(original))
    }
    hi <- lo <- original
    if (isTRUE(checkmate::check_function(variable$value))) {
        variables_df <- variable$value(newdata[[variable$name]])
    } else if (isTRUE(checkmate::check_data_frame(variable$value))) {
        variables_df <- variable$value
    }
    checkmate::assert_data_frame(variables_df, nrows = nrow(original))
    tmp <- resolve_lo_hi(variables_df, variable$name)
    lo[[variable$name]] <- tmp$lo
    hi[[variable$name]] <- tmp$hi
    out <- list(
        rowid = original$rowid,
        lo = lo,
        hi = hi,
        original = original,
        ter = rep(variable$name, nrow(lo)), # lo can be different dimension than newdata
        lab = "custom",
        contrast_null = rep(FALSE, nrow(lo))
    )
    return(out)
}


# Resolve the low/high columns of a user-supplied contrast data frame by
# name (`lo`/`hi`, `low`/`high`), falling back to position. Shared by the
# numeric and categorical paths so both honour the documented names.
resolve_lo_hi <- function(df, name) {
    if (all(c("lo", "hi") %in% colnames(df))) {
        list(lo = df[["lo"]], hi = df[["hi"]])
    } else if (all(c("low", "high") %in% colnames(df))) {
        list(lo = df[["low"]], hi = df[["high"]])
    } else if (ncol(df) >= 2) {
        list(lo = df[[1]], hi = df[[2]])
    } else {
        stop_sprintf(
            "The data frame supplied for `%s` in the `variables` argument must have two columns (`lo` and `hi`).",
            name
        )
    }
}
