# Each target names a value column to substitute at each focal variable.
# Empty targets keep the observed column. A single unchanged target can
# still request counterfactual scenarios through the public grid interface.
build_interventions <- function(mfx, plan) {
    substitutions <- plan$setup$substitutions
    variables <- plan$setup$variables
    reference <- mfx@newdata
    if (!any(lengths(substitutions))) {
        if (length(variables)) reference <- counterfactual_reference(mfx, variables)
        padded <- pad(mfx@model, reference, plan$setup$capabilities$pad_factors)
        extra <- nrow(padded) - nrow(reference)
        evaluation <- intervention_grid(padded, substitutions)
        if (extra) evaluation$rows <- c(rep.int(NA_integer_, extra), seq_len(nrow(reference)))
    } else {
        evaluation <- intervention_terms(reference, mfx@modeldata, variables, substitutions, plan$setup$cross)
    }
    evaluation$reference <- reference
    evaluation
}


# Identify observations before overwriting focal variables (#1803).
# datagrid() expands all supplied values jointly and preserves nested ids.
counterfactual_reference <- function(mfx, variables) {
    newdata <- mfx@newdata
    col <- modeldata_rowid_col(mfx@modeldata)
    if (length(col) == 1 && !col %in% names(newdata)) {
        ids <- modeldata_row_index(
            newdata,
            mfx@modeldata,
            overwritten = mfx@variable_names_datagrid,
            model = mfx@model)
        if (!is.null(ids)) newdata[[col]] <- ids
    }
    counterfactual_grid(mfx, variables, newdata)
}


counterfactual_grid <- function(mfx, variables, newdata) {
    args <- list(
        model = mfx@model,
        newdata = newdata,
        grid_type = "counterfactual",
        marginaleffects_internal = mfx
    )
    for (v in variables) args[[v$name]] <- v$value
    do.call("datagrid", args)
}



intervention_values <- function(newdata, modeldata, variables) {
    lapply(variables, function(v) {
        fun <- switch(v$type,
            logical = get_comparisons_data_logical,
            character = get_comparisons_data_character,
            factor = , strata = , cluster = , binary = get_comparisons_data_factor,
            numeric = get_comparisons_data_numeric,
            stop(sprintf("The class of the `%s` variable is not supported.", v$name), call. = FALSE)
        )
        fun(newdata, v, modeldata = modeldata)
    })
}


intervention_terms <- function(newdata, modeldata, variables, substitutions, cross) {
    # Normalize background columns once, preserving raw inputs for callbacks.
    reference <- clean_comparison_grid(newdata)
    values <- intervention_values(newdata, modeldata, variables)
    if (isTRUE(cross)) return(cross_interventions(reference, values, substitutions))

    pieces <- Map(function(column, value) {
        value[["term"]] <- rep.int(column, nrow(value) %||% nrow(reference))
        labels <- c(term = "term", contrast = "lab")
        changes <- lapply(substitutions, function(side) {
            if (!length(side)) return(labels)
            c(stats::setNames(side, column), labels)
        })
        piece <- intervention_grid(reference, changes, value)
        piece$grids$lo <- clean_comparison_grid(piece$grids$lo, column)
        piece$grids$hi <- clean_comparison_grid(piece$grids$hi, column)
        piece
    }, names(values), values)
    if (length(pieces) == 1L) return(pieces[[1L]])
    grids <- lapply(stats::setNames(nm = names(substitutions)), function(side) {
        rbindlist(lapply(pieces, function(piece) piece$grids[[side]]), fill = TRUE, ignore.attr = TRUE)
    })
    rows <- lapply(pieces, function(piece) piece$rows %||% seq_len(nrow(reference)))
    list(grids = grids, rows = unlist(rows, use.names = FALSE))
}


# The first scenario varies slowest, then the observation, then the remaining
# scenarios. Cross only the indices, keeping all metadata outside user data.
cross_interventions <- function(reference, values, substitutions) {
    scenarios <- lapply(values, function(v) seq_len(nrow(v) %||% 1L))
    axes <- append(unname(scenarios), list(seq_len(nrow(reference))), after = 1L)
    index <- do.call(data.table::CJ, c(axes, list(sorted = FALSE)))
    rows <- index[[2L]]
    index[[2L]] <- NULL

    # Only omit combinations where every variable is unchanged.
    if (all(vapply(values, function(v) !is.null(v$contrast_null), logical(1)))) {
        same <- Map(function(v, i) v$contrast_null[i], values, index)
        keep <- which(!Reduce(`&`, same))
        rows <- rows[keep]
        index <- index[keep]
    }
    variables <- names(values)
    # Scenario tables are indexed by contrast. Manual and numeric changes
    # instead supply one pair of values per observation, or a constant pair.
    for (j in seq_along(values)) {
        v <- values[[j]]
        at <- if (is.data.frame(v)) index[[j]] else rows
        values[[j]] <- lapply(v, function(x) if (length(x) == 1L && length(at)) x else x[at])
    }
    if (identical(rows, seq_len(nrow(reference)))) rows <- NULL
    if (!is.null(rows)) reference <- reference[rows]
    labels <- paste0("contrast_", variables)
    for (j in seq_along(values)) reference[[labels[j]]] <- values[[j]]$lab
    # Preserve the public column order for crossed results.
    rest <- variables[-1L]
    first <- setdiff(names(reference), c(rest, labels))
    data.table::setcolorder(reference, c(first, labels[1L], as.vector(rbind(rest, labels[-1L]))))
    grids <- lapply(substitutions, function(side) {
        if (!length(side)) return(reference)
        grid <- reference
        for (v in variables) grid[[v]] <- values[[v]][[side]]
        clean_comparison_grid(grid, variables)
    })
    list(grids = grids, rows = rows)
}


clean_comparison_grid <- function(x, cols = names(x)) {
    for (col in cols) {
        # tobit1 introduces AsIs columns. plm loses pseries inheritance
        # when assigning a numeric replacement.
        if (inherits(x[[col]], c("AsIs", "pseries"))) {
            x[[col]] <- as.numeric(x[[col]])
        }
        # Strip labelled data which break rbindlist().
        cl <- class(x[[col]])
        if (length(cl) == 2 && cl[1] == "labelled") {
            class(x[[col]]) <- cl[2]
        }
        # Models record their own contrasts. Some `predict()` methods warn when
        # factors in `newdata` also carry them, at every derivative step.
        if (is.factor(x[[col]]) && !is.null(attr(x[[col]], "contrasts", exact = TRUE))) {
            value <- x[[col]]
            attr(value, "contrasts") <- NULL
            x[[col]] <- value
        }
    }
    x
}
