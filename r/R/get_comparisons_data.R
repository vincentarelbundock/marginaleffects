# Each target names a value column to substitute at each focal variable.
# Empty targets keep the observed column. A single unchanged target can
# still request counterfactual scenarios through the public grid interface.
build_interventions <- function(mfx, plan) {
    substitutions <- plan$setup$substitutions
    variables <- plan$setup$variables
    reference <- mfx@newdata
    if (!any(lengths(substitutions))) {
        if (length(variables)) reference <- counterfactual_reference(mfx, variables)
        if (!"rowid" %in% names(reference)) reference$rowid <- seq_len(nrow(reference))
        grids <- intervention_grid(pad(mfx@model, reference, plan$setup$capabilities$pad_factors), substitutions)
    } else {
        grids <- intervention_terms(reference, mfx@modeldata, variables, substitutions, plan$setup$cross)
    }
    list(reference = reference, source = grids$original %||% grids$newdata, grids = grids)
}


intervention_terms <- function(newdata, modeldata, variables, substitutions, cross) {
    # add_newdata() already assigned row ids and standardized the frame.
    # Normalize background columns once, preserving raw inputs for callbacks.
    reference <- clean_comparison_grid(newdata)
    pieces <- list()
    for (v in variables) {
        fun <- switch(v$type,
            logical = get_comparisons_data_logical,
            character = get_comparisons_data_character,
            factor = , strata = , cluster = , binary = get_comparisons_data_factor,
            numeric = get_comparisons_data_numeric,
            stop(sprintf("The class of the `%s` variable is not supported.", v$name), call. = FALSE)
        )
        values <- fun(newdata, v, modeldata = modeldata)
        source <- if (isTRUE(cross)) cross_grid_source(reference, v$name, names(variables)) else reference
        pieces[[v$name]] <- comparison_intervention(source, values, v$name, cross, substitutions)
    }

    if (isTRUE(cross)) return(cross_interventions(pieces))
    if (length(pieces) == 1L) return(pieces[[1L]])
    lapply(stats::setNames(nm = names(substitutions)), function(side) {
        rbindlist(lapply(pieces, `[[`, side), fill = TRUE, ignore.attr = TRUE)
    })
}


# Only the focal values differ across sides. Use their columns to carry
# source row indices through one Cartesian expansion, preserving join order.
cross_interventions <- function(pieces) {
    variables <- names(pieces)
    indexed <- Map(function(piece, variable) {
        grid <- piece$lo
        grid[[variable]] <- seq_len(nrow(grid))
        grid
    }, pieces, variables)
    rows <- Reduce(function(x, y) {
        merge(x, y, all = TRUE, allow.cartesian = TRUE, sort = FALSE)
    }, indexed)

    # Keep both directions of "all". Only drop combinations where every
    # variable is unchanged.
    flags <- grep("^null_contrast_", names(rows), value = TRUE)
    if (length(flags) == length(variables)) {
        keep <- rowSums(rows[, ..flags]) < length(flags)
        rows <- rows[keep]
    }
    if (length(flags)) rows[, (flags) := NULL]

    gather <- function(side) {
        grid <- rows
        for (v in variables) grid[[v]] <- pieces[[v]][[side]][[v]][rows[[v]]]
        grid
    }
    list(lo = gather("lo"), hi = gather("hi"), original = gather("original"))
}


# Comparison labels belong to the scenario, including on the observed side.
comparison_intervention <- function(reference, values, column, cross, substitutions) {
    if (isTRUE(cross)) {
        labels <- stats::setNames("lab", paste0("contrast_", column))
    } else {
        values[["term"]] <- rep.int(column, nrow(values) %||% nrow(reference))
        labels <- c(term = "term", contrast = "lab")
    }
    changes <- lapply(substitutions, function(value) {
        if (!length(value)) return(labels)
        c(stats::setNames(value, column), labels)
    })
    if (isTRUE(cross) && !is.null(values$contrast_null)) {
        changes$lo[[paste0("null_contrast_", column)]] <- "contrast_null"
    }
    grids <- intervention_grid(reference, changes, values)
    grids$lo <- clean_comparison_grid(grids$lo, column)
    grids$hi <- clean_comparison_grid(grids$hi, column)
    grids
}


# Carry the full background once. Later pieces only need the join keys and
# their own variable, even for many-level factors.
cross_grid_source <- function(newdata, name, variables) {
    cols <- names(newdata)
    if (identical(name, variables[[1L]])) {
        cols <- setdiff(cols, setdiff(variables, name))
    } else {
        ids <- grep("rowid|^null_contrast_", cols, value = TRUE)
        cols <- intersect(cols, c(name, setdiff(ids, variables)))
    }
    newdata[, ..cols]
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
    }
    x
}
