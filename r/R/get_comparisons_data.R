contrast_interventions <- function(mfx, spec) {
    variables <- spec$variables
    cross <- spec$cross
    newdata <- mfx@newdata
    modeldata <- mfx@modeldata

    # sometimes needed for extensions when get_data doesn't work
    if (is.null(modeldata) || nrow(modeldata) == 0) {
        modeldata <- newdata
    }

    # With `cross = TRUE`, the first categorical variable being contrasted
    # drops its reversed pairs to avoid duplicating cross-contrasts. This must
    # only apply under `cross = TRUE`, and only to a variable actually in
    # `variables`; otherwise `"all"` would silently lose contrasts depending
    # on which categorical happened to come first in the model.
    first_cross <- NULL
    if (isTRUE(cross)) {
        vnames <- vapply(variables, function(v) v$name, character(1))
        vclass <- vapply(variables, function(v) v$type, character(1))
        vnames <- vnames[!is.na(vclass) & vclass %in% c("factor", "character")]
        if (length(vnames) > 0) {
            first_cross <- vnames[1]
        }
    }

    # must use `as.data.table()` because `setDT()` does not handle columns with
    # more dimensions (e.g., "idx" in {mlogit})
    newdata <- as.data.table(newdata)
    if (!"rowid" %in% names(newdata)) {
        newdata$rowid <- seq_len(nrow(newdata))
    }

    pieces <- list()
    for (v in variables) {
        fun <- switch(v$type,
            logical = get_comparisons_data_logical,
            character = get_comparisons_data_character,
            factor = , strata = , cluster = , binary = get_comparisons_data_factor,
            numeric = get_comparisons_data_numeric,
            stop(sprintf("The class of the `%s` variable is not supported.", v$name), call. = FALSE)
        )
        values <- fun(newdata, v, modeldata = modeldata, first_cross = identical(v$name, first_cross))
        source <- if (isTRUE(cross)) cross_grid_source(newdata, v$name, names(variables)) else newdata
        pieces[[v$name]] <- comparison_intervention(source, values, v$name, cross)
    }

    if (isTRUE(cross)) {
        grids <- cross_interventions(pieces)
    } else if (length(pieces) == 1L) {
        grids <- pieces[[1L]]
    } else {
        combine <- function(side) {
            rbindlist(lapply(pieces, `[[`, side), fill = TRUE, ignore.attr = TRUE)
        }
        grids <- list(lo = combine("lo"), hi = combine("hi"), original = combine("original"))
    }
    list(source = grids$original, grids = grids)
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

    # Only drop all-null combinations when every variable can be null.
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
comparison_intervention <- function(reference, values, column, cross) {
    changes <- list(
        lo = stats::setNames("lo", column),
        hi = stats::setNames("hi", column),
        original = character()
    )
    if (isTRUE(cross)) {
        if (!is.null(values$contrast_null)) {
            changes$lo[[paste0("null_contrast_", column)]] <- "contrast_null"
        }
        label <- paste0("contrast_", column)
    } else {
        values[["term"]] <- rep.int(column, nrow(values) %||% nrow(reference))
        changes$lo[["term"]] <- changes$hi[["term"]] <- changes$original[["term"]] <- "term"
        label <- "contrast"
    }
    changes$lo[[label]] <- changes$hi[[label]] <- changes$original[[label]] <- "lab"
    grids <- intervention_grid(clean_comparison_grid(reference), changes, values)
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
