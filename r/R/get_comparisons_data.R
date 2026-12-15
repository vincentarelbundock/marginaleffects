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
        vclass <- mfx@variable_class[vnames]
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
        fun <- switch(as.character(mfx@variable_class[v$name]),
            logical = get_comparisons_data_logical,
            character = get_comparisons_data_character,
            factor = , strata = , cluster = , binary = get_comparisons_data_factor,
            numeric = , integer = get_comparisons_data_numeric,
            stop(sprintf("The class of the `%s` variable is not supported.", v$name), call. = FALSE)
        )
        spec <- fun(newdata, v, modeldata = modeldata, mfx = mfx, first_cross = identical(v$name, first_cross))
        source <- if (isTRUE(cross)) cross_grid_source(newdata, v$name, names(variables)) else newdata
        pieces[[v$name]] <- comparison_intervention(source, spec, v$name, cross)
    }

    combine <- function(side) {
        # A single term already has the complete grid, including its row order.
        if (length(pieces) == 1L) return(pieces[[1L]][[side]])
        parts <- lapply(pieces, `[[`, side)
        if (!isTRUE(cross)) {
            return(rbindlist(parts, fill = TRUE, ignore.attr = TRUE))
        }
        # A row can have several contrasts per variable.
        Reduce(function(x, y) merge(x, y, all = TRUE, allow.cartesian = TRUE, sort = FALSE), parts)
    }
    lo <- combine("lo")
    hi <- combine("hi")
    original <- combine("original")

    if (isTRUE(cross)) {
        # Only drop all-null combinations when every variable can be null.
        flags <- grep("^null_contrast_", names(lo), value = TRUE)
        if (length(flags) == length(variables)) {
            keep <- rowSums(lo[, ..flags]) < length(flags)
            lo <- lo[keep]
            hi <- hi[keep]
            original <- original[keep]
        }
        if (length(flags)) lo[, (flags) := NULL]
    }

    list(source = original, grids = list(lo = lo, hi = hi, original = original))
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
