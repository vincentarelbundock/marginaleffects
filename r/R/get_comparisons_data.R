get_comparisons_data <- function(
    mfx,
    variables,
    cross,
    unconditional = FALSE) {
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
        # Logical and character variables are also classified as categorical.
        if (check_variable_class(mfx, v$name, "logical")) {
            fun <- get_comparisons_data_logical
        } else if (check_variable_class(mfx, v$name, "character")) {
            fun <- get_comparisons_data_character
        } else if (check_variable_class(mfx, v$name, "categorical")) {
            fun <- get_comparisons_data_factor
        } else if (check_variable_class(mfx, v$name, c("numeric", "integer"))) {
            fun <- get_comparisons_data_numeric
        } else {
            msg <- sprintf(
                "The class of the `%s` variable is not supported.",
                v$name
            )
            stop(msg, call. = FALSE)
        }

        spec <- fun(newdata, v, modeldata = modeldata, mfx = mfx, first_cross = identical(v$name, first_cross))
        pieces[[v$name]] <- comparison_grid_piece(newdata, v$name, spec, cross, names(variables))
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

    # Cache model matrices only when delta-method or unconditional inference
    # will reuse them for the effect Jacobian.
    if (unconditional || isTRUE(checkmate::check_matrix(mfx@vcov_model))) {
        lo <- add_model_matrix_attribute(mfx, lo)
        hi <- add_model_matrix_attribute(mfx, hi)
    }

    list(lo = lo, hi = hi, original = original)
}


# Type-specific helpers provide only the replacement column and its labels.
# Preserve the source column order so positional model adapters see the same grid.
comparison_grid_piece <- function(newdata, name, spec, cross, variables) {
    if (isTRUE(cross)) {
        # Carry the full background once. Later pieces only need the join
        # keys and their own variable, even for many-level factors.
        cols <- names(newdata)
        if (identical(name, variables[[1L]])) {
            cols <- setdiff(cols, setdiff(variables, name))
        } else {
            ids <- grep("rowid|^null_contrast_", cols, value = TRUE)
            cols <- intersect(cols, c(name, setdiff(ids, variables)))
        }
        newdata <- newdata[, ..cols]
    }
    if (!is.null(spec$scenarios)) {
        grid <- expand_scenarios(newdata, spec$scenarios, bind = FALSE)
        newdata <- grid$data
        spec <- grid$values
    }

    original <- clean_comparison_grid(newdata)
    lo <- hi <- original
    lo[[name]] <- spec$lo
    hi[[name]] <- spec$hi
    lo <- clean_comparison_grid(lo, name)
    hi <- clean_comparison_grid(hi, name)
    if (isTRUE(cross)) {
        if (!is.null(spec$contrast_null)) {
            lo[[paste0("null_contrast_", name)]] <- spec$contrast_null
        }
        label <- paste0("contrast_", name)
    } else {
        lo[["term"]] <- hi[["term"]] <- original[["term"]] <- rep.int(name, nrow(original))
        label <- "contrast"
    }
    lo[[label]] <- hi[[label]] <- original[[label]] <- spec$lab
    list(lo = lo, hi = hi, original = original)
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
