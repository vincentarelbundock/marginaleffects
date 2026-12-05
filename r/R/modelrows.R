# Map rows of an evaluation data frame `x` (`newdata`, a counterfactual grid,
# or the source rows of a comparison) to rows of the model data. Used by
# `vcov = "unconditional"` and `inferences(method = "fwb")`.
#
# `candidates` is a list of proposed maps, tried in order. Each is a list with
# `rows`, one model-data row per row of `x`, and `cols`, the columns whose
# values must agree between `x` and those rows. A candidate is trusted only
# after this check, because identifiers such as `rowid` restart at 1 in any
# `newdata`, and a recorded map may be stale. A candidate with no columns to
# check is never trusted.
#
# When no candidate passes, rows are matched on the values of `cols`, the
# `cols` of the fallback. `duplicates` says what to do with identical rows of
# the model data:
#   * "pair": the k-th copy in `x` is paired with the k-th copy in the model
#     data. Identical rows are interchangeable, but each keeps its own row.
#   * "unique": give up, because identical rows are not interchangeable.
#
# Values are compared exactly: a row shifted by a small step is another row.
# Returns an integer vector of model-data rows, or NULL.
match_modelrows <- function(
    x,
    modeldata,
    candidates = list(),
    cols = character(),
    duplicates = c("pair", "unique")) {
    duplicates <- match.arg(duplicates)
    if (!inherits(x, "data.frame") || !inherits(modeldata, "data.frame")) {
        return(NULL)
    }
    n <- nrow(modeldata)
    for (candidate in candidates) {
        rows <- candidate$rows
        if (is_modelrow_index(rows, nrow(x), n) &&
            modelrows_values_match(x, modeldata, rows, candidate$cols)) {
            return(as.integer(rows))
        }
    }
    match_modelrows_values(x, modeldata, cols = cols, duplicates = duplicates)
}


# One whole-number model-data row per row of `x`.
is_modelrow_index <- function(rows, nx, n) {
    is.numeric(rows) &&
        length(rows) == nx &&
        !anyNA(rows) &&
        all(rows >= 1 & rows <= n & rows == round(rows))
}


# Do the rows of `modeldata` at `rows` hold the same values as `x`, in every
# column of `cols`? Stops at the first column that differs.
modelrows_values_match <- function(x, modeldata, rows, cols) {
    cols <- intersect(cols, intersect(colnames(x), colnames(modeldata)))
    if (length(cols) == 0) {
        return(FALSE)
    }
    for (v in cols) {
        if (!same_modelrow_values(x[[v]], take_modelrows(modeldata[[v]], rows))) {
            return(FALSE)
        }
    }
    TRUE
}


take_modelrows <- function(x, i) {
    if (length(dim(x)) == 2) x[i, , drop = FALSE] else x[i]
}


# Exact comparison. Values copied from the model data are usually identical,
# which `identical()` confirms in one pass without allocating; factors with
# the same levels compare their integer codes. Otherwise, `as.vector()` drops
# classes and dimensions: factors become character, dates become numbers, and
# a `poly()` matrix compares to its plain matrix subset. Integers and doubles
# compare by value, but a number never equals a string.
same_modelrow_values <- function(a, b) {
    if (is.factor(a) && is.factor(b) && identical(levels(a), levels(b))) {
        return(identical(as.integer(a), as.integer(b)))
    }
    a <- as.vector(a)
    b <- as.vector(b)
    if (identical(a, b)) {
        return(TRUE)
    }
    if (length(a) != length(b) || !is.atomic(a) || !is.atomic(b)) {
        return(FALSE)
    }
    if (is.numeric(a) != is.numeric(b) || (!is.numeric(a) && typeof(a) != typeof(b))) {
        return(FALSE)
    }
    eq <- a == b
    # `eq` is NA where either value is NA: the two must be NA together.
    nas <- is.na(eq)
    if (!any(nas)) {
        return(all(eq))
    }
    identical(is.na(a), is.na(b)) && all(eq[!nas])
}


# Match rows on the values of `cols` with one keyed join.
match_modelrows_values <- function(x, modeldata, cols, duplicates = "pair") {
    cols <- intersect(cols, intersect(colnames(x), colnames(modeldata)))
    if (length(cols) == 0) {
        return(NULL)
    }
    keys <- sprintf("marginaleffects_key_%s", seq_along(cols))
    # A new list of the key columns: other columns are not copied.
    key_table <- function(dat) {
        out <- lapply(cols, function(v) {
            z <- dat[[v]]
            if (is.factor(z)) as.character(z) else z
        })
        if (!all(vapply(out, function(z) is.atomic(z) && is.null(dim(z)), logical(1)))) {
            stop("unsupported column")
        }
        out <- data.table::as.data.table(stats::setNames(out, keys))
        if (identical(duplicates, "pair")) {
            out[, "marginaleffects_copy" := seq_len(.N), by = keys]
        }
        out
    }
    out <- tryCatch(
        {
            tab_model <- key_table(modeldata)
            if (identical(duplicates, "unique") && anyDuplicated(tab_model, by = keys) > 0) {
                return(NULL)
            }
            tab_model[, "marginaleffects_row" := seq_len(.N)]
            tab_x <- key_table(x)
            on <- if (identical(duplicates, "pair")) c(keys, "marginaleffects_copy") else keys
            tab_model[tab_x, on = on][["marginaleffects_row"]]
        },
        error = function(e) NULL
    )
    if (is.null(out) || length(out) != nrow(x) || anyNA(out)) {
        return(NULL)
    }
    as.integer(out)
}


# Model-data rows of `x` from the map recorded when `newdata` was a `subset()`
# or `filter()` call (`mfx@newdata_modelrow`), or NULL. A row keeps its
# `rowid`, and a counterfactual grid built by `datagrid()` numbers its source
# rows with `rowidcf`, their position in the `newdata` that `add_newdata()`
# built.
modelrows_from_map <- function(map, x) {
    if (is.null(map) || !inherits(x, "data.frame")) {
        return(NULL)
    }
    if ("rowidcf" %in% colnames(x)) {
        pos <- x[["rowidcf"]]
        if (!is_modelrow_index(pos, nrow(x), length(map$index))) {
            return(NULL)
        }
        out <- map$index[pos]
    } else if ("rowid" %in% colnames(x)) {
        out <- map$index[match(x[["rowid"]], map$rowid)]
    } else {
        return(NULL)
    }
    if (anyNA(out)) {
        return(NULL)
    }
    as.integer(out)
}


# `mfx@newdata_modelrow`, or NULL for objects saved before the slot existed.
get_newdata_modelrow <- function(mfx) {
    if (!methods::.hasSlot(mfx, "newdata_modelrow")) {
        return(NULL)
    }
    mfx@newdata_modelrow
}
