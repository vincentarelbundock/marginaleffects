harmonize_by_types <- function(estimates, by) {
    for (v in colnames(by)) {
        if (isTRUE(is.character(estimates[[v]])) && isTRUE(is.numeric(by[[v]]))) {
            by[[v]] <- as.character(by[[v]])
        } else if (isTRUE(is.numeric(estimates[[v]])) && isTRUE(is.character(by[[v]]))) {
            by[[v]] <- as.numeric(by[[v]])
        }
    }
    return(by)
}


# Resolve the `by` argument against a table of estimates: merge grouping
# columns which live only in `newdata`, join a `by` data frame of labels,
# warn about and drop rows a partial `by` data frame does not cover, and
# return the grouping column names. Used by record_plan_aggregation(), which
# records the aggregation stage once for point estimates, posterior draws,
# and every replay.
resolve_by_rows <- function(estimates, newdata, by, verbose = TRUE) {
    missing <- setdiff(setdiff(colnames(by), "by"), colnames(estimates))
    if (length(missing) > 0) {
        estimates <- merge_original_data(
            estimates,
            newdata,
            keys = c("rowid", "rowidcf"),
            payload = missing
        )
    }

    if (isTRUE(by)) {
        regex <- "^term$|^group$|^contrast$|^contrast_"
        bycols <- grep(regex, colnames(estimates), value = TRUE)
    } else if (isTRUE(checkmate::check_character(by))) {
        bycols <- by
    } else if (isTRUE(checkmate::check_data_frame(by))) {
        estimates <- data.table::copy(estimates)
        map_by_rows(estimates, by)
        bycols <- "by"
    }

    # The metadata merge and label update preserve input order. Only
    # dropping uncovered rows changes the positions needed for replay.
    source_id <- select_estimate_rows(labels = estimates[["by"]], verbose = verbose)
    if (!is.null(source_id)) estimates <- estimates[source_id]
    bycols <- intersect(unique(c("term", bycols)), colnames(estimates))
    list(estimates = estimates, bycols = bycols, source_id = source_id)
}


# Attach labels by reference and return the columns used to match them.
map_by_rows <- function(estimates, by) {
    keys <- setdiff(intersect(colnames(estimates), colnames(by)), "by")
    by <- check_by_mapping(harmonize_by_types(estimates, by), keys)
    estimates[by, by := by, on = keys]
    keys
}


# NULL denotes complete coverage. An empty index means no rows matched.
select_estimate_rows <- function(keep = NULL, labels = NULL, verbose = TRUE) {
    if (anyNA(labels)) {
        if (isTRUE(verbose)) {
            warning(insight::format_message(
                "The `by` data.frame does not cover all combinations of response levels and/or predictors. Some estimates will not be included in the aggregation."
            ), call. = FALSE)
        }
        mapped <- !is.na(labels)
        keep <- if (is.null(keep)) mapped else mapped & keep
    }
    if (!is.null(keep) && !isTRUE(all(keep))) which(keep)
}


# Issue #1803: an update join keeps the last matching label, so a key mapped to
# several labels silently depended on the row order of the `by` data frame.
# Exact duplicate rows are harmless and dropped; conflicting labels are an error.
check_by_mapping <- function(by, keys) {
    unavailable <- setdiff(colnames(by), c(keys, "by"))
    if (length(keys) == 0 || length(unavailable) > 0) {
        stop_sprintf(
            "Every column of the `by` data frame other than `by` must be available in the estimates, to identify the rows to group. Unavailable: %s",
            if (length(unavailable) > 0) toString(sprintf("`%s`", unavailable)) else "no grouping column was supplied"
        )
    }
    by <- unique(data.table::as.data.table(by)[, c(keys, "by"), with = FALSE])
    if (anyDuplicated(by, by = keys) > 0) {
        stop_sprintf(
            "Each combination of %s must appear at most once in the `by` data frame. The same estimates cannot be assigned to more than one `by` group.",
            toString(sprintf("`%s`", keys))
        )
    }
    by
}


# Record membership once for point estimates and replay. Substitute the key
# names and read the index by position so user columns cannot shadow either.
plan_group_rows <- function(data, keys, preserve_order = FALSE) {
    groups <- if (preserve_order) {
        eval(substitute(data[, list(list(.I)), by = B], list(B = keys)))
    } else {
        eval(substitute(data[, list(list(.I)), keyby = B], list(B = keys)))
    }
    index <- length(keys) + 1L
    rows <- groups[[index]]
    data.table::set(groups, j = index, value = NULL)
    list(rows = rows, labels = groups)
}
