# Issue #1803: these internal columns are overwritten during estimation, so
# grouping by a user variable with the same name gave wrong groups. `df` holds
# the degrees of freedom used for inference (#1803).
by_reserved_columns <- c(
    "predicted", "predicted_lo", "predicted_hi", "rowid_dedup",
    "marginaleffects_wts_internal", "df"
)


sanitize_by <- function(
    mfx,
    by,
    out = NULL,
    implicit = NULL,
    implicit_first = TRUE,
    prune = TRUE) {
    checkmate::assert(
        checkmate::check_flag(by),
        checkmate::check_data_frame(by, min.cols = 1, min.rows = 1),
        checkmate::check_character(by, min.len = 1),
        checkmate::check_null(by)
    )

    known <- c(
        "by",
        "group",
        "term",
        "rowid",
        "rowidcf",
        "contrast",
        colnames(mfx@newdata)
    )

    by_names <- if (is.data.frame(by)) colnames(by) else if (is.character(by)) by else character(0)
    bad <- intersect(by_names, by_reserved_columns)
    if (length(bad) > 0) {
        stop_sprintf(
            "These variable names are reserved for internal use by `marginaleffects` and cannot be used in `by`: %s. Please rename the variable.",
            toString(bad)
        )
    }

    if (isTRUE(by == "group") && "group" %in% colnames(mfx@newdata)) {
        msg <- 'The "group" variable name is forbidden to avoid conflicts with the column names of the outputs produced by the `marginaleffects` package. Please rename your variable of change the value of the `by` argument.'
        stop_sprintf(msg)
    }

    if (isTRUE(checkmate::check_flag(by))) {
        flag <- FALSE
    } else if (inherits(by, "data.frame")) {
        flag <- !all(colnames(by) %in% known) || !"by" %in% colnames(by)
    } else {
        flag <- !all(by %in% known | grepl("^contrast_", by))
    }

    if (flag) {
        bycols <- toString(setdiff(
            colnames(mfx@newdata),
            c("rowid", "rowidcf", "term", "group")
        ))
        msg <- c(
            "The `by` argument must be either:",
            "",
            sprintf(
                "1. Character vector in which each element is part of: %s",
                bycols
            ),
            "",
            sprintf(
                "2. A data frame with a `by` column of labels, and in which all other columns are elements of: %s",
                bycols
            ),
            "",
            "It can sometimes be useful to supply a data frame explicitly to the `newdata` argument in order to be able to group by different columns."
        )
        stop(insight::format_message(msg), call. = FALSE)
    }

    if (is.null(out)) return(by)
    resolve_by_columns(by, out, implicit, implicit_first, prune)
}


# Validation happens before grid expansion. Resolve implicit outcome and
# contrast labels only once the model has supplied its output columns.
resolve_by_columns <- function(by, out, implicit, implicit_first = TRUE, prune = TRUE) {
    implicit <- intersect(implicit, names(out))
    if (isTRUE(by)) return(implicit)
    if (!is.character(by)) return(by)
    cols <- if (implicit_first) c(implicit, by) else c(by, implicit)
    if (prune && !all(by %in% names(out))) {
        stop_sprintf("Cannot align the requested `by` columns: %s.", toString(setdiff(by, names(out))))
    }
    unique(cols)
}

add_by <- function(mfx, by) {
    by <- sanitize_by(mfx, by)

    if (isTRUE(checkmate::check_data_frame(by))) {
        mfx@variable_names_by <- colnames(by)
    } else if (isTRUE(checkmate::check_character(by))) {
        mfx@variable_names_by <- by
    }

    return(mfx)
}
