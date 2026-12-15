sanity_reserved <- function(mfx) {
    if ("rowid" %in% mfx@variable_names_predictors) {
        stop_sprintf(
            "The predictor `rowid` is reserved for row identifiers. Rename the predictor and refit the model."
        )
    }
    if ("marginaleffects_wts_internal" %in% mfx@variable_names_predictors) {
        stop_sprintf(
            "The predictor `marginaleffects_wts_internal` is reserved for averaging weights. Rename the predictor and refit the model."
        )
    }

    modeldata <- mfx@modeldata
    # reserved keywords
    # Issue #697: we used to allow "group", as long as it wasn't in
    # `variables`, but this created problems with automatic `by=TRUE`. Perhaps
    # I could loosen this, but there are many interactions, and the lazy way is
    # just to forbid entirely.
    # NOTE: if no modeldata is available, we use `newdata`, but that often has a
    # `rowid` column. This used to break the extensions.Rmd vignette.
    reserved <- c(
        "group",
        "term",
        "contrast",
        "estimate",
        "std.error",
        "statistic",
        "conf.low",
        "conf.high",
        "p.value",
        "p.value.nonsup",
        "p.value.noninf",
        "by"
    )
    bad <- unique(intersect(names(modeldata), reserved))
    if (length(bad) > 0) {
        msg <- c(
            "These variable names are forbidden (i.e., should not appear as columns in the dataset) to avoid conflicts with the outputs of `marginaleffects`:",
            toString(dQuote(bad, NULL)),
            "Please rename your variables before fitting the model."
        )
        stop_sprintf(msg)
    }
    return(invisible(NULL))
}
