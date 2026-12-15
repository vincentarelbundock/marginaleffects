#' Pad newdata with factor levels and merge with original data
#'
#' `model.matrix` breaks when `newdata` includes a factor
#' variable, but not all levels are present in the data. This is bad for us
#' because we often want to get predictions with one (or few) rows, where some
#' factor levels are inevitably missing.
#' @param model Model object to check for mlogit class
#' @param newdata Data frame to pad
#' @keywords internal
#' @noRd
pad <- function(model, newdata, enabled = model_capabilities(model)$pad_factors) {
    checkmate::assert_data_frame(newdata)

    # mlogit needs the original idx column, which cannot bind to padding.
    if (!enabled) {
        return(newdata)
    }

    # store variables with missing factors
    vault <- list()
    for (v in colnames(newdata)) {
        if (is.factor(newdata[[v]])) {
            if (!all(levels(newdata[[v]]) %in% newdata[[v]])) {
                vault[[v]] <- factor(levels(newdata[[v]]), levels = levels(newdata[[v]]))
            }
        }
    }

    # Avoid expanding high-cardinality factors (e.g., mixed-effects groups).
    if (!length(vault) || sum(lengths(vault)) > 100L) return(newdata)

    # Prepend combinations to the model input only. build_interventions()
    # records which positions have no corresponding reference observation.
    levels_grid <- do.call(data.table::CJ, unname(vault))
    rows <- rep.int(1L, nrow(levels_grid))
    padding <- newdata[rows, , drop = FALSE]
    for (i in seq_along(vault)) padding[[names(vault)[i]]] <- levels_grid[[i]]
    rbindlist(list(padding, newdata))
}
