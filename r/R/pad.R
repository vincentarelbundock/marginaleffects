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
pad <- function(model, newdata) {
    checkmate::assert_data_frame(newdata)

    # mlogit needs the original idx column, which cannot bind to padding.
    if (!model_capabilities(model)$pad_factors) {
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

    # create padding
    if (length(vault) > 0) {
        # HACK: Some models use a character variable with many levels (e.g.,
        # mixed-effects groups). This creates a massive padding dataset, and making
        # predictions can become very expensive.
        if (isTRUE(sum(lengths(vault)) > 100)) {
            return(newdata)
        }

        padding <- utils::head(newdata, 1)
        data.table::setDT(padding)
        for (v in names(vault)) {
            padding[[v]] <- NULL
        }
        gr <- do.call(data.table::CJ, vault)
        padding <- scenario_grid(padding, gr)
        to_keep <- colnames(newdata)
        padding <- padding[, ..to_keep]
        setcolorder(padding, to_keep)
        data.table::setDF(padding)

        # unique negative ids: duplicated ids prevent merging `newdata` columns
        # back onto the estimates (#1768)
        padding$rowid <- -seq_len(nrow(padding))

        # merge padding with original newdata
        return(rbindlist(list(padding, newdata)))
    } else {
        return(newdata)
    }
}

# Keep the same source rows for point estimates, draws and plan replay.
unpad <- function(out) {
    keep <- NULL
    if ("rowid" %in% colnames(out)) {
        idx <- out$rowid > 0
        # The caller may remove attributes by reference, even without padding.
        out <- out[idx, , drop = FALSE]
        if (!all(idx)) {
            keep <- which(idx)
        }
    }
    list(out = out, keep = keep)
}
