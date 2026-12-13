#' @noRd

#' @noRd
#' @export
vcov.comparisons <- function(object, ...) {
    # align J and V: This might be a problematic hack, but I have not found examples yet.
    V <- components(object, "vcov_model")
    J <- components(object, "jacobian")
    aligned <- align_jacobian_vcov(J, V, object, ...)
    aligned$J %*% aligned$V %*% t(aligned$J)
}


#' @noRd
#' @export
vcov.predictions <- vcov.comparisons


#' @noRd
#' @export
vcov.hypotheses <- vcov.comparisons


#' @noRd
#' @export
vcov.slopes <- vcov.comparisons


#' @export
#' @noRd
coef.comparisons <- function(object, ...) {
    if (!is.null(object$estimate)) {
        out <- object$estimate
        if (is.null(names(out))) {
            lab <- tryCatch(get_labels(object), error = function(e) NULL)
            if (length(lab) == length(out)) {
                out <- stats::setNames(out, lab)
            }
        }
        return(out)
    } else {
        stop("The input object does not contain an 'estimate' element.")
    }
}


#' @export
#' @noRd
coef.slopes <- coef.comparisons


#' @export
#' @noRd
coef.predictions <- coef.comparisons


#' @export
#' @noRd
coef.hypotheses <- coef.comparisons


#' @export
#' @noRd
df.residual.comparisons <- function(object, ...) {
    out <- tryCatch(
        stats::df.residual(components(object, "model")),
        error = function(e) NULL
    )
    if (is.null(out)) out <- Inf
    return(out)
}


#' @export
#' @noRd
df.residual.predictions <- df.residual.comparisons


#' @export
#' @noRd
df.residual.slopes <- df.residual.comparisons


# Row-specific inference metadata (jacobian, draws) is stored in the
# `marginaleffects` attribute, which `[`, dplyr and data.table verbs copy
# unchanged. Once rows are subset or reordered, that metadata no longer
# matches the rows. finalize_estimates() stores a fingerprint of the rows, and
# components() compares it to the current rows before handing out the jacobian
# or draws, so vcov(), hypotheses() and get_draws() fail loudly. The
# fingerprint holds the identifying labels and the estimates: new labels on
# unchanged estimates are a relabelling (e.g., renaming terms), and the same
# estimates in another order are a reorder, even after the labels are dropped.
msg_rows_modified <- paste(
    "This object was subset or reordered after estimation, so its jacobian,",
    "covariance matrix, and draws no longer match its rows. To test hypotheses",
    "on a subset of estimates, use the `hypothesis`, `by`, `newdata`, or",
    "`variables` arguments in the original call instead of modifying the result."
)


set_row_keys <- function(x) {
    mfx <- attr(x, "marginaleffects", exact = TRUE)
    mfx@row_keys <- c(estimate_row_keys(x), list(estimate = x[["estimate"]]))
    attr(x, "marginaleffects") <- mfx
    x
}


check_inference_available <- function(x) {
    # objects saved by older versions may lack these slots
    mfx <- attr(x, "marginaleffects", exact = TRUE)
    if (methods::.hasSlot(mfx, "inference_unavailable") && !is.null(mfx@inference_unavailable)) {
        stop(mfx@inference_unavailable, call. = FALSE)
    }
    ref <- if (methods::.hasSlot(mfx, "row_keys")) mfx@row_keys
    if (is.null(ref)) {
        return(invisible(TRUE))
    }
    # compare shared key columns only, so that selecting columns does not error
    cur <- estimate_row_keys(x)
    cols <- intersect(names(ref$keys), names(cur$keys))
    relabelled <- !identical(cur$keys[cols], ref$keys[cols])
    est <- as.numeric(x[["estimate"]])
    est_ref <- as.numeric(ref$estimate)
    has_est <- length(est) == cur$nrow && length(est_ref) == cur$nrow
    same_est <- has_est && identical(est, est_ref)
    reordered <- has_est && !same_est && identical(sort(est, na.last = TRUE), sort(est_ref, na.last = TRUE))
    # a row whose keys are now those of another original row with the same
    # estimate may be that row, moved or copied: this is not a relabelling
    rows <- function(keys, estimate) do.call(paste, c(unname(keys), list(estimate), sep = "\r"))
    moved <- FALSE
    if (relabelled && same_est) {
        row_cur <- rows(cur$keys[cols], est)
        row_ref <- rows(ref$keys[cols], est_ref)
        moved <- any(row_cur[row_cur != row_ref] %in% row_ref)
    }
    if (cur$nrow != ref$nrow || (relabelled && !same_est) || reordered || moved) {
        stop(msg_rows_modified, call. = FALSE)
    }
    invisible(TRUE)
}
