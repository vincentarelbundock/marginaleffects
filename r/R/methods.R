#' @noRd

#' @noRd
#' @export
vcov.comparisons <- function(object, ...) {
    check_inference_available(object)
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
# `marginaleffects` attribute, which `[` and dplyr verbs copy unchanged. Once
# rows are subset or reordered, that metadata no longer matches the rows, and
# vcov(), hypotheses() and get_draws() would silently combine the wrong rows.
# We do not try to keep the metadata in sync: we drop it and record why, so
# downstream inference fails loudly with a pointer to the supported workflow.
msg_rows_modified <- paste(
    "This object was subset or reordered after estimation, so its jacobian,",
    "covariance matrix, and draws no longer match its rows. To test hypotheses",
    "on a subset of estimates, use the `hypothesis`, `by`, `newdata`, or",
    "`variables` arguments in the original call instead of modifying the result."
)


invalidate_inference <- function(x, reason) {
    mfx <- attr(x, "marginaleffects", exact = TRUE)
    if (is.null(mfx)) {
        return(x)
    }
    mfx@jacobian <- NULL
    mfx@draws <- NULL
    if (methods::.hasSlot(mfx, "inference_unavailable")) {
        mfx@inference_unavailable <- reason
    }
    attr(x, "marginaleffects") <- mfx
    x
}


check_inference_available <- function(x) {
    mfx <- attr(x, "marginaleffects", exact = TRUE)
    if (is.null(mfx) || !methods::.hasSlot(mfx, "inference_unavailable")) {
        return(invisible(TRUE))
    }
    reason <- mfx@inference_unavailable
    if (!is.null(reason)) {
        stop(reason, call. = FALSE)
    }
    invisible(TRUE)
}


#' @noRd
#' @export
`[.comparisons` <- function(x, i, j, ..., drop) {
    out <- NextMethod()
    # x[j] and x[, j] select columns only; drop = TRUE can return a vector
    rows_selected <- !missing(i) && (nargs() - !missing(drop)) >= 3L
    if (!rows_selected || !inherits(out, "data.frame")) {
        return(out)
    }
    n <- nrow(x)
    ids <- stats::setNames(seq_len(n), row.names(x))
    kept <- unname(ids[i])
    if (!identical(kept, seq_len(n))) {
        out <- invalidate_inference(out, msg_rows_modified)
    }
    out
}


#' @noRd
#' @export
`[.predictions` <- `[.comparisons`


#' @noRd
#' @export
`[.slopes` <- `[.comparisons`


#' @noRd
#' @export
`[.hypotheses` <- `[.comparisons`


# dplyr::filter(), arrange(), slice() and friends subset rows via
# dplyr_row_slice() and copy attributes without going through `[`.
dplyr_row_slice_marginaleffects <- function(data, i, ...) {
    out <- NextMethod()
    kept <- seq_len(nrow(data))[i]
    if (!identical(as.integer(kept), seq_len(nrow(data)))) {
        out <- invalidate_inference(out, msg_rows_modified)
    }
    out
}


#' @exportS3Method dplyr::dplyr_row_slice
dplyr_row_slice.comparisons <- dplyr_row_slice_marginaleffects


#' @exportS3Method dplyr::dplyr_row_slice
dplyr_row_slice.predictions <- dplyr_row_slice_marginaleffects


#' @exportS3Method dplyr::dplyr_row_slice
dplyr_row_slice.slopes <- dplyr_row_slice_marginaleffects


#' @exportS3Method dplyr::dplyr_row_slice
dplyr_row_slice.hypotheses <- dplyr_row_slice_marginaleffects
