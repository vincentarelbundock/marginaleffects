# PROTOTYPE: structured (xtx) model matrices and lazy Jacobians.
#
# Enabled with options(marginaleffects_xtx = TRUE). Off by default, so the
# rest of the package is unchanged unless the option is set.
#
# 1. get_model_matrix() for exact lm/glm returns an xtx design instead of a
#    dense matrix. Its dense form is identical to model.matrix().
# 2. The analytic Jacobian keeps unit-level Jacobians lazy, as row-scaled
#    designs (d * D, or w_hi * D_hi + w_lo * D_lo), and standard errors come
#    from xtx::quadratic_diagonal(), so no n x p matrix is formed.

xtx_enabled <- function(model = NULL) {
    isTRUE(getOption("marginaleffects_xtx", FALSE)) &&
        (is.null(model) || isTRUE(class(model)[1] %in% c("lm", "glm"))) &&
        requireNamespace("xtx", quietly = TRUE)
}


is_xtx <- function(x) inherits(x, "xtx_matrix")


# A model matrix as cached by add_model_matrix_attribute(): dense or xtx.
is_model_matrix <- function(x) {
    isTRUE(checkmate::check_matrix(x)) || is_xtx(x)
}


xtx_as_matrix <- function(x) {
    if (is_xtx(x)) {
        x <- as.matrix(x)
        attributes(x) <- list(dim = dim(x), dimnames = list(NULL, colnames(x)))
    }
    x
}


# Finiteness of a design without forming it: one weighted pass.
xtx_all_finite <- function(x) {
    is.finite(sum(xtx::colSums(x)))
}


# t(w) %*% X[idx, ], with a full-length zero-padded weight so that the design
# is never subset.
xtx_weighted_columns <- function(X, idx, w) {
    wf <- numeric(nrow(X))
    wf[idx] <- w
    drop(crossprod(X, wf))
}


# t(W) %*% M for the sparse aggregation weights (rows, cols, vals), as one
# grouped column sum on the design. Each source row must map to one output.
xtx_aggregate_contract <- function(M, n_out, rows, cols, vals) {
    if (anyDuplicated(rows) > 0L) {
        return(NULL)
    }
    n <- nrow(M)
    wf <- numeric(n)
    gf <- rep.int(cols[1L], n)
    wf[rows] <- vals
    gf[rows] <- cols
    S <- xtx::colSums(wf * M, group = gf)
    out <- matrix(0, nrow = n_out, ncol = ncol(M))
    out[as.integer(rownames(S)), ] <- S
    colnames(out) <- colnames(M)
    out
}

