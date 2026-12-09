# Model matrix operations, with or without xtx.
#
# When a recent xtx is installed (it is in Suggests), the model matrix that
# add_model_matrix_attribute() caches for exact lm and glm models is an xtx
# design: the prepared variables, without the dense n x p matrix. Every
# operation used on cached model matrices and on the Jacobians built from
# them works on both a design and a dense matrix:
#
# * base R semantics on either: `X %*% beta`, `d * X` (row scaling),
#   `w1 * X1 + w2 * X2`, `X[rows, ]`, `crossprod(X, w)`, `crossprod(H, X)`,
#   `dim()`, `colnames()`;
# * the shims below, which call xtx when it is installed (xtx accepts dense
#   matrices too) and base R otherwise.
#
# So there is one code path. When xtx cannot build a design, it falls back
# to the dense matrix (design_matrix(fallback = TRUE)), and without xtx
# everything is dense, as before. A Jacobian built from a design stays a
# design (d * D, w_hi * D_hi + w_lo * D_lo): its standard errors come from
# mm_quadratic_diagonal(), and it is made dense only on request, by
# components(x, "jacobian").
#
# options(marginaleffects_xtx_disable = TRUE) is an internal, undocumented
# hook for tests and debugging, not a user setting: it makes every shim take
# its base R branch, so that the xtx and dense paths can be compared on the
# same model in one session.


# Is a recent enough xtx available? `as_design()` marks the version whose
# functions accept dense matrices and whose design_matrix() can fall back.
mm_xtx <- function() {
    !isTRUE(getOption("marginaleffects_xtx_disable", FALSE)) &&
        requireNamespace("xtx", quietly = TRUE) &&
        "as_design" %in% getNamespaceExports("xtx")
}


# The model matrix of `newdata` for the cache. When xtx is available, the
# xtx design of the model (any class whose design xtx can build), kept only
# if it matches the class's own get_model_matrix() on a few rows: same
# columns in the same order, same values. Otherwise, or without xtx, the
# dense get_model_matrix().
mm_build <- function(model, newdata, mfx = NULL) {
    dense <- function() get_model_matrix(model, newdata = newdata, mfx = mfx)
    if (!mm_xtx()) {
        return(dense())
    }
    D <- tryCatch(
        xtx::design_matrix(model, newdata = newdata, fallback = TRUE),
        error = function(e) NULL
    )
    if (!inherits(D, "xtx_matrix") || !identical(nrow(D), nrow(newdata))) {
        return(dense())
    }
    probe <- aggregate_probe_rows(nrow(newdata))
    rows <- if (data.table::is.data.table(newdata)) {
        newdata[probe]
    } else {
        newdata[probe, , drop = FALSE]
    }
    ref <- tryCatch(get_model_matrix(model, newdata = rows, mfx = mfx), error = function(e) NULL)
    if (
        !is.matrix(ref) || !identical(colnames(ref), colnames(D)) ||
            !isTRUE(all.equal(unname(ref), unname(mm_dense(D[probe, , drop = FALSE])),
                tolerance = 1e-12, check.attributes = FALSE))
    ) {
        return(dense())
    }
    D
}


# A cached model matrix: dense numeric, or an xtx design.
is_model_matrix <- function(x) {
    isTRUE(checkmate::check_matrix(x, mode = "numeric")) ||
        inherits(x, "xtx_matrix")
}


# The dense matrix, with only dim and column names (the Jacobian contract).
mm_dense <- function(x) {
    if (is.matrix(x)) {
        return(x)
    }
    out <- as.matrix(x)
    attributes(out) <- list(dim = dim(out), dimnames = list(NULL, colnames(out)))
    out
}


# `data` with its cached model matrix as the base matrix the dense path
# caches: model.matrix()'s matrix (its `assign` and `contrasts` attributes
# included) without row names. For components(), whose readers (other
# packages too) expect a base matrix.
mm_cache_dense <- function(data) {
    MM <- attr(data, "marginaleffects_model_matrix")
    if (is.null(MM) || is.matrix(MM)) {
        return(data)
    }
    MM <- as.matrix(MM)
    dimnames(MM) <- list(NULL, colnames(MM))
    attr(data, "marginaleffects_model_matrix") <- MM
    data
}


# Finiteness of a whole matrix. For a design, one weighted pass instead of
# forming it: a non-finite entry makes its column sum non-finite (see
# matrix_all_finite() for the one, safe, false verdict).
mm_all_finite <- function(x) {
    if (is.matrix(x)) {
        return(matrix_all_finite(x))
    }
    # (xtx::design_all_finite() bounds the entries from the stored variables,
    # with no product over the columns; older xtx: the column sums)
    if ("design_all_finite" %in% getNamespaceExports("xtx")) {
        return(xtx::design_all_finite(x))
    }
    is.finite(sum(crossprod(x, rep(1, nrow(x)))))
}


# Keep only dim and column names on a dense Jacobian; a design has none of
# the model-matrix metadata to drop.
mm_strip <- function(J, beta_names) {
    if (is.matrix(J)) {
        attributes(J) <- list(dim = dim(J), dimnames = list(NULL, beta_names))
    }
    J
}


# diag(J V J'): the delta-method variances of the rows of J. A covariance
# with missing or infinite entries (a model whose vcov() is partly NA) goes
# through base R, which propagates them to the variances; xtx refuses it.
mm_quadratic_diagonal <- function(J, V) {
    if (mm_xtx() && all(is.finite(V))) {
        return(xtx::quadratic_diagonal(J, V))
    }
    J <- mm_dense(J)
    rowSums(tcrossprod(J, V) * J)
}


# t(W) %*% M for an aggregation recorded as sparse weights (rows, cols,
# vals): row `rows[k]` of M enters output `cols[k]` with weight `vals[k]`.
# With xtx (a version with design_statistic()): when each source row feeds one
# output, one grouped sum of the weighted design; when a row feeds several,
# xtx's product of a sparse W and the design. Neither forms the dense
# matrix. Otherwise a sparse product with the dense matrix.
mm_weighted_group_sums <- function(M, n_out, rows, cols, vals) {
    cols <- as.integer(cols)
    if (mm_xtx() && "design_statistic" %in% getNamespaceExports("xtx")) {
        if (anyDuplicated(rows) == 0L) {
            n <- nrow(M)
            wf <- numeric(n)
            # integer codes: xtx then skips recoding the groups
            gf <- rep.int(cols[1L], n)
            wf[rows] <- vals
            gf[rows] <- cols
            S <- xtx::design_statistic(wf * xtx::as_design(M), "sum", by = gf)
            out <- matrix(0, nrow = n_out, ncol = ncol(M))
            out[as.integer(rownames(S)), ] <- S
            colnames(out) <- colnames(M)
            return(out)
        }
        W <- Matrix::sparseMatrix(i = rows, j = cols, x = vals, dims = c(nrow(M), n_out))
        out <- Matrix::crossprod(W, xtx::as_design(M))
        dimnames(out) <- list(NULL, colnames(M))
        return(out)
    }
    W <- Matrix::sparseMatrix(i = rows, j = cols, x = vals, dims = c(nrow(M), n_out))
    as.matrix(Matrix::crossprod(W, mm_dense(M)))
}
