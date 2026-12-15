source("helpers.R")
using("marginaleffects")
set.seed(1024)

# Unsupported classes fail closed instead of guessing through insight.
unsupported <- structure(list(), class = "unsupported_model_matrix")
expect_null(marginaleffects:::get_model_matrix(unsupported, data.frame(x = 1)))

mod <- lm(mpg ~ hp + factor(cyl), mtcars)
p <- avg_predictions(mod, newdata = "balanced")
M <- attr(components(p, "newdata"), "marginaleffects_model_matrix")
expect_true(is.matrix(M))

# Cached matrices discard observation labels but preserve every part used for
# prediction and analytic differentiation.
mod <- lm(mpg ~ hp + factor(cyl) + splines::ns(wt, 3), data = mtcars)
newdata <- mtcars[1:12, , drop = FALSE]
rownames(newdata) <- paste0("observation_", seq_len(nrow(newdata)))
standard <- marginaleffects:::get_model_matrix(mod, newdata)
p <- predictions(mod, newdata = newdata)
cached <- attr(components(p, "newdata"), "marginaleffects_model_matrix")
expect_identical(dim(cached), dim(standard))
expect_identical(colnames(cached), colnames(standard))
expect_identical(unname(cached), unname(standard))
expect_null(rownames(cached))

mod <- lm(mpg ~ factor(cyl), data = mtcars)
p <- predictions(mod, by = "cyl") 
M <- attr(components(p, "newdata"), "marginaleffects_model_matrix")
expect_true(is.matrix(M))

# Weighted group sums of a design (the aggregate path): one output per source
# row (grouped sums, empty outputs as zeros) and several outputs per row (a
# sparse product), with and without XtX, equal to the dense sparse product.
mod <- lm(mpg ~ hp * factor(cyl) + wt, data = mtcars)
X <- model.matrix(mod)
old_xtx <- options(marginaleffects_xtx_disable = FALSE)
M <- if (marginaleffects:::mm_xtx()) XtX::design_matrix(mod) else X
n <- nrow(X)
ref <- function(rows, cols, vals, n_out) {
    W <- Matrix::sparseMatrix(i = rows, j = cols, x = vals, dims = c(n, n_out))
    unname(as.matrix(Matrix::crossprod(W, X)))
}
one <- list(rows = 1:n, cols = c(rep(1L, 10), rep(3L, n - 10)), vals = runif(n))
many <- list(rows = c(1:n, 1:5), cols = c(rep(1:4, length.out = n), rep(2L, 5)), vals = runif(n + 5))
for (opt in c(FALSE, TRUE)) {
    options(marginaleffects_xtx_disable = opt)
    for (a in list(one, many)) {
        S <- marginaleffects:::mm_weighted_group_sums(M, 4L, a$rows, a$cols, a$vals)
        expect_equivalent(unname(as.matrix(S)), ref(a$rows, a$cols, a$vals, 4L), tolerance = 1e-10)
        expect_identical(colnames(S), colnames(X))
    }
}

# Check the actual plan and its public matrix boundary in the same session.
if (inherits(M, "xtx_matrix")) {
    options(marginaleffects_xtx_disable = FALSE)
    structured <- comparisons(mod, variables = "hp")
    expect_true(inherits(attr(structured, "marginaleffects")@jacobian, "xtx_matrix"))
    expect_true(is.matrix(components(structured, "jacobian")))
    options(marginaleffects_xtx_disable = TRUE)
    dense <- comparisons(mod, variables = "hp")
    expect_equivalent(components(structured, "jacobian"), components(dense, "jacobian"))
    expect_equivalent(structured$std.error, dense$std.error)
}
options(old_xtx)
