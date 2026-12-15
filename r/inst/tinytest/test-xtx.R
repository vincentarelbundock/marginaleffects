source("helpers.R")
using("marginaleffects")

d <- transform(mtcars, cyl = factor(cyl))
fit <- lm(mpg ~ hp * cyl + wt, d)
if (!requireNamespace("XtX", quietly = TRUE)) exit_file("XtX unavailable")
if (!"design_finite" %in% getNamespaceExports("XtX")) exit_file("Older XtX")
expect_true(marginaleffects:::xtx_supported(fit))

compare_xtx <- function(expr) {
    expr <- substitute(expr)
    env <- parent.frame()
    old <- options(marginaleffects_xtx = FALSE)
    on.exit(options(old))
    dense <- eval(expr, env)
    options(marginaleffects_xtx = TRUE)
    structured <- eval(expr, env)
    expect_equivalent(as.data.frame(structured), as.data.frame(dense), tolerance = 1e-9)
    expect_equal(components(structured, "jacobian"), components(dense, "jacobian"), tolerance = 1e-9)
    expect_identical(components(structured, "jacobian_method"), components(dense, "jacobian_method"))
    structured
}

# Require real structured storage as well as parity with the dense evaluator.
p <- compare_xtx(predictions(fit))
expect_true(inherits(attr(p, "marginaleffects")@jacobian, "xtx_matrix"))
expect_true(is.matrix(components(p, "all")@jacobian))
X <- attr(components(p, "newdata"), "marginaleffects_model_matrix")
expect_true(is.matrix(X))
expect_equivalent(X, model.matrix(fit))
q <- compare_xtx(comparisons(fit, variables = "cyl"))
expect_true(inherits(attr(q, "marginaleffects")@jacobian, "xtx_matrix"))
expect_true(is.matrix(components(q, "jacobian")))
expect_equivalent(vcov(q), components(q, "jacobian") %*% vcov(fit) %*% t(components(q, "jacobian")))

g <- glm(vs ~ hp + cyl + wt, d, family = binomial())
compare_xtx(predictions(g, type = "response"))
compare_xtx(predictions(g, transform = exp))
compare_xtx(avg_predictions(g, by = "cyl", wts = "drat"))
compare_xtx(avg_comparisons(g))
compare_xtx(comparisons(g, variables = "hp", hypothesis = "b1 - b2 = 0"))
compare_xtx(slopes(g, variables = "hp"))
compare_xtx(avg_slopes(g, by = "cyl"))
compare_xtx(predictions(fit, newdata = d[1:10, ]))

transformed <- lm(mpg ~ poly(hp, 2) + cyl, d)
expect_false(marginaleffects:::xtx_supported(transformed))
aliased <- lm(mpg ~ hp + wt + copy, transform(d, copy = hp))
expect_false(marginaleffects:::xtx_supported(aliased))

# Dense and compiled sparse linear hypotheses contract unit Jacobians.
H <- cbind(first = c(1, -1, rep(0, 30)), average = rep(1 / 32, 32))
compare_xtx(predictions(g, type = "response", hypothesis = H))
compare_xtx(comparisons(fit, variables = "wt", hypothesis = H))
compare_xtx(predictions(fit, hypothesis = ~reference))
compare_xtx(predictions(fit, hypothesis = ~meandev))

# Verify alignment for permuted, omitted and repeated rows, empty outputs,
# signed weights, and group numbers above 9.
design <- XtX::design_matrix(fit, newdata = d)
for (rows in list(c(4L, 2L, 7L), c(4L, 4L, 7L))) {
    cols <- c(12L, 2L, 2L)
    vals <- c(-1, 0.5, 2)
    W <- Matrix::sparseMatrix(i = rows, j = cols, x = vals, dims = c(nrow(d), 12L))
    expected <- as.matrix(Matrix::crossprod(W, model.matrix(fit)))
    actual <- marginaleffects:::jacobian_analytic_aggregate_contract(
        design, list(n = 12L), rows, cols, vals)
    expect_equal(actual, expected)
}
