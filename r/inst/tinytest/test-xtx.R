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
