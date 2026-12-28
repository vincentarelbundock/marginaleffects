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

# Transformed terms match the dense path. Terms which depend on the whole
# grid fail the row probe and are not structured.
transformed <- lm(mpg ~ poly(hp, 2) * cyl + log(wt) + I(drat^2) + factor(gear), d)
p <- compare_xtx(predictions(transformed))
expect_true(inherits(attr(p, "marginaleffects")@jacobian, "xtx_matrix"))
compare_xtx(avg_comparisons(transformed))
compare_xtx(avg_slopes(transformed, variables = "hp", by = "cyl"))
centered <- lm(mpg ~ I(hp - mean(hp)) + cyl, d)
p <- compare_xtx(predictions(centered, newdata = d[1:25, ]))
expect_true(is.matrix(attr(p, "marginaleffects")@jacobian))
compare_xtx(avg_comparisons(centered))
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

# Average comparisons must use the structured design: the dense adapter only
# builds the small probe which validates it, never a matrix for all the data.
set.seed(48103)
n <- 300
big <- data.frame(
    x = rnorm(n), value = rnorm(n), trt = rbinom(n, 1, 0.5), lgl = rnorm(n) > 0,
    chr = sample(c("a", "b", "c"), n, TRUE), w = runif(n, 1, 2),
    ord = factor(sample(1:3, n, TRUE), ordered = TRUE),
    fac = factor(sample(letters[1:4], n, TRUE)))
big$y <- rbinom(n, 1, plogis(big$x / 2 + big$trt / 3))
mod <- glm(y ~ trt * fac + x + value + lgl + chr + ord, data = big, family = binomial())

dense_rows <- function(expr) {
    old <- options(marginaleffects_xtx = TRUE)
    rows <- new.env()
    rows$n <- integer()
    options(marginaleffects_test_rows = rows)
    ns <- asNamespace("marginaleffects")
    suppressMessages(trace("get_model_matrix", where = ns, print = FALSE, tracer = quote({
        rows <- getOption("marginaleffects_test_rows")
        rows$n <- c(rows$n, nrow(newdata))
    })))
    on.exit({
        suppressMessages(untrace("get_model_matrix", where = ns))
        options(marginaleffects_test_rows = NULL)
        options(old)
    })
    force(expr)
    rows$n
}
for (rows in list(
    dense_rows(avg_comparisons(mod)),
    dense_rows(avg_comparisons(mod, variables = "trt", by = "fac")),
    dense_rows(avg_slopes(mod, variables = "x")))) {
    expect_true(length(rows) > 0)
    expect_true(all(rows <= 20))
}

# Every predictor type, including a predictor named `value`, grouped
# contractions, weights, ratios and subsets.
compare_xtx(avg_comparisons(mod))
compare_xtx(avg_comparisons(mod, variables = "value"))
compare_xtx(avg_comparisons(mod, variables = list(fac = "pairwise", ord = "sequential")))
compare_xtx(avg_comparisons(mod, variables = "trt", by = "fac", wts = "w"))
compare_xtx(avg_comparisons(mod, variables = "trt", by = "chr", comparison = "lnratioavg"))
compare_xtx(avg_slopes(mod, by = "fac"))
compare_xtx(avg_comparisons(mod, variables = "trt", newdata = subset(big, fac %in% c("a", "b")), by = "fac"))

# Simulation replays existing predictions with their structured design: all
# draws still use one matrix product, and match the dense draws. Comparisons
# rebuild their two grids for the replay, with ordinary matrices.
replay_designs <- function(expr) {
    ns <- asNamespace("marginaleffects")
    seen <- new.env()
    seen$structured <- seen$batched <- logical()
    options(marginaleffects_test_seen = seen)
    suppressMessages(trace("simulation_replay_linear", where = ns, print = FALSE,
        tracer = quote({
            seen <- getOption("marginaleffects_test_seen")
            X <- attr(plan_grids(replay$plan)[[1L]], "marginaleffects_model_matrix")
            seen$structured <- c(seen$structured, inherits(X, "xtx_matrix"))
        }),
        exit = quote(seen$batched <- c(seen$batched, !is.null(returnValue())))))
    on.exit({
        suppressMessages(untrace("simulation_replay_linear", where = ns))
        options(marginaleffects_test_seen = NULL)
    })
    force(expr)
    seen
}
simulate_draws <- function(fun, structured) {
    old <- options(marginaleffects_xtx = structured)
    on.exit(options(old))
    set.seed(1024)
    inferences(fun(), method = "simulation", R = 20)
}
for (fun in list(
    function() predictions(fit),
    function() predictions(g, type = "response"),
    function() avg_predictions(g, by = "cyl", type = "response"))) {
    dense <- simulate_draws(fun, FALSE)
    seen <- replay_designs(structured <- simulate_draws(fun, TRUE))
    expect_true(length(seen$structured) > 0 && all(seen$structured))
    expect_true(all(seen$batched))
    expect_equivalent(as.data.frame(structured), as.data.frame(dense), tolerance = 1e-9)
    expect_equivalent(components(structured, "draws"), components(dense, "draws"), tolerance = 1e-9)
}
