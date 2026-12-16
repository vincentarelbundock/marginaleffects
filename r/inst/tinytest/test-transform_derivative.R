# Derivatives of `transform` functions, against known answers.
#
# Crosses many functions with estimates of very different sizes, instead of
# testing a few cases one by one. The same table is used in Python, in
# `python/tests/test_transform_derivative.py`.
source("helpers.R")
using("marginaleffects")

derivative <- function(f, x) {
    g <- function(x) suppressWarnings(f(x))
    marginaleffects:::differentiate_elementwise(g, x)$derivative
}

sizes <- 10^c(-30, -18, -12, -9, -8, -6, -5, -4, -2, -1, 0, 1, 2, 4)
positive <- c(sizes, 3.7 * sizes)
real <- c(-positive, 0, positive)
moderate <- real[abs(real) < 30]
unit <- c(1e-12, 1e-6, 1e-3, 0.1, 0.5, 0.9, 1 - 1e-3, 1 - 1e-6)
# Just inside and outside of the limits of a clipping function.
near <- c(1e-9, 1e-7, 1e-6, 1e-5, 1e-4, 1e-2, 0.3)
edges <- c(-near, near, 1 - near, 1 + near, -50, 4, 1e4)
clip <- function(x) pmin(pmax(x, 0), 1)
inside <- function(x) as.numeric(x > 0 & x < 1)

cases <- list(
    "identity" = list(function(x) x, function(x) 0 * x + 1, real),
    "percent" = list(function(x) 100 * x, function(x) 0 * x + 100, real),
    "tiny slope" = list(function(x) 1e-10 * x, function(x) 0 * x + 1e-10, real),
    "shift" = list(function(x) x + 1, function(x) 0 * x + 1, real),
    "large shift" = list(function(x) x + 1e8, function(x) 0 * x + 1, real),
    "huge shift" = list(function(x) x + 1e12, function(x) 0 * x + 1, real),
    "square" = list(function(x) x^2, function(x) 2 * x, real),
    "cube" = list(function(x) x^3, function(x) 3 * x^2, real),
    "exp" = list(exp, exp, moderate),
    "expm1" = list(expm1, exp, moderate),
    "expit" = list(plogis, dlogis, moderate),
    "sin" = list(sin, cos, moderate),
    "tanh" = list(tanh, function(x) 1 / cosh(x)^2, real[abs(real) < 5]),
    "log" = list(log, function(x) 1 / x, positive),
    "log10" = list(log10, function(x) 1 / (x * log(10)), positive),
    "sqrt" = list(sqrt, function(x) 0.5 / sqrt(x), positive),
    "reciprocal" = list(function(x) 1 / x, function(x) -1 / x^2, real[real != 0]),
    "logit" = list(qlogis, function(x) 1 / (x * (1 - x)), unit),
    # Below 1e-18, the estimate is numerically at the kink.
    "abs" = list(abs, sign, real[abs(real) >= 1e-18]),
    "positive part" = list(function(x) pmax(x, 0), function(x) as.numeric(x > 0), edges),
    "clip" = list(clip, inside, edges),
    "clip percent" = list(function(x) 100 * clip(x), function(x) 100 * inside(x), edges),
    "clip large" = list(function(x) 1e6 * clip(x), function(x) 1e6 * inside(x), edges),
    "constant" = list(function(x) 0 * x + 3, function(x) 0 * x, real),
    "stationary" = list(function(x) 1e8 + x^2, function(x) 0 * x, 0)
)

for (name in names(cases)) {
    f <- cases[[name]][[1]]
    x <- cases[[name]][[3]]
    truth <- cases[[name]][[2]](x)
    # One estimate must not affect the derivative of another.
    found <- list(derivative(f, x), vapply(x, function(v) derivative(f, v), numeric(1)))
    for (d in found) {
        expect_false(anyNA(d), info = name)
        expect_true(all(abs(d - truth) <= 1e-8 + 2e-3 * abs(truth)), info = name)
    }
}

# At the edge of a domain, or when the result cannot show a change.
expect_true(is.na(derivative(sqrt, 0)))
expect_true(is.na(derivative(log, 0)))
expect_true(is.na(derivative(function(x) 1 / x, 0)))
expect_true(is.na(derivative(function(x) x + 1e18, 1)))
expect_true(is.na(derivative(function(x) x + 1e30, 1)))

# The covariance of a clipped estimate just outside of the limit is zero, and
# large derivatives do not overflow.
d <- transform(mtcars, mpg = mpg - mean(mpg) - 0.01, small = mpg * 1e-10)
m <- lm(mpg ~ hp, data = d)
k <- lm(small ~ hp, data = d)
for (vcov in list(TRUE, vcovUnconditional())) {
    p <- avg_predictions(m, vcov = vcov, transform = function(x) pmax(x, 0))
    expect_equivalent(vcov(p)[1], 0)
    p <- avg_predictions(k, vcov = vcov, transform = function(x) x * 1e160)
    v <- vcov(avg_predictions(k, vcov = vcov))[1]
    expect_equivalent(vcov(p)[1] / 1e300, v * 1e20, tolerance = 1e-6)
}

# Finite one-sided slopes at domain boundaries.
expect_equal(derivative(function(x) ifelse(x < 0, NA_real_, x), 0), 1)
expect_equal(derivative(function(x) ifelse(x > 0, NA_real_, 2 * x), 0), 2)
