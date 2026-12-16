source("helpers.R")
using("marginaleffects")

# exponentiate
acs12 <- get_dataset("acs12", "openintro")
acs12$disability <- as.numeric(acs12$disability == "yes")
mod <- glm(disability ~ gender + race + married + age, data = acs12, family = binomial)

cmp1 <- comparisons(
    mod,
    variables = "gender",
    comparison = "lnratioavg"
)
cmp2 <- comparisons(
    mod,
    variables = "gender",
    comparison = "lnratioavg",
    transform = exp
)
expect_equivalent(exp(cmp1$estimate), cmp2$estimate)
expect_equivalent(exp(cmp1$conf.low), cmp2$conf.low)
expect_equivalent(exp(cmp1$conf.high), cmp2$conf.high)

# # argument name deprecation
# # aggregate refactor makes thsi possible again
# expect_warning(tidy(cmp2, transform = exp))
# expect_warning(summary(cmp2, transform = exp))

# # aggregate refactor deprecates trasnsform_avg
# tid1 <- tidy(cmp1)
# tid2 <- tidy(cmp1, transform = exp)
# expect_equivalent(exp(tid1$estimate), tid2$estimate)
# expect_equivalent(exp(tid1$conf.low), tid2$conf.low)
# expect_equivalent(exp(tid1$conf.high), tid2$conf.high)

# issue #1115
set.seed(0)
n <- 500
trt <- rep(0:1, each = 500)
x <- rnorm(n)
y <- 2 * x + 1 + 0.5 * trt + rnorm(n, 0, 0.3)
d <- data.frame(x, trt, y)
fit <- lm(y ~ trt + x, data = d)
cmp <- avg_comparisons(
    fit,
    variables = "trt",
    comparison = "lnratioavg",
    transform = "exp"
) |>
    inferences(method = "boot", R = 100)
expect_inherits(cmp, "comparisons")

# The step of the derivative must stay in the domain of `transform`, and away
# from its poles, when the estimates are tiny.
set.seed(2)
d <- data.frame(x = seq(0, 1, length.out = 50))
d$y <- 1e-8 * (1 + d$x) + 1e-10 * rnorm(50)
m <- lm(y ~ x, data = d)
p <- avg_predictions(m)
se <- function(f) sqrt(vcov(avg_predictions(m, transform = f))[1])
expect_equal(se(log), p$std.error / p$estimate, tolerance = 1e-5)
expect_equal(se(sqrt), p$std.error / (2 * sqrt(p$estimate)), tolerance = 1e-5)
expect_equal(se(function(x) 1 / x), p$std.error / p$estimate^2, tolerance = 1e-5)
expect_equal(se(function(x) x + 1e8), p$std.error, tolerance = 1e-2)

# Unconditional covariance uses the same derivative.
for (scale in c(1, 1e-8, 1e-12)) {
    d$y <- scale * (1 + d$x + rnorm(50) / 100)
    m <- lm(y ~ x, data = d)
    for (vcov in list(TRUE, vcovUnconditional())) {
        p <- avg_predictions(m, vcov = vcov)
        q <- avg_predictions(m, vcov = vcov, transform = log)
        expect_equal(sqrt(vcov(q)[1]), p$std.error / p$estimate, tolerance = 1e-5)
    }
}
# A transform which is not elementwise keeps its full Jacobian.
m <- lm(mpg ~ hp + factor(cyl), data = mtcars)
p <- avg_predictions(m, by = "cyl", vcov = vcovUnconditional())
q <- avg_predictions(m, by = "cyl", vcov = vcovUnconditional(), transform = function(x) x - mean(x))
H <- diag(3) - 1 / 3
expect_equivalent(vcov(q), H %*% vcov(p) %*% t(H), tolerance = 1e-5)

# Derivatives in extreme cases: a large constant, a stationary point, values
# near zero or next to a pole, and the edge of a domain.
derivative <- function(f, x) marginaleffects:::differentiate_elementwise(f, x)$derivative
expect_equal(derivative(function(x) x + 1e12, c(1, 20)), c(1, 1), tolerance = 1e-4)
expect_equal(derivative(function(x) x^3, c(0, 1)), c(0, 3), tolerance = 1e-6)
expect_equal(derivative(log, c(1e-18, 1e-30)) * c(1e-18, 1e-30), c(1, 1), tolerance = 1e-6)
pole <- .Machine$double.eps^(1 / 3) / 10
expect_equal(derivative(function(x) 1 / x, pole) * pole^2, -1, tolerance = 1e-6)
expect_equal(derivative(function(x) pmin(pmax(x, 0), 1), c(-3, 0.5, 4)), c(0, 1, 0))
expect_equal(suppressWarnings(derivative(sqrt, c(0, 1))), c(NA, 0.5), tolerance = 1e-6)

# A saturated logistic prediction must not disable inference for other rows.
d <- data.frame(x = 1:10, y = 1:10 + sin(1:10))
m <- lm(y ~ x, d)
nd <- data.frame(x = c(1, 30))
p <- predictions(m, newdata = nd)
q <- predictions(m, newdata = nd, transform = plogis)
expect_equivalent(sqrt(diag(vcov(q))) / dlogis(p$estimate), p$std.error)
