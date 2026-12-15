source("helpers.R")
using("marginaleffects")

# #1806: the maximum is still a summary when a bootstrap sample has just
# two distinct values and the min and max happen to be observed levels.
set.seed(1)
d <- data.frame(x = c(rep(c(10, 20), 20), 30), z = rnorm(41))
d$y <- d$x / 10 + d$z + rnorm(41)
m <- lm(y ~ x + z, d)
if (requireNamespace("boot", quietly = TRUE)) {
    set.seed(1)
    b <- inferences(avg_predictions(m, variables = list(x = "minmax")), method = "boot", R = 20)
    expect_equal(nrow(b), 2L)
    expect_true(all(is.finite(b$conf.low)))
}

aligned <- function(a, b) {
    marginaleffects:::same_row_keys(
        marginaleffects:::estimate_row_keys(a),
        marginaleffects:::estimate_row_keys(b))
}
fit <- function(x) lm(y ~ x, data.frame(x = x, y = seq_along(x)))
a <- fit(c(1, 1, 1, 2, 3, 4, 5, 6, 7))
b <- fit(c(1, 2, 3, 4, 6, 7, 8, 8, 8))
# 1, 1, 3, 5, 7 and 1, 3, 6, 8, 8 each give four distinct predictions.
# The second row is the median in only one fit.
for (spec in list("x", list(x = "fivenum"), list(x = fivenum))) {
    pa <- avg_predictions(a, variables = spec)
    pb <- avg_predictions(b, variables = spec)
    expect_equal(nrow(pa), 4L)
    expect_equal(nrow(pb), 4L)
    expect_false(aligned(pa, pb))
}
grid <- function(m, fun) avg_predictions(m, newdata = datagrid(x = fun), by = "x")
expect_false(aligned(grid(a, fivenum), grid(b, fivenum)))
expect_true(aligned(grid(a, range), grid(b, range)))

# Observed levels and fixed numeric values must match exactly.
a <- fit(rep(1:3, 3))
b <- fit(rep(2:4, 3))
expect_false(aligned(avg_predictions(a, variables = "x"), avg_predictions(b, variables = "x")))
expect_false(aligned(grid(a, unique), grid(b, unique)))
expect_false(aligned(grid(a, 1:2), grid(b, 2:3)))
expect_true(aligned(grid(a, 1:3), grid(b, 1:3)))

# Force exact ties across different design rows regardless of BLAS rounding.
a$coefficients["x"] <- 0
for (spec in list("x", list(x = "threenum"))) {
    p <- avg_predictions(a, variables = spec)
    expect_error(vcov(p[c(1, 1, 3), ]), pattern = "subset or reordered")
    expect_equal(dim(vcov(p)), c(3L, 3L))
}

# Shifting only the second or third row leaves the median unchanged.
m <- lm(mpg ~ factor(cyl), mtcars)
p <- predictions(m, newdata = mtcars[c(5, 7, 12), ],
    transform = function(x) {
        x[1] <- x[1] - median(x)
        x
    })
expect_error(vcov(p), pattern = "elementwise")

# Equal maxima in different strata are separate summary positions.
grouped <- function(x) {
    d <- data.frame(x = x, g = rep(1:2, each = 3), y = c(1, 4, 2, 7, 3, 5))
    m <- lm(y ~ x + g, d)
    avg_predictions(m, newdata = datagrid(by = "g", x = range), by = c("g", "x"))
}
expect_true(aligned(grouped(c(1, 2, 4, 2, 3, 4)), grouped(c(1, 2, 4, 2, 3, 5))))
