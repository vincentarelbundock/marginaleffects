source("helpers.R")
using("marginaleffects")

d <- transform(mtcars, manual = am == 1)
m <- lm(mpg ~ hp + manual, d)
a <- avg_comparisons(m, variables = list(manual = "minmax"))
b <- avg_comparisons(m, variables = list(manual = c(FALSE, TRUE)))
expect_equal(a$estimate, b$estimate)
expect_equal(a$std.error, b$std.error)
expect_error(comparisons(m, variables = "hp", comparison = "lnor"), pattern = "strictly between 0 and 1")
expect_error(predictions(m, type = "bad"), pattern = "model class lm.*response")
expect_error(avg_predictions(m, wts = 1:3), pattern = "length 3.*32 rows")

# Check the inputs used by the operation, including column-wise posterior draws.
check <- marginaleffects:::check_comparison_domain
call <- function(key, w = NULL) list(fun_key = key, args = list(w = w))
for (key in c("ratio", "lift")) {
    expect_error(check(call(key), 2, 0, NULL), pattern = "nonzero denominator")
}
expect_error(check(call("lnratio"), -2, 1, NULL), pattern = "positive ratio")
expect_null(check(call("lnratio"), -2, -1, NULL))
expect_error(check(call("eyex"), 1, 2, 0), pattern = "reference prediction")
hi <- cbind(c(0.2, 1.2), c(0.1, 0.8))
lo <- hi / 2
expect_null(check(call("lnoravg"), hi, lo, NULL))
expect_error(check(call("lnoravgwts", c(0, 1)), hi, lo, NULL), pattern = "probabilities")
expect_null(check(call("lnoravgwts", c(1, 0)), hi, lo, NULL))
