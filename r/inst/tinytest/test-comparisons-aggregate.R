source("helpers.R")
using("marginaleffects")

# The aggregate path must return what the default path returns.
aggregate_both <- function(expr) {
    expr <- substitute(expr)
    env <- parent.frame()
    old <- options(marginaleffects_aggregate = FALSE)
    on.exit(options(old))
    a <- eval(expr, env)
    options(marginaleffects_aggregate = TRUE)
    b <- eval(expr, env)
    list(default = a, aggregate = b)
}

expect_aggregate_parity <- function(r, tolerance = 1e-10) {
    expect_equal(colnames(r$default), colnames(r$aggregate))
    expect_equivalent(as.data.frame(r$default), as.data.frame(r$aggregate), tolerance = tolerance)
    ja <- attr(r$default, "marginaleffects")@jacobian
    jb <- attr(r$aggregate, "marginaleffects")@jacobian
    if (!is.null(ja)) {
        expect_equivalent(ja, jb, tolerance = tolerance)
    }
}

dat <- mtcars
dat$cyl <- factor(dat$cyl)
dat$am <- as.logical(dat$am)
dat$gearc <- as.character(dat$gear)
mod_glm <- suppressWarnings(glm(vs ~ hp + cyl + am + wt + gearc, data = dat, family = binomial))
mod_lm <- lm(mpg ~ hp * wt + cyl + am, data = dat)

expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm)))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_lm)))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, comparison = "ratio")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, comparison = "lnor")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, comparison = "lift")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, type = "link")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, by = "carb")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, by = c("carb", "gear"), comparison = "ratio")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, variables = list(cyl = "pairwise", hp = "sd", wt = c(2, 4)))))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, variables = "cyl")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, variables = "hp")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, wts = "drat")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, vcov = FALSE)))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_lm, vcov = "HC3")))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_lm, newdata = subset(dat, gear == 4))))
expect_aggregate_parity(aggregate_both(avg_slopes(mod_lm)))
expect_aggregate_parity(aggregate_both(avg_slopes(mod_glm, by = "carb")))

# The method label reports the analytic derivative.
r <- aggregate_both(avg_comparisons(mod_glm))
expect_equal(attr(r$aggregate, "marginaleffects")@jacobian_method, "analytic")

# Estimands outside the supported set fall back and still agree.
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, hypothesis = ~pairwise)))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_glm, variables = c("cyl", "am"), cross = TRUE)))
expect_aggregate_parity(aggregate_both(comparisons(mod_glm)))
expect_aggregate_parity(aggregate_both(avg_slopes(mod_glm, slope = "eyex")))

# The parity check stops on a mismatch.
r <- aggregate_both(avg_comparisons(mod_glm))
bad <- r$aggregate
bad$estimate[1] <- bad$estimate[1] + 1e-3
expect_error(marginaleffects:::aggregate_compare(r$default, bad), pattern = "estimate")

# Averaged counterfactual predictions.
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = "cyl")))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = c("cyl", "am"))))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = list(hp = c(90, 110)))))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = list(gearc = c("3", "5")))))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = "cyl", by = "am")))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = "cyl", by = TRUE)))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = "cyl", wts = "drat")))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = "cyl", type = "link")))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = "cyl", vcov = FALSE)))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_lm, variables = "cyl", vcov = "HC3")))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm)))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, by = c("am", "gear"))))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, by = "carb", wts = "drat")))
r <- aggregate_both(avg_predictions(mod_glm, variables = "cyl"))
expect_equal(attr(r$aggregate, "marginaleffects")@jacobian_method, "analytic")

# Outside the supported set: fall back and agree.
expect_aggregate_parity(aggregate_both(avg_predictions(mod_glm, variables = "cyl", hypothesis = ~pairwise)))
expect_aggregate_parity(aggregate_both(predictions(mod_glm, variables = "cyl")))
# `by` columns the default path's counterfactual grid drops: the same error.
old <- options(marginaleffects_aggregate = TRUE)
expect_error(avg_predictions(mod_glm, variables = "cyl", by = c("cyl", "carb")), pattern = "by")
options(old)
