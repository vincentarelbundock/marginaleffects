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

# Classes other than lm and glm: any class with an analytic Jacobian spec.
requiet("MASS")
mod_nb <- suppressWarnings(MASS::glm.nb(carb ~ hp + cyl + wt, data = dat))
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_nb)))
expect_aggregate_parity(aggregate_both(avg_predictions(mod_nb, variables = "cyl")))

# A class whose predict() the XtX design does not reproduce: predict.svyglm()
# recomputes spline knots from newdata, so its predictions depend on the
# rows predicted together. The XtX probe fails and the default path is used.
requiet("survey")
set.seed(48103)
dsv <- data.frame(y = rbinom(300, 1, .5), x = rnorm(300), z = runif(300),
                  g = factor(sample(letters[1:3], 300, replace = TRUE)), w = runif(300, .5, 2))
mod_svy <- suppressWarnings(svyglm(y ~ x * g + splines::ns(z, 3),
    design = svydesign(ids = ~1, weights = ~w, data = dsv), family = quasibinomial()))
lg <- tempfile()
old <- options(marginaleffects_aggregate_log = lg)
expect_aggregate_parity(aggregate_both(avg_comparisons(mod_svy, variables = "g", newdata = dsv[1:50, ])))
options(old)
expect_true(any(grepl("fallback: XtX prediction check", readLines(lg))))
