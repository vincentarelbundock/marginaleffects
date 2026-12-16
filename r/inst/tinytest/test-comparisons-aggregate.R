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

# Exercise the evaluator directly so a blanket fallback cannot pass parity.
obj <- attr(r$default, "marginaleffects")
plan <- marginaleffects:::compile_estimand(obj@calling_function, obj@variables, obj@cross)
plan$setup$capabilities <- marginaleffects:::model_capabilities(obj@model)
req <- list(plan = plan, by = TRUE, unconditional = FALSE, type = obj@type,
    df = Inf, vcov = TRUE, dots = list())
fast <- marginaleffects:::run_aggregate_plan(req, obj)
expect_true(!is.null(fast))
expect_equivalent(fast$mfx@jacobian, obj@jacobian, tolerance = 1e-10)
req$unconditional <- TRUE
expect_null(marginaleffects:::run_aggregate_plan(req, obj))

expect_aggregate_parity(aggregate_both(avg_comparisons(mod_lm, by = "am", wts = "drat")))
centered <- lm(mpg ~ I(hp - mean(hp)) * cyl, dat)
expect_aggregate_parity(aggregate_both(avg_comparisons(centered)))
with_offset <- lm(mpg ~ hp + cyl + offset(wt), dat)
expect_aggregate_parity(aggregate_both(avg_comparisons(with_offset)))

# Ratio averages keep a distinct row order, which must not depend on the evaluator.
used <- function(model, ...) {
    x <- avg_comparisons(model, ...)
    obj <- attr(x, "marginaleffects")
    plan <- marginaleffects:::compile_estimand(obj@calling_function, obj@variables, obj@cross)
    plan$setup$capabilities <- marginaleffects:::model_capabilities(obj@model)
    by <- list(...)[["by"]]
    req <- list(plan = plan, by = if (is.null(by)) TRUE else by, unconditional = FALSE,
        type = obj@type, df = Inf, vcov = TRUE, dots = list())
    !is.null(marginaleffects:::run_aggregate_plan(req, obj))
}
focal <- list(cyl = "pairwise", am = "reference", hp = 1)
for (cmp in c("ratio", "ratioavg", "lnratio", "lnratioavg", "lift", "difference")) {
    for (by in list(TRUE, "carb", c("gear", "am"), c("am", "gear"), "cyl")) {
        info <- paste(cmp, toString(by))
        r <- aggregate_both(avg_comparisons(mod_lm, variables = focal, comparison = cmp, by = by))
        expect_true(used(mod_lm, variables = focal, comparison = cmp, by = by), info = info)
        expect_identical(r$default$contrast, r$aggregate$contrast, info = info)
        expect_aggregate_parity(r)
    }
}
