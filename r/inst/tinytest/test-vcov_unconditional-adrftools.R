source("helpers.R")
using("marginaleffects")

requiet("sandwich")

# Plug-in (HC0) influence function of an average prediction: the influence of
# the covariates, plus that of the coefficients times the gradient. It is built
# from `sandwich` because `adrftools` > 0.1.0 always applies the HC2 adjustment to
# `lm()` and `glm()` models, which `vcovUnconditional()` does not support.
influence_hc0 <- function(mod, newdata, group = rep(TRUE, nrow(newdata))) {
    X <- model.matrix(delete.response(terms(mod)), newdata)
    eta <- drop(X %*% coef(mod))
    p <- family(mod)$linkinv(eta)
    gradient <- colMeans((X * family(mod)$mu.eta(eta))[group, ])
    if_beta <- sandwich::estfun(mod) %*% sandwich::bread(mod)
    group / mean(group) * (p - mean(p[group])) + drop(if_beta %*% gradient)
}
se_hc0 <- function(x) sqrt(sum(x^2)) / length(x)

values <- c(2, 4)

mod <- lm(mpg ~ wt + hp + factor(am), mtcars)
infl <- lapply(values, function(v) influence_hc0(mod, transform(mtcars, wt = v)))
mfx <- avg_predictions(mod, variables = list(wt = values), vcov = vcovUnconditional("HC0"))
expect_equivalent(mfx$std.error, sapply(infl, se_hc0), tolerance = 1e-6)
mfx <- avg_comparisons(mod, variables = list(wt = values), vcov = vcovUnconditional("HC0"))
expect_equivalent(mfx$std.error, se_hc0(infl[[2]] - infl[[1]]), tolerance = 1e-6)

mod <- glm(vs ~ wt + hp + factor(am), binomial, mtcars)
infl <- lapply(values, function(v) influence_hc0(mod, transform(mtcars, wt = v)))
mfx <- avg_predictions(mod, variables = list(wt = values), vcov = vcovUnconditional("HC0"))
expect_equivalent(mfx$std.error, sapply(infl, se_hc0), tolerance = 1e-6)
mfx <- avg_comparisons(mod, variables = list(wt = values), vcov = vcovUnconditional("HC0"))
expect_equivalent(mfx$std.error, se_hc0(infl[[2]] - infl[[1]]), tolerance = 1e-6)

value <- 1.25
mod <- lm(Sepal.Length ~ Petal.Width * Species + Sepal.Width, iris)
newdata <- transform(iris, Petal.Width = value)
known <- sapply(levels(iris$Species), function(g) {
    se_hc0(influence_hc0(mod, newdata, group = iris$Species == g))
})
mfx <- avg_predictions(mod, variables = list(Petal.Width = value), by = "Species", vcov = vcovUnconditional("HC0"))
expect_equivalent(mfx$std.error, known[as.character(mfx$Species)], tolerance = 1e-6)

# Survey designs: `adrftools` uses the design-based variance, without HC2
if (!requiet("adrftools")) exit_file("adrftools not installed")
requiet("survey")

data("api", package = "survey")
design <- survey::svydesign(
    id = ~dnum,
    weights = ~pw,
    data = apiclus1,
    fpc = ~fpc
)
mod <- survey::svyglm(api00 ~ ell + meals + sch.wide, design = design)
values <- c(10, 30)
adrf <- adrftools::adrf(mod, "ell", range = values, n = 2)
adr <- summary(adrf(ell = values), simultaneous = FALSE, transform = FALSE)
mfx <- avg_predictions(
    mod,
    variables = list(ell = values),
    wts = "(weights)",
    vcov = vcovUnconditional("HC0")
)
expect_equivalent(mfx$estimate, adr$estimate, tolerance = 1e-6)
# adrftools 0.1.0 treats the observations of a survey design as independent
if (packageVersion("adrftools") > "0.1.0") {
    expect_equivalent(mfx$std.error, adr$std.error, tolerance = 1e-5)
}
