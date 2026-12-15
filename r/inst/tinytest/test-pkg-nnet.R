source("helpers.R")
using("marginaleffects")

requiet("nnet")
requiet("carData")
requiet("prediction")

# Basic expectation tests
mod_simple <- nnet::multinom(factor(cyl) ~ mpg + wt,
    data = mtcars, trace = FALSE)
expect_slopes(mod_simple)
expect_predictions(mod_simple)
expect_hypotheses(mod_simple)
expect_comparisons(mod_simple)

# multinom group estimates
TitanicSurvival <- get_dataset("TitanicSurvival", "carData")
TitanicSurvival$age3 <- cut(
    TitanicSurvival$age,
    include.lowest = TRUE,
    right = FALSE,
    dig.lab = 4,
    breaks = c(0, 25, 50, 80)
)
m1 <- nnet::multinom(
    passengerClass ~ sex * age3,
    data = TitanicSurvival,
    trace = FALSE
)
mfx <- slopes(
    m1,
    type = "probs",
    variables = "sex",
    by = "age3",
    newdata = datagrid(
        age3 = c("[0,25)", "[25,50)", "[50,80]"),
        grid_type = "counterfactual"
    )
)
expect_equivalent(nrow(mfx), 9)


# multinom basic
dat <- read.csv(testing_path("stata/databases/MASS_polr_01.csv"))
void <- capture.output(
    mod <- nnet::multinom(factor(y) ~ x1 + x2, data = dat, quiet = true)
)
expect_slopes(mod, type = "probs")


# marginaleffects summary
dat <- read.csv(testing_path("stata/databases/MASS_polr_01.csv"))
void <- capture.output(
    mod <- nnet::multinom(factor(y) ~ x1 + x2, data = dat, quiet = true)
)
s <- avg_slopes(mod, type = "probs")
expect_false(anyNA(s$estimate))
expect_false(anyNA(s$std.error))


# multinom vs. Stata
stata <- readRDS(testing_path("stata/stata.rds"))$nnet_multinom_01
dat <- read.csv(testing_path("stata/databases/MASS_polr_01.csv"))
dat$y <- as.factor(dat$y)
void <- capture.output(
    mod <- nnet::multinom(y ~ x1 + x2, data = dat, quiet = true)
)
mfx <- avg_slopes(mod, type = "probs")
mfx <- merge(mfx, stata, all = TRUE)
mfx <- na.omit(mfx)
expect_true(nrow(mfx) == 6) # na.omit doesn't trash everything
# standard errors match now!!
expect_equivalent(mfx$estimate, mfx$dydxstata, tolerance = .001)
expect_equivalent(mfx$std.error, mfx$std.errorstata, tolerance = .001)


# set_coef
tmp <- mtcars
tmp$cyl <- as.factor(tmp$cyl)
void <- capture.output(
    old <- nnet::multinom(cyl ~ hp + am + mpg, data = tmp, quiet = true)
)
b <- rep(0, length(coef(old)))
new <- set_coef(old, b)
expect_true(all(coef(new) == 0))
b <- rep(1, length(coef(new)))
new <- set_coef(old, b)
expect_true(all(coef(new) == 1))


# bugfix: nnet single row predictions
dat <- read.csv(testing_path("stata/databases/MASS_polr_01.csv"))
void <- capture.output(
    mod <- nnet::multinom(factor(y) ~ x1 + x2, data = dat, quiet = true)
)
mfx <- slopes(mod, variables = "x1", newdata = datagrid(), type = "probs")
expect_inherits(mfx, "data.frame")
expect_equivalent(nrow(mfx), 4)
mfx <- slopes(mod, newdata = datagrid(), type = "probs")
expect_inherits(mfx, "data.frame")
expect_equivalent(nrow(mfx), 8)


# predictions with multinomial outcome
set.seed(1839)
n <- 1200
x <- factor(sample(letters[1:3], n, TRUE))
y <- vector(length = n)
y[x == "a"] <- sample(letters[4:6], sum(x == "a"), TRUE)
y[x == "b"] <- sample(letters[4:6], sum(x == "b"), TRUE, c(1 / 4, 2 / 4, 1 / 4))
y[x == "c"] <- sample(letters[4:6], sum(x == "c"), TRUE, c(1 / 5, 3 / 5, 2 / 5))
dat <- data.frame(x = x, y = factor(y))
tmp <- as.data.frame(replicate(20, factor(sample(letters[7:9], n, TRUE))))
dat <- cbind(dat, tmp)
void <- capture.output({
    m1 <- nnet::multinom(y ~ x, dat)
    m2 <- nnet::multinom(y ~ ., dat)
})

# class outcome not supported
expect_error(predictions(m1, type = "class"), pattern = "type")
expect_error(slopes(m1, type = "class"), pattern = "type")

# small predictions
pred1 <- predictions(m1, type = "probs")
pred2 <- predictions(m1, type = "probs", newdata = "balanced")
expect_predictions(m1, type = "probs", n_row = nrow(dat) * 3)
expect_predictions(m1, type = "probs", newdata = "balanced", n_row = 9)

# bugs stay dead #218
set.seed(42)
dat <- data.frame(
    y = factor(sample(c(rep(4, 29), rep(3, 15), rep(2, 4), rep(1, 2)))),
    x = factor(sample(c(rep(1, 17), rep(2, 12), rep(2, 12), rep(1, 9)))),
    z1 = sample(1:2, 50, replace = TRUE),
    z2 = runif(50, 16, 18)
)
void <- capture.output(
    model <- nnet::multinom(
        y ~ x + z1 + z2,
        data = dat,
        verbose = FALSE,
        hessian = TRUE
    )
)
mfx <- slopes(model, type = "probs")
expect_inherits(mfx, "marginaleffects")


# bug: single row newdata produces vector
mod <- nnet::multinom(factor(gear) ~ mpg, data = mtcars, trace = FALSE)
p <- predictions(mod, newdata = head(mtcars, 1), type = "latent")
expect_equivalent(nrow(p), 3)


# Issue #476: binary dependent variable
x <- 1:1000
n <- length(x)
y1 <- rbinom(n, 10, prob = plogis(-10 + 0.02 * x))
y2 <- 10 - y1
dat <- data.frame(x, y1, y2)
dat_long <- tidyr::pivot_longer(dat, !x, names_to = "y", values_to = "count")
dat_long <- transform(dat_long, y = factor(y, levels = c("y2", "y1")))
fit_multinom <- nnet::multinom(
    y ~ x,
    weights = count,
    data = dat_long,
    trace = FALSE
)
p <- predictions(fit_multinom, newdata = datagrid(x = unique), type = "latent")
expect_inherits(p, "predictions")


# Issue #1803: binary latent predictions and slopes collapsed to zero
mod <- nnet::multinom(factor(am) ~ wt, data = mtcars, trace = FALSE)
nd <- mtcars[1:3, ]
eta <- unname(qlogis(predict(mod, nd, type = "probs")) / 2)
p <- predictions(mod, newdata = nd, type = "latent")
expect_equal(as.character(p$group), rep(c("0", "1"), each = 3))
expect_equivalent(p$estimate[p$group == "0"], -eta, tolerance = 1e-6)
expect_equivalent(p$estimate[p$group == "1"], eta, tolerance = 1e-6)
expect_equivalent(
    p$estimate[p$group == "0"] + p$estimate[p$group == "1"],
    rep(0, 3),
    tolerance = 1e-8
)
s <- avg_slopes(mod, type = "latent")
b <- unname(coef(mod)["wt"])
expect_equivalent(s$estimate[s$group == "0"], -b / 2, tolerance = 1e-4)
expect_equivalent(s$estimate[s$group == "1"], b / 2, tolerance = 1e-4)


# Issue #482: sum of predicted probabilities
mod <- nnet::multinom(factor(cyl) ~ mpg + am, data = mtcars, trace = FALSE)
by <- data.frame(
    by = c("4,6", "4,6", "8"),
    group = as.character(c(4, 6, 8))
)
p1 <- predictions(mod, newdata = "mean")
hyp_sum <- function(x) {
    out <- aggregate(estimate ~ by, merge(x, by, by = "group"), sum)
    names(out)[1] <- "hypothesis"
    out
}
hyp_mean <- function(x) {
    out <- aggregate(estimate ~ by, merge(x, by, by = "group"), mean)
    names(out)[1] <- "hypothesis"
    out
}
p2 <- predictions(mod, newdata = "mean", hypothesis = hyp_sum)
p3 <- predictions(mod, newdata = "mean", hypothesis = hyp_mean)
expect_equivalent(nrow(p1), 3)
expect_equivalent(nrow(p2), 2)
expect_equivalent(nrow(p3), 2)
expect_equivalent(sum(p1$estimate[1:2]), p2$estimate[1])
expect_equivalent(mean(p1$estimate[1:2]), p3$estimate[1])


# Issue #788: match with {predictions::prediction}
reg <- nnet::multinom(
    poverty ~ religion + degree + gender,
    family = multinomial(refLevel = 1),
    trace = FALSE,
    data = carData::WVS
)
p1 <- avg_predictions(
    reg,
    variables = list(religion = c("no"), gender = c("male"))
)
p1 <- p1$estimate
p2 <- prediction::prediction(
    reg,
    at = list(religion = c("no"), gender = c("male"))
)
p2 <- colMeans(p2[, grep("^Pr", colnames(p2))])
expect_equivalent(p1, p2, ignore_attr = TRUE)


# Issue #1432: response names in coef name{
mod <- nnet::multinom(
    species ~ body_mass_g + sex,
    data = palmerpenguins::penguins,
    trace = FALSE
)
h <- hypotheses(mod, hypothesis = "Chinstrap_body_mass_g = Gentoo_body_mass_g")
expect_equal(nrow(h), 1)
expect_inherits(h, "hypotheses")


# set_coef.multinom() maps coefficients onto `wts` by position, not by value:
# a coefficient of exactly zero used to be written into a structural zero.
tmp <- mtcars
tmp$cyl <- as.factor(tmp$cyl)
void <- capture.output(
    mod_zero <- nnet::multinom(cyl ~ hp + am + mpg, data = tmp, quiet = true)
)
b <- get_coef(mod_zero)
b[2] <- 0
mod_zero <- set_coef(mod_zero, b)
expect_equivalent(get_coef(mod_zero), b)
expect_equivalent(get_coef(set_coef(mod_zero, b)), b)

# and two coefficients which happen to tie must both land
b[3] <- b[2] <- 0.5
mod_tie <- set_coef(mod_zero, b)
expect_equivalent(get_coef(mod_tie), b)


# Two outcome levels: `predict()` returns only the second level's probability,
# and `insight::get_response()` returns the untransformed variable for a
# response such as `factor(qsec > 18)`, so each row used to become its own
# group. Predictions are for the second level, and match a logit `glm()`.
void <- capture.output(
    mod_two <- nnet::multinom(factor(qsec > 18) ~ mpg + am, data = mtcars,
        reltol = 1e-12, maxit = 1000)
)
mod_glm <- glm(I(qsec > 18) ~ mpg + am, data = mtcars, family = binomial)

b <- get_coef(mod_two)
expect_equal(names(b), names(coef(mod_glm)))
expect_equivalent(get_coef(set_coef(mod_two, b * 2)), b * 2)

p <- predictions(mod_two)
expect_equal(nrow(p), nrow(mtcars))
expect_equal(unique(as.character(p$group)), "TRUE")

cmp_two <- avg_comparisons(mod_two, variables = "am")
cmp_glm <- avg_comparisons(mod_glm, variables = "am")
expect_equal(nrow(cmp_two), 1)
expect_equivalent(cmp_two$estimate, cmp_glm$estimate, tolerance = 1e-5)
expect_equivalent(cmp_two$std.error, cmp_glm$std.error, tolerance = 1e-5)

# A user-supplied covariance matrix is named like the coefficients.
prd_vcov <- avg_predictions(mod_two, vcov = vcov(mod_two))
expect_true(is.finite(prd_vcov$std.error))

# `sandwich::estfun()` gained its `nnet::multinom()` method in 3.1-2.
if (requiet("sandwich") && utils::packageVersion("sandwich") >= "3.1.2") {
    unc_two <- avg_comparisons(mod_two, variables = "am", vcov = vcovUnconditional())
    unc_glm <- avg_comparisons(mod_glm, variables = "am", vcov = vcovUnconditional())
    expect_equivalent(unc_two$std.error, unc_glm$std.error, tolerance = 1e-5)
}

# The latent scale is each level's centered log probability: plus or minus
# half the log odds, not 0.
lat <- predictions(mod_two, type = "latent", newdata = head(mtcars, 2))
expect_equivalent(lat$estimate[lat$group == "TRUE"], predict(mod_glm, head(mtcars, 2)) / 2, tolerance = 1e-5)
expect_equivalent(lat$estimate[lat$group == "FALSE"], -predict(mod_glm, head(mtcars, 2)) / 2, tolerance = 1e-5)


# `vcov.multinom()` inverts the Hessian with `MASS::ginv()`, whose relative
# tolerance drops directions when predictors are on very different scales
# (e.g., income in dollars). The covariance matrix is then singular, and every
# standard error is too small, without warning.
set.seed(42)
dat_scale <- data.frame(y = factor(sample(1:3, 300, TRUE)), x = rnorm(300), z = rnorm(300))
dat_scale$income <- 1e4 * dat_scale$x
mod_scale <- nnet::multinom(y ~ income + z, data = dat_scale, trace = FALSE, reltol = 1e-13, maxit = 500)
old <- options(marginaleffects_safe = TRUE)
expect_warning(avg_predictions(mod_scale), pattern = "singular")
# without the warning at a scale `vcov()` handles
dat_scale$income <- 1e3 * dat_scale$x
mod_scale <- nnet::multinom(y ~ income + z, data = dat_scale, trace = FALSE, reltol = 1e-13, maxit = 500)
expect_silent(avg_predictions(mod_scale))
# a user-supplied matrix is not checked
mod_scale <- nnet::multinom(y ~ income + z, data = transform(dat_scale, income = 1e4 * x), trace = FALSE)
V <- diag(6)
dimnames(V) <- list(names(get_coef(mod_scale)), names(get_coef(mod_scale)))
expect_silent(avg_predictions(mod_scale, vcov = V))
options(old)
