source("helpers.R")
using("marginaleffects")

if (!requiet("nnet") || !requiet("MASS") || !requiet("sandwich") ||
    !requiet("numDeriv") || !requiet("cobalt")) {
    exit_file("nnet, MASS, sandwich, numDeriv, or cobalt not installed")
}

# `sandwich::estfun()` gained its `nnet::multinom()` method in 3.1-2.
if (utils::packageVersion("sandwich") < "3.1.2") {
    exit_file("sandwich >= 3.1-2 required")
}

# Multinomial and ordinal models return one block of predictions per outcome
# level. Each level's unconditional standard error must include its own
# empirical-distribution term. The references below compute the probabilities
# directly from the model matrix, so they share no code with the prediction
# methods.

data("lalonde", package = "cobalt")
set.seed(1)
dat <- lalonde[sample(nrow(lalonde)), ]
rownames(dat) <- NULL
dat$re78cat <- cut(dat$re78, breaks = c(-1, 0, 5000, Inf), labels = c("a", "b", "c"))
dat$re78ord <- factor(dat$re78cat, ordered = TRUE)

rhs <- ~ treat * (age + educ) + race
X <- model.matrix(rhs, dat)
n <- nrow(dat)

mod_multinom <- nnet::multinom(update(rhs, re78cat ~ .), data = dat,
    trace = FALSE, reltol = 1e-12, maxit = 1000)
mod_polr <- MASS::polr(update(rhs, re78ord ~ .), data = dat, Hess = TRUE)

# Baseline-category logit; coefficients ordered as in `estfun()`.
probs_multinom <- function(beta, X) {
    B <- matrix(beta, ncol = ncol(X), byrow = TRUE)
    eta <- cbind(0, X %*% t(B))
    exp(eta) / rowSums(exp(eta))
}
beta_multinom <- as.vector(t(coef(mod_multinom)))
names(beta_multinom) <- colnames(sandwich::estfun(mod_multinom))

# Cumulative logit, P(Y <= k) = plogis(zeta_k - eta).
probs_polr <- function(beta, X) {
    b <- beta[colnames(X)[-1]]
    zeta <- beta[names(mod_polr$zeta)]
    cum <- stats::plogis(outer(-drop(X[, -1, drop = FALSE] %*% b), zeta, "+"))
    t(apply(cbind(0, cum, 1), 1, diff))
}
beta_polr <- c(mod_polr$coefficients, mod_polr$zeta)

# Influence function of the average probabilities over the rows in `subgroup`,
# with `treat` optionally set to a counterfactual value.
manual_avg_probs <- function(mod, beta, probs, subgroup = rep(TRUE, n), treat = NULL) {
    if_beta <- (sandwich::estfun(mod) %*% sandwich::bread(mod))[, names(beta)]
    d <- dat
    if (!is.null(treat)) {
        d$treat <- treat
    }
    Xd <- model.matrix(rhs, d)
    p_sub <- function(b) probs(b, Xd)[subgroup, , drop = FALSE]
    p <- p_sub(beta)
    theta <- colMeans(p)
    J <- numDeriv::jacobian(function(b) colMeans(p_sub(b)), beta)
    empirical <- matrix(0, n, ncol(p))
    empirical[subgroup, ] <- sweep(p, 2, theta) * n / sum(subgroup)
    phi <- empirical + if_beta %*% t(J)
    list(estimate = theta, std.error = sqrt(diag(crossprod(phi))) / n, phi = phi)
}

for (spec in list(
    list(mod = mod_multinom, beta = beta_multinom, probs = probs_multinom),
    list(mod = mod_polr, beta = beta_polr, probs = probs_polr)
)) {
    mod <- spec$mod

    # Average over the whole sample
    ref <- manual_avg_probs(mod, spec$beta, spec$probs)
    prd <- avg_predictions(mod, vcov = vcovUnconditional())
    expect_equivalent(prd$estimate, ref$estimate, tolerance = 1e-8)
    expect_equivalent(prd$std.error, ref$std.error, tolerance = 1e-6)

    # Average comparison: the difference of two counterfactual averages, whose
    # influence function is the difference of theirs.
    ref_1 <- manual_avg_probs(mod, spec$beta, spec$probs, treat = 1)
    ref_0 <- manual_avg_probs(mod, spec$beta, spec$probs, treat = 0)
    cmp <- avg_comparisons(mod, variables = "treat", vcov = vcovUnconditional())
    expect_equivalent(cmp$estimate, ref_1$estimate - ref_0$estimate, tolerance = 1e-8)
    expect_equivalent(cmp$std.error, sqrt(colSums((ref_1$phi - ref_0$phi)^2)) / n, tolerance = 1e-6)

    # Counterfactual grid built on a subset of the model data
    treated <- dat$treat == 1
    ref <- manual_avg_probs(mod, spec$beta, spec$probs, subgroup = treated, treat = 0)
    prd <- avg_predictions(mod, variables = list(treat = 0),
        newdata = subset(treat == 1), vcov = vcovUnconditional())
    expect_equivalent(prd$estimate, ref$estimate, tolerance = 1e-8)
    expect_equivalent(prd$std.error, ref$std.error, tolerance = 1e-6)

    # A subset of the model data is the corresponding subgroup of `by`
    ref <- avg_comparisons(mod, variables = "treat", by = "treat", vcov = vcovUnconditional())
    ref <- ref[ref$treat == 1, ]
    att <- avg_comparisons(mod, variables = "treat", newdata = subset(treat == 1),
        vcov = vcovUnconditional())
    expect_equivalent(att$estimate, ref$estimate, tolerance = 1e-10)
    expect_equivalent(att$std.error, ref$std.error, tolerance = 1e-10)

    # The subset lacks some levels of `race`, so the grid is padded with rows
    # that are dropped from the estimates.
    ref <- avg_predictions(mod, by = "race", vcov = vcovUnconditional())
    ref <- ref[ref$race == "hispan", ]
    sub <- avg_predictions(mod, newdata = subset(race == "hispan"), vcov = vcovUnconditional())
    expect_equivalent(sub$estimate, ref$estimate, tolerance = 1e-10)
    # `polr` agrees to about 2.5e-10.
    expect_equivalent(sub$std.error, ref$std.error, tolerance = 1e-8)
}


# Independent check: refits under random weights -----------------------------
# The references above take their scores and bread from `sandwich`, as the
# package does, so they cannot tell when these do not describe the model which
# was fitted. Here each model is refit under random exponential weights. The
# standard deviation of the reweighted average probabilities estimates the
# unconditional standard error, and shares no code or formula with the package.
set.seed(2024)
n_sim <- 300
sim <- data.frame(x = rnorm(n_sim), w = runif(n_sim, 0.25, 4))
eta <- cbind(0, 0.5 * sim$x, -0.5 + sim$x)
sim$y <- factor(apply(exp(eta) / rowSums(exp(eta)), 1, function(p) sample(c("a", "b", "c"), 1, prob = p)))
sim$yo <- factor(sim$y, ordered = TRUE)
sim$wn <- sim$w * n_sim / sum(sim$w) # the same weights, summing to the number of rows
sim$w10 <- 10 * sim$w

refit_se <- function(fit, w, R = 500) {
    est <- replicate(R, {
        g <- stats::rexp(n_sim)
        d <- sim
        d$wb <- w * g
        p <- stats::predict(suppressWarnings(fit(d)), newdata = sim, type = "probs")
        colSums(p * g) / sum(g)
    })
    apply(est, 1, stats::sd)
}
refit_multinom <- function(d) nnet::multinom(y ~ x, data = d, weights = wb, trace = FALSE)
refit_polr <- function(d) MASS::polr(yo ~ x, data = d, weights = wb)

sim_multinom <- nnet::multinom(y ~ x, data = sim, trace = FALSE, reltol = 1e-12, maxit = 1000)
sim_multinom_w <- nnet::multinom(y ~ x, data = sim, weights = w, model = TRUE,
    trace = FALSE, reltol = 1e-12, maxit = 1000)
sim_polr <- MASS::polr(yo ~ x, data = sim, Hess = TRUE)
sim_polr_w <- suppressWarnings(MASS::polr(yo ~ x, data = sim, weights = wn, Hess = TRUE))

for (spec in list(
    list(mod = sim_multinom, fit = refit_multinom, w = rep(1, n_sim)),
    list(mod = sim_multinom_w, fit = refit_multinom, w = sim$w),
    list(mod = sim_polr, fit = refit_polr, w = rep(1, n_sim)),
    list(mod = sim_polr_w, fit = refit_polr, w = sim$wn)
)) {
    ref <- refit_se(spec$fit, spec$w)
    prd <- avg_predictions(spec$mod, vcov = "unconditional")
    expect_equivalent(prd$std.error, ref, tolerance = 0.15)
}

# Standard errors do not depend on the scale of the weights, or on whether the
# model frame is stored.
mod <- nnet::multinom(y ~ x, data = sim, weights = w10, model = TRUE,
    trace = FALSE, reltol = 1e-12, maxit = 1000)
expect_equivalent(
    avg_predictions(mod, vcov = "unconditional")$std.error,
    avg_predictions(sim_multinom_w, vcov = "unconditional")$std.error,
    tolerance = 1e-4)
mod <- nnet::multinom(y ~ x, data = sim, model = TRUE, trace = FALSE, reltol = 1e-12, maxit = 1000)
expect_equivalent(
    avg_predictions(mod, vcov = "unconditional")$std.error,
    avg_predictions(sim_multinom, vcov = "unconditional")$std.error,
    tolerance = 1e-10)

# Weighted `multinom()` fits do not need `model = TRUE`, and `polr()` weights
# need not sum to the number of rows: the rows are the units, as for `glm()`.
mod <- nnet::multinom(y ~ x, data = sim, weights = w, trace = FALSE, reltol = 1e-12, maxit = 1000)
expect_equivalent(
    avg_predictions(mod, vcov = "unconditional")$std.error,
    avg_predictions(sim_multinom_w, vcov = "unconditional")$std.error,
    tolerance = 1e-6)
mod <- suppressWarnings(MASS::polr(yo ~ x, data = sim, weights = w10, Hess = TRUE))
expect_equivalent(
    avg_predictions(mod, vcov = "unconditional")$std.error,
    avg_predictions(sim_polr_w, vcov = "unconditional")$std.error,
    tolerance = 1e-4)

# Fits whose scores or bread do not describe the model which was fitted are
# rejected.
mod <- nnet::multinom(y ~ x, data = sim, decay = 0.1, trace = FALSE)
expect_error(avg_predictions(mod, vcov = "unconditional"), pattern = "decay")
# The penalized and unpenalized estimates coincide here, but not their variances.
bal <- data.frame(y = factor(rep(c("a", "b"), 50)))
mod <- nnet::multinom(y ~ 1, data = bal, decay = 50, trace = FALSE)
expect_error(avg_predictions(mod, vcov = "unconditional"), pattern = "decay")
void <- capture.output(mod <- nnet::multinom(y ~ x, data = sim, summ = 1, trace = FALSE))
expect_error(avg_predictions(mod, vcov = "unconditional"), pattern = "summ")


# `multinom()` fits whose `sandwich` scores do not describe the fitted
# estimator are rejected: logical `decay`, offsets, non-default contrasts, and
# `na.exclude`.
set.seed(10)
dat_bad <- data.frame(
    y = factor(sample(1:3, 150, TRUE)),
    x = rnorm(150),
    z = factor(sample(letters[1:3], 150, TRUE)),
    keep = rep(c(TRUE, FALSE, FALSE), 50))
dat_bad$b <- factor(dat_bad$y == 1)
dat_bad$x_na <- replace(dat_bad$x, 2:11, NA)
mod_decay <- nnet::multinom(y ~ x, data = dat_bad, decay = TRUE, trace = FALSE)
mod_offset <- nnet::multinom(b ~ x + offset(x), data = dat_bad, trace = FALSE)
mod_contr <- nnet::multinom(y ~ x + z, data = dat_bad, contrasts = list(z = "contr.sum"), trace = FALSE)
mod_exclude <- nnet::multinom(y ~ x_na, data = dat_bad, na.action = na.exclude, trace = FALSE)
expect_error(avg_predictions(mod_decay, vcov = "unconditional"), pattern = "decay")
expect_error(avg_predictions(mod_offset, vcov = "unconditional"), pattern = "offset")
expect_error(avg_predictions(mod_contr, vcov = "unconditional"), pattern = "contrasts")
expect_error(avg_predictions(mod_exclude, vcov = "unconditional"), pattern = "na.exclude")

# Default contrasts and `na.omit` are accepted.
mod_contr <- nnet::multinom(y ~ x + z, data = dat_bad, trace = FALSE)
mod_omit <- nnet::multinom(y ~ x_na, data = dat_bad, trace = FALSE)
expect_true(all(is.finite(avg_predictions(mod_contr, vcov = "unconditional")$std.error)))
expect_true(all(is.finite(avg_predictions(mod_omit, vcov = "unconditional")$std.error)))


# Rows with zero weight do not change the standard errors: a fit with some
# zero weights, averaged over its rows with nonzero weight, matches the same
# fit without those rows. Logical weights are zero-one weights.
set.seed(3)
dat_zero <- data.frame(x = rnorm(240), z = rnorm(240))
dat_zero$yc <- rnorm(240, dat_zero$x)
dat_zero$yb <- rbinom(240, 1, plogis(dat_zero$x))
dat_zero$y <- factor(cut(dat_zero$x + dat_zero$z + rlogis(240), c(-Inf, -0.5, 0.5, Inf), labels = c("a", "b", "c")))
dat_zero$yo <- ordered(dat_zero$y)
dat_zero$w <- runif(240, 0.5, 2)
dat_zero$w[sample(240, 60)] <- 0
dat_zero$keep <- dat_zero$w > 0
dat_kept <- dat_zero[dat_zero$keep, ]
zero_specs <- list(
    list(
        lm(yc ~ x + z, data = dat_zero, weights = w),
        lm(yc ~ x + z, data = dat_kept, weights = w)),
    list(
        suppressWarnings(glm(yb ~ x + z, family = binomial, data = dat_zero, weights = w)),
        suppressWarnings(glm(yb ~ x + z, family = binomial, data = dat_kept, weights = w))),
    list(
        MASS::polr(yo ~ x + z, data = dat_zero, weights = w, Hess = TRUE),
        MASS::polr(yo ~ x + z, data = dat_kept, weights = w, Hess = TRUE)),
    list(
        nnet::multinom(y ~ x + z, data = dat_zero, weights = w, trace = FALSE, reltol = 1e-12),
        nnet::multinom(y ~ x + z, data = dat_kept, weights = w, trace = FALSE, reltol = 1e-12)),
    list(
        nnet::multinom(y ~ x + z, data = dat_zero, weights = keep, trace = FALSE, reltol = 1e-12),
        nnet::multinom(y ~ x + z, data = dat_kept, trace = FALSE, reltol = 1e-12)))
for (spec in zero_specs) {
    a <- avg_comparisons(spec[[1]], variables = "x", vcov = "unconditional", newdata = subset(keep))
    b <- avg_comparisons(spec[[2]], variables = "x", vcov = "unconditional")
    expect_equivalent(a$estimate, b$estimate, tolerance = 1e-6)
    expect_equivalent(a$std.error, b$std.error, tolerance = 1e-6)
}


# Fits which `sandwich` cannot score are rejected by name.
expect_error(
    avg_predictions(MASS::polr(yo ~ x, data = sim, Hess = TRUE, method = "loglog"), vcov = "unconditional"),
    pattern = "loglog")
expect_error(
    avg_predictions(MASS::polr(yo ~ x, data = sim, Hess = TRUE, model = FALSE), vcov = "unconditional"),
    pattern = "model = FALSE")
sim_counts <- sim
sim_counts$counts <- cbind(a = sim$y == "a", b = sim$y == "b", c = sim$y == "c")
mod <- nnet::multinom(counts ~ x, data = sim_counts, trace = FALSE)
expect_error(avg_predictions(mod, vcov = "unconditional"), pattern = "matrix response")
# `summ` must be a literal 0: a variable may have changed since the fit.
summ_value <- 0
void <- capture.output(mod <- nnet::multinom(y ~ x, data = sim, summ = summ_value, trace = FALSE))
expect_error(avg_predictions(mod, vcov = "unconditional"), pattern = "summ")
void <- capture.output(mod <- nnet::multinom(y ~ x, data = sim, summ = 0, trace = FALSE))
expect_true(all(is.finite(avg_predictions(mod, vcov = "unconditional")$std.error)))


# `vcov.multinom()` inverts the Hessian with `MASS::ginv()`, whose relative
# tolerance drops directions when a predictor is on a large scale, and the
# standard errors collapsed. Without weights, the average fitted probability of
# each level is its share in the sample, by the intercept score equations, so
# its standard error is sqrt(p * (1 - p) / n), whatever the scale.
set.seed(42)
dat_scale <- data.frame(y = factor(sample(1:3, 300, TRUE)), x = rnorm(300), z = rnorm(300))
dat_scale$income <- 1e4 * dat_scale$x
dat_scale$b <- factor(dat_scale$y == 1)
for (f in list(y ~ income + z, b ~ income + z)) {
    mod <- nnet::multinom(f, data = dat_scale, trace = FALSE, reltol = 1e-13, maxit = 500)
    prd <- avg_predictions(mod, vcov = "unconditional")
    expect_equivalent(prd$std.error, sqrt(prd$estimate * (1 - prd$estimate) / 300), tolerance = 1e-5)
}


# `inferences(method = "fwb")` on a categorical model reweights the averaging
# within each outcome level.
if (requireNamespace("fwb", quietly = TRUE) && packageVersion("fwb") > "0.5.0") {
    stat <- function(data, w) {
        # `sim` has a column named `w`, which would shadow the argument
        data$wb <- w
        fit <- nnet::multinom(y ~ x, data = data, weights = wb, trace = FALSE, reltol = 1e-12, maxit = 1000)
        p <- stats::predict(fit, newdata = data, type = "probs")
        colSums(p * w) / sum(w)
    }
    set.seed(48103)
    ref <- fwb::fwb(sim, stat, R = 10, verbose = FALSE)
    set.seed(48103)
    x <- suppressWarnings(inferences(avg_predictions(sim_multinom), method = "fwb", R = 10))
    expect_equivalent(x$estimate, colMeans(stats::predict(sim_multinom, type = "probs")), tolerance = 1e-6)
    expect_equivalent(attr(x, "marginaleffects")@draws, t(ref$t), tolerance = 1e-4)
}
