source("helpers.R")
using("marginaleffects")

# Slow: 2,000 refits. In the `expensive` scrutin group (.scrutin/config.toml).

if (!requiet("nnet") || !requiet("MASS") || !requiet("sandwich")) {
    exit_file("nnet, MASS, or sandwich not installed")
}

# `sandwich::estfun()` gained its `nnet::multinom()` method in 3.1-2.
if (utils::packageVersion("sandwich") < "3.1.2") {
    exit_file("sandwich >= 3.1-2 required")
}

# Independent check: refits under random weights -----------------------------
# The hand-computed references in test-vcov_unconditional-categorical.R take
# their scores and bread from `sandwich`, as the package does, so they cannot
# tell when these do not describe the model which was fitted. Here each model
# is refit under random exponential weights. The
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
