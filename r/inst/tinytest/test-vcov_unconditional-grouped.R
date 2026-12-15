source("helpers.R")
using("marginaleffects")

if (!requiet("numDeriv") || !requiet("sandwich")) {
    exit_file("numDeriv and sandwich required")
}

# Issue #1803, findings 31-40. Check all entries, including the off-diagonal
# covariances used in contrasts, across 56 specifications and both Jacobian paths.
set.seed(381)
n <- 47
d <- data.frame(
    x = rnorm(n), z = rbinom(n, 1, .5), g = sample(1:3, n, TRUE),
    w = runif(n), cl = sample(1:8, n, TRUE))
d$w[c(1, 5, 10)] <- 0
d$y <- 8 + d$x + d$z - .7 * d$x * d$z + rnorm(n)
d$b <- rbinom(n, 1, plogis(.3 + d$x - .5 * d$z))
d$p <- rpois(n, exp(1 + .25 * d$x - .3 * d$z))

slopes_to_test <- c("dydx", "dyex", "eyex", "eydx")
evaluate <- function(model, target, w, v, analytic) {
    old <- options(marginaleffects_analytic_jacobian = analytic)
    on.exit(options(old))
    if (target == "pred") {
        avg_predictions(model, by = "g", wts = w, vcov = v, type = "response")
    } else if (target %in% slopes_to_test) {
        avg_slopes(model, variables = "x", slope = target,
            by = "g", wts = w, vcov = v, type = "response")
    } else {
        avg_comparisons(model, variables = "z", comparison = target,
            by = "g", wts = w, vcov = v, type = "response")
    }
}

# Absolute tolerances cover nested finite differences for slopes and
# elasticities. Check dimensions so missing values cannot silently pass.
close_to <- function(actual, expected, tol) {
    identical(dim(actual), dim(expected)) &&
        length(actual) == length(expected) &&
        max(abs(actual - expected)) < tol
}

models <- list(
    lm(y ~ x * z, d),
    glm(b ~ x * z, d, family = binomial),
    glm(p ~ x * z, d, family = poisson))
for (m in models) {
    # Columns are the intercept, x, z, and x:z. Set z to zero and one.
    X <- model.matrix(m)
    L <- H <- X
    L[, 3:4] <- 0
    H[, 3:4] <- cbind(1, d$x)
    B <- coef(m)
    fam <- family(m)
    W <- fam$mu.eta(drop(X %*% B))^2 / fam$variance(fitted(m))
    # For these canonical links the case-weight derivative of beta is
    # the score X_i (y_i - mu_i) times the inverse information.
    D <- (X * (model.response(model.frame(m)) - fitted(m))) %*% solve(crossprod(X, X * W))
    targets <- c("pred", "difference", "ratioavg", "lnratioavg", "liftavg",
        slopes_to_test, if (fam$link == "logit") "lnoravg")
    for (weighted in c(FALSE, TRUE)) {
        w <- if (weighted) d$w else rep(1, n)
        for (target in targets) {
            # Independently evaluate the estimand in ascending group order.
            estimand <- function(b, wt = w) {
                meanp <- function(v) drop(rowsum(v * wt, d$g) / rowsum(wt, d$g))
                p <- fam$linkinv(drop(X %*% b))
                h <- meanp(fam$linkinv(drop(H %*% b)))
                l <- meanp(fam$linkinv(drop(L %*% b)))
                s <- fam$mu.eta(drop(X %*% b)) * (b[2] + d$z * b[4])
                switch(target,
                    pred = meanp(p),
                    difference = h - l,
                    ratioavg = h / l,
                    lnratioavg = log(h / l),
                    liftavg = h / l - 1,
                    lnoravg = qlogis(h) - qlogis(l),
                    dydx = meanp(s),
                    dyex = meanp(s * d$x),
                    eyex = meanp(s * d$x / p),
                    eydx = meanp(s / p))
            }
            J <- numDeriv::jacobian(estimand, B)
            V <- J %*% vcov(m) %*% t(J)
            # Perturb each case's mass in the averaging distribution while
            # moving the fitted coefficients by its case-weight derivative.
            delta <- 1e-5
            U <- t(vapply(seq_len(n), function(i) {
                v <- (seq_len(n) == i) * delta
                plus <- estimand(B + D[i, ] * delta, w * (1 + v))
                minus <- estimand(B - D[i, ] * delta, w * (1 - v))
                (plus - minus) / (2 * delta)
            }, numeric(3)))
            C <- rowsum(U, d$cl)
            V_cluster <- crossprod(C) * nrow(C) / (nrow(C) - 1)
            for (analytic in c(TRUE, FALSE)) {
                label <- sprintf("%s %s weighted=%s analytic=%s", fam$link, target, weighted, analytic)
                a <- evaluate(m, target, w, TRUE, analytic)
                u <- evaluate(m, target, w, vcovUnconditional("HC0"), analytic)
                cl <- evaluate(m, target, w, vcovUnconditional("HC0", cluster = ~cl), analytic)
                idx <- a$g
                expect_equal(sort(idx), 1:3, info = label)
                expect_equal(u$g, idx, info = label)
                expect_equal(cl$g, idx, info = label)
                method <- components(a, "jacobian_method")
                if (!analytic) expect_equal(method, "numeric", info = label)
                if (analytic && target == "pred") expect_equal(method, "analytic", info = label)
                expect_true(close_to(a$estimate, estimand(B)[idx], 1e-6), info = label)
                expect_true(close_to(components(a, "jacobian"), J[idx, ], 5e-4), info = label)
                expect_true(close_to(vcov(a), V[idx, idx], 1e-4), info = label)
                expect_true(close_to(vcov(u), crossprod(U)[idx, idx], 1e-4), info = label)
                expect_true(close_to(vcov(cl), V_cluster[idx, idx], 1e-4), info = label)
            }
        }
    }
}

# Reversing both named covariance axes must leave all contrast covariances
# unchanged, including the off-diagonal entries shared by reference contrasts.
m <- lm(mpg ~ wt * hp, mtcars)
V <- vcov(m)
reversed <- rev(names(coef(m)))
X <- rowsum(model.matrix(m) * mtcars$hp, mtcars$cyl) / as.vector(rowsum(mtcars$hp, mtcars$cyl))
for (H in list(diag(3), cbind(c(-1, 1, 0), c(-1, 0, 1)), matrix(c(1, -2, 1)))) {
    a <- avg_predictions(m, by = "cyl", wts = "hp", hypothesis = H,
        vcov = V[reversed, reversed])
    J <- t(H) %*% X
    expect_equal(components(a, "jacobian_method"), "analytic")
    expect_true(close_to(components(a, "jacobian"), J, 1e-10))
    expect_true(close_to(vcov(a), J %*% V %*% t(J), 1e-10))
}
