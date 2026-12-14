source("helpers.R")
using("marginaleffects")

exit_if_not(requiet("sdmTMB") && utils::packageVersion("sdmTMB") >= "1.2.0")

dat <- subset(sdmTMB::pcod, year == 2017)
mesh <- sdmTMB::make_mesh(dat, c("X", "Y"), cutoff = 20)
nd <- dat[1, , drop = FALSE]

# Conditional predictions on a one-row grid still use fitted transformations.
poly_fit <- sdmTMB::sdmTMB(
    present ~ stats::poly(depth_scaled, 2),
    data = dat,
    family = binomial(),
    mesh = mesh,
    spatial = "on"
)
scale_fit <- sdmTMB::sdmTMB(
    present ~ scale(depth_scaled),
    data = dat,
    family = binomial(),
    mesh = mesh,
    spatial = "on"
)
for (fit in list(poly_fit, scale_fit)) {
    expected <- predict(fit, newdata = rbind(nd, dat), type = "link", re_form = NULL)$est[1]
    actual <- predictions(
        fit,
        newdata = nd,
        type = "link",
        re_form = "all",
        vcov = FALSE
    )
    expect_equivalent(actual$estimate, expected)
}

# Bootstrap refits can resolve function-local arguments to sdmTMB().
if (requiet("boot")) {
    make_fit <- function(data) {
        form <- present ~ depth_scaled
        fam <- binomial()
        sdmTMB::sdmTMB(form, data = data, family = fam, spatial = "off")
    }
    fit <- make_fit(dat)
    mfx <- avg_predictions(fit, type = "link", vcov = FALSE)
    set.seed(48113)
    boot <- inferences(mfx, method = "boot", R = 8)
    expect_equivalent(boot$estimate, mfx$estimate)
    expect_true(all(is.finite(c(boot$conf.low, boot$conf.high))))
    if (requiet("fwb")) {
        set.seed(48113)
        weighted_boot <- inferences(mfx, method = "fwb", R = 8)
        expect_equivalent(weighted_boot$estimate, mfx$estimate)
        expect_true(all(is.finite(c(weighted_boot$conf.low, weighted_boot$conf.high))))
    }

    make_fit <- function(data, form) {
        fam <- binomial()
        sdmTMB::sdmTMB(form, data = data, family = fam, spatial = "off")
    }
    fit <- set_modeldata(make_fit(dat, present ~ depth_scaled), dat)
    mfx <- avg_predictions(fit, type = "link", vcov = FALSE)
    methods <- c("boot", if (requiet("fwb")) "fwb")
    for (method in methods) {
        set.seed(48113)
        boot <- inferences(mfx, method = method, R = 8)
        expect_equivalent(boot$estimate, mfx$estimate)
        expect_true(all(is.finite(c(boot$conf.low, boot$conf.high))))
    }
}

# CV+ refits preserve the formula environment in each training fold.
if (requiet("rsample")) {
    set.seed(1769)
    d <- data.frame(x = seq(-2, 3, length.out = 65))
    d$y <- 1 + 0.6 * d$x + stats::rnorm(nrow(d), sd = 0.4)
    train <- d[1:55, , drop = FALSE]
    test <- d[56:65, , drop = FALSE]
    make_fit <- function(data) {
        form <- y ~ x
        fam <- gaussian()
        sdmTMB::sdmTMB(form, family = fam, data = data, spatial = "off")
    }
    scoped <- make_fit(train)
    direct <- sdmTMB::sdmTMB(y ~ x, family = gaussian(), data = train, spatial = "off")
    cv <- function(fit) {
        set.seed(2119)
        p <- predictions(fit, newdata = test, vcov = FALSE, conf_level = 0.8)
        inferences(p, method = "conformal_cv+", R = 3, data_train = train)
    }
    actual <- cv(scoped)
    expected <- cv(direct)
    expect_equivalent(
        actual[, c("estimate", "pred.low", "pred.high")],
        expected[, c("estimate", "pred.low", "pred.high")]
    )
    expect_true(all(is.finite(c(actual$pred.low, actual$pred.high))))
}
