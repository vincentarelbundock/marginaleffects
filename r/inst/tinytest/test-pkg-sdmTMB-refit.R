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
}
