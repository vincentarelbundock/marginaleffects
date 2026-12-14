source("helpers.R")
using("marginaleffects")

exit_if_not(requiet("sdmTMB") && utils::packageVersion("sdmTMB") >= "1.2.0")

set.seed(143)
dat <- expand.grid(X = seq_len(6), Y = seq_len(6))
dat$x <- stats::rnorm(nrow(dat))
dat$y <- 2 + dat$x + sin(dat$X) + cos(dat$Y) + stats::rnorm(nrow(dat), sd = 0.2)
grid <- dat[1:2, ]

controls <- list(
    sdmTMB::sdmTMBcontrol(profile = "b_j"),
    sdmTMB::sdmTMBcontrol(map = list(b_j = factor(c(1L, NA))))
)
for (control in controls) {
    fit <- suppressMessages(sdmTMB::sdmTMB(y ~ x, data = dat, spatial = "off", control = control))
    expect_error(
        predictions(fit, newdata = grid),
        pattern = "covariance matrix does not cover all fixed-effect coefficients"
    )
    out <- predictions(fit, newdata = grid, vcov = FALSE)
    expect_equivalent(out$estimate, predict(fit, newdata = grid, re_form = NA)$est)
}

for (w in list(rep(c(1, 2), length.out = nrow(dat)), rep(1, nrow(dat)))) {
    fit <- sdmTMB::sdmTMB(y ~ x, data = dat, spatial = "off", weights = w)
    out <- avg_predictions(fit, vcov = FALSE)
    for (method in c("boot", "rsample", "fwb")) {
        expect_error(
            inferences(out, method = method, R = 6),
            pattern = "does not support `sdmTMB` models fitted with `weights`"
        )
    }
}

fit <- sdmTMB::sdmTMB(
    y ~ x,
    data = dat,
    mesh = sdmTMB::make_mesh(dat, xy_cols = c("X", "Y"), cutoff = 1.1),
    spatial = "on"
)
out <- avg_predictions(fit, vcov = FALSE)
old_options <- options(marginaleffects_safe = TRUE, marginaleffects_warning_sdmTMB_bootstrap = TRUE)
expect_warning(
    inferences(out, method = "boot", R = 6),
    pattern = "spatial or spatiotemporal fields"
)
options(old_options)
