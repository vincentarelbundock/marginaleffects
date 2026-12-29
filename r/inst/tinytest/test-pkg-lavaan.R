source("helpers.R")
using("marginaleffects")

exit_if_not(requireNamespace("lavaan", quietly = TRUE) &&
    utils::packageVersion("lavaan") >= "0.7-4")

# Namespace-only fits, predictor-only newdata, and regression standard errors.
fit <- lavaan::sem("mpg ~ wt + hp", data = mtcars, meanstructure = TRUE)
nd <- data.frame(wt = c(3, 2, 3), hp = c(100, 150, 100))
ref <- stats::predict(stats::lm(mpg ~ wt + hp, data = mtcars), nd)
J <- cbind(`mpg~wt` = nd$wt, `mpg~hp` = nd$hp, `mpg~~mpg` = 0, `mpg~1` = 1)
V <- lavaan::vcov(fit)
ref_se <- sqrt(rowSums((J %*% V[colnames(J), colnames(J)]) * J))
p <- predictions(fit, newdata = nd)
expect_equivalent(p$estimate, ref)
expect_equivalent(p$std.error, ref_se, tolerance = 1e-5)
expect_identical(p$rowid, seq_len(nrow(nd)))
expect_equivalent(predictions(fit, newdata = nd[1, ])$estimate, ref[1])
expect_equivalent(predictions(fit, newdata = datagrid(wt = 3, hp = 100))$estimate, ref[1])
expect_equivalent(avg_predictions(fit, newdata = nd)$estimate, mean(ref))
expect_true(setequal(avg_slopes(fit)$term, c("wt", "hp")))
expect_equivalent(slopes(fit, newdata = nd, variables = "wt")$estimate, rep(lavaan::coef(fit)[["mpg~wt"]], 3))
expect_equivalent(get_predict(fit)$estimate, lavaan::lavPredictY(fit)[, 1])

b <- get_coef(fit)
expect_identical(names(b), colnames(get_vcov(fit)))
shifted <- b
shifted["mpg~wt"] <- shifted["mpg~wt"] + 1
updated <- set_coef(fit, shifted[rev(seq_along(shifted))])
expect_equivalent(get_coef(updated), shifted)
expect_equivalent(get_predict(updated, nd)$estimate - p$estimate, nd$wt)
expect_equivalent(get_coef(fit), b)
expect_equivalent(predictions(fit, newdata = nd, vcov = get_vcov(fit))$std.error, p$std.error)
expect_error(predictions(fit, newdata = nd, vcov = "HC3"), pattern = "vcov")

# Conditioning on the mediator changes the slope from the total to direct path.
fit <- lavaan::sem(
    "hp ~ a*wt; mpg ~ b*hp + cp*wt; total := cp + a*b",
    data = mtcars, meanstructure = TRUE
)
pe <- lavaan::parameterEstimates(fit)
for (label in c("total", "cp")) {
    xs <- if (label == "total") "wt" else c("wt", "hp")
    s <- avg_slopes(fit, variables = "wt", xnames = xs, ynames = "mpg")
    expect_equivalent(s$estimate, pe$est[pe$label == label], tolerance = 1e-5)
    expect_equivalent(s$std.error, pe$se[pe$label == label], tolerance = 1e-4)
}

# Multiple outcomes stay attached to the correct rows in stacked interventions.
ys <- c("mpg", "hp")
nd <- data.frame(wt = c(3, 2, 3), hp = NA_real_, mpg = NA_real_)
ref <- lavaan::lavPredictY(fit, nd, xnames = "wt", ynames = ys)
p <- predictions(fit, newdata = nd["wt"], ynames = ys)
cmp <- comparisons(fit, newdata = nd["wt"], variables = list(wt = c(2, 3)), ynames = ys)
ac <- avg_comparisons(fit, newdata = nd["wt"], variables = list(wt = c(2, 3)), ynames = ys)
expect_true(setequal(p$group, ys))
for (y in ys) {
    idx <- p$group == y
    expect_equivalent(p$estimate[idx], ref[p$rowid[idx], y])
    expect_equivalent(cmp$estimate[cmp$group == y], rep(ref[1, y] - ref[2, y], nrow(nd)))
    expect_equivalent(ac$estimate[ac$group == y], ref[1, y] - ref[2, y])
}

# CFA fits can predict observed indicators with explicitly chosen variables.
dat <- lavaan::HolzingerSwineford1939
fit <- lavaan::cfa("visual =~ x1 + x2 + x3", data = dat, meanstructure = TRUE)
nd <- dat[1:3, c("x1", "x2", "x3")]
p <- predictions(fit, newdata = nd[c("x2", "x3")], xnames = c("x2", "x3"), ynames = "x1")
ref <- lavaan::lavPredictY(fit, nd, ynames = "x1", xnames = c("x2", "x3"))
expect_equivalent(p$estimate, ref[, 1])
expect_true(all(is.finite(p$std.error)))
expect_true(setequal(avg_slopes(fit, xnames = c("x2", "x3"), ynames = "x1")$term, c("x2", "x3")))
expect_error(predictions(fit, vcov = FALSE), pattern = "xnames")
expect_error(predictions(fit, newdata = nd["x3"], xnames = "x2", ynames = "x1"), pattern = "missing")
expect_error(predictions(fit, xnames = "x1", ynames = "x1"), pattern = "disjoint")

fit <- lavaan::sem("mpg ~ wt", data = mtcars, meanstructure = FALSE)
expect_error(predictions(fit), pattern = "meanstructure")
expect_equivalent(predictions(fit, vcov = FALSE)$estimate, lavaan::lavPredictY(fit)[, 1])
expect_error(predictions(fit, vcov = "boot", R = 2), pattern = "delta-method")

dat_missing <- mtcars
dat_missing$mpg[1] <- NA_real_
fit <- lavaan::sem("mpg ~ wt", data = dat_missing, meanstructure = TRUE)
p <- predictions(fit, vcov = FALSE)
expect_equivalent(p$estimate, lavaan::lavPredictY(fit)[, 1])
expect_equivalent(p$wt, dat_missing$wt[-1])
expect_equivalent(marginaleffects:::lavaan_modeldata(fit, dat_missing)$am, dat_missing$am[-1])

fit <- lavaan::sem("mpg ~ a*wt + a*hp", data = mtcars, meanstructure = TRUE)
expect_error(predictions(fit), pattern = "constraints")
expect_equivalent(predictions(fit, vcov = FALSE)$estimate, lavaan::lavPredictY(fit)[, 1])

fit <- lavaan::cfa("visual =~ x1 + x2 + x3", data = dat, group = "school")
expect_error(predictions(fit, vcov = FALSE, xnames = "x2", ynames = "x1"), pattern = "single.group")
