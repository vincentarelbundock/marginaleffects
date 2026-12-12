source("helpers.R")
using("marginaleffects")

exit_if_not(requiet("metafor"))
exit_if_not(requiet("metadat"))
requiet("emmeans")

dat <- metafor::escalc(
    measure = "RR",
    ai = tpos, bi = tneg, ci = cpos, di = cneg,
    data = metadat::dat.bcg
)
dat$alloc <- factor(dat$alloc)

m1 <- metafor::rma(yi, vi, mods = ~ ablat + alloc, data = dat)
m2 <- metafor::rma(yi, vi, mods = ~ ablat * alloc + I(ablat^2), data = dat, test = "knha")
m3 <- metafor::rma(yi, vi, mods = ~ 0 + alloc + ablat, data = dat, method = "REML")
m4 <- metafor::rma(yi, vi, mods = ~ ablat, data = dat, method = "FE")


# get_coef() / get_vcov() / set_coef() ----------------------------------------
expect_equivalent(get_coef(m1), coef(m1))
expect_equivalent(names(get_coef(m1)), names(coef(m1)))
expect_equivalent(get_vcov(m1), vcov(m1))
expect_equivalent(colnames(get_vcov(m1)), names(get_coef(m1)))
expect_equivalent(get_coef(set_coef(m1, get_coef(m1))), get_coef(m1))
expect_error(get_vcov(m1, vcov = "HC3"), pattern = "vcov")

# set_coef() changes the prediction by the amount that the delta method needs
b <- get_coef(m1)
b2 <- b
b2["ablat"] <- b2["ablat"] + 1
nd <- datagrid(ablat = c(10, 20, 30), alloc = "random", model = m1)
p1 <- get_predict(m1, newdata = nd)$estimate
p2 <- get_predict(set_coef(m1, b2), newdata = nd)$estimate
expect_equivalent(p2 - p1, c(10, 20, 30))


# predictions() against predict.rma(newmods) ------------------------------------
for (m in list(m1, m2, m3, m4)) {
    nd <- datagrid(ablat = c(15, 30, 45), alloc = c("alternate", "random", "systematic"), model = m)
    X <- model.matrix(m$formula.mods, data = nd)
    nm <- if (m$int.incl) X[, -1, drop = FALSE] else X
    ref <- predict(m, newmods = unname(nm))
    p <- predictions(m, newdata = nd)
    expect_equivalent(p$estimate, ref$pred, tolerance = 1e-5)
    expect_equivalent(p$std.error, ref$se, tolerance = 1e-3)
}

# robust (cluster-robust) covariance matrices are used by predict.rma too
m_rob <- metafor::robust(m1, cluster = dat$trial)
nd <- datagrid(ablat = c(15, 30), alloc = c("random", "systematic"), model = m1)
nd$alloc <- factor(nd$alloc, levels = levels(dat$alloc))
X <- model.matrix(~ ablat + alloc, data = nd)[, -1]
ref <- predict(m_rob, newmods = unname(X))
p <- predictions(m_rob, newdata = nd)
expect_equivalent(p$estimate, ref$pred, tolerance = 1e-5)
expect_equivalent(p$std.error, ref$se, tolerance = 1e-3)


# marginal means against emmeans ------------------------------------------------
em <- data.frame(emmeans(metafor::emmprep(m1), ~alloc))
p <- predictions(m1, by = "alloc", newdata = datagrid(alloc = unique, ablat = mean, newdata = dat))
p <- p[order(p$alloc), ]
em <- em[order(em$alloc), ]
expect_equivalent(p$estimate, em$emmean, tolerance = 1e-5)
expect_equivalent(p$std.error, em$SE, tolerance = 1e-3)

# contrasts against emmeans::pairs() (additive model: same at any covariate value)
cmp <- avg_comparisons(m1, variables = "alloc")
pw <- data.frame(pairs(emmeans(metafor::emmprep(m1), ~alloc), reverse = TRUE))
pw <- pw[pw$contrast %in% c("random - alternate", "systematic - alternate"), ]
expect_equivalent(cmp$estimate, pw$estimate, tolerance = 1e-5)
expect_equivalent(cmp$std.error, pw$SE, tolerance = 1e-3)

# slopes against the difference between emmeans one unit apart
s <- avg_slopes(m1, variables = "ablat")
et <- data.frame(pairs(emmeans(metafor::emmprep(m1, at = list(ablat = c(30, 31))), ~ablat), reverse = TRUE))
expect_equivalent(s$estimate, et$estimate, tolerance = 1e-5)
expect_equivalent(s$std.error, et$SE, tolerance = 1e-3)
expect_equivalent(s$estimate, unname(coef(m1)["ablat"]), tolerance = 1e-5)

# polynomial term: slope at a point is b1 + 2 * b2 * x
nd <- datagrid(ablat = 30, alloc = "random", model = m2)
s <- slopes(m2, variables = "ablat", newdata = nd)
b <- coef(m2)
d <- b["ablat"] + 2 * b["I(ablat^2)"] * 30 + b["ablat:allocrandom"]
expect_equivalent(s$estimate, unname(d), tolerance = 1e-4)

# basic expectations
expect_predictions(m1, newdata = datagrid(ablat = c(10, 30), alloc = unique, newdata = dat))
expect_slopes(m1)
expect_comparisons(m1, variables = "alloc")


# unsupported models -------------------------------------------------------------
m_mat <- metafor::rma(yi, vi, mods = cbind(ablat = dat$ablat), data = dat)
expect_error(predictions(m_mat, newdata = dat), pattern = "formula")

m_int <- metafor::rma(yi, vi, data = dat)
expect_error(predictions(m_int, newdata = dat), pattern = "moderator")

m_mv <- metafor::rma.mv(yi, vi, mods = ~ablat, random = ~ 1 | trial, data = dat)
expect_error(predictions(m_mv, newdata = dat), pattern = "rma.uni")

m_ls <- metafor::rma(yi, vi, mods = ~ablat, scale = ~ablat, data = dat)
expect_error(predictions(m_ls, newdata = dat), pattern = "rma.uni")

m_poly <- metafor::rma(yi, vi, mods = ~ poly(ablat, 2), data = dat)
expect_error(predictions(m_poly, newdata = dat), pattern = "poly")

m_glmm <- tryCatch(
    metafor::rma.glmm(measure = "OR", ai = tpos, bi = tneg, ci = cpos, di = cneg, mods = ~ablat, data = metadat::dat.bcg, model = "UM.FS"),
    error = function(e) NULL
)
if (!is.null(m_glmm)) {
    expect_error(predictions(m_glmm, newdata = metadat::dat.bcg), pattern = "rma.uni")
}
