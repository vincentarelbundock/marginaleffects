source("helpers.R")
using("marginaleffects")

exit_if_not(requiet("sdmTMB") && utils::packageVersion("sdmTMB") >= "1.2.0")
requiet("emmeans")

dat <- subset(sdmTMB::pcod, year == 2011)
dat$fsex <- factor(rep(c("a", "b", "c"), length.out = nrow(dat)))
mesh <- sdmTMB::make_mesh(dat, c("X", "Y"), cutoff = 20)

# Tweedie with log link and a spatial random field
m1 <- sdmTMB::sdmTMB(
    density ~ depth_scaled + I(depth_scaled^2) + fsex,
    data = dat,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    spatial = "on"
)

# Binomial without random fields
m2 <- sdmTMB::sdmTMB(
    present ~ depth_scaled * fsex,
    data = dat,
    mesh = mesh,
    family = binomial(),
    spatial = "off"
)


# get_coef() / get_vcov() / set_coef() ----------------------------------------
expect_equivalent(get_coef(m1), coef(m1))
expect_equivalent(get_vcov(m1), vcov(m1))
expect_equivalent(names(get_coef(m1)), colnames(get_vcov(m1)))
b_new <- get_coef(m1) + c(0.1, -0.2, 0.3, -0.4, 0.5)
expect_equivalent(get_coef(set_coef(m1, b_new)), b_new)
expect_error(predictions(m1, vcov = "HC3"), pattern = "vcov")
expect_error(hypotheses(m1, vcov = "HC3"), pattern = "vcov")
expect_error(predictions(m1, vcov = ~fsex), pattern = "vcov")

# a user-supplied matrix is accepted
p_mat <- predictions(m2, newdata = dat[1:3, ], vcov = vcov(m2))
p_def <- predictions(m2, newdata = dat[1:3, ])
expect_equivalent(p_mat$std.error, p_def$std.error)

# hypotheses() reads the coefficients that set_coef() writes
h <- hypotheses(m1)
expect_equivalent(h$std.error, sdmTMB::tidy(m1)$std.error, tolerance = 1e-4)
h <- hypotheses(m1, hypothesis = "exp(b2) = 1")
expect_equivalent(h$std.error, exp(coef(m1)[[2]]) * sdmTMB::tidy(m1)$std.error[2], tolerance = 1e-3)

# set_coef() changes the fixed effects used by the prediction (link scale)
b <- get_coef(m1)
b2 <- b
b2["depth_scaled"] <- b2["depth_scaled"] + 1
nd <- datagrid(depth_scaled = c(-1, 0, 1), fsex = "a", model = m1)
p1 <- get_predict(m1, newdata = nd, type = "link")$estimate
p2 <- get_predict(set_coef(m1, b2), newdata = nd, type = "link")$estimate
expect_equivalent(p2 - p1, c(-1, 0, 1))
# also on the path that goes through the TMB objective (se_fit = TRUE)
p3 <- predict(set_coef(m1, b2), newdata = nd, re_form = NA, se_fit = TRUE)
expect_equivalent(p3$est, p2)


# predictions() against predict(newdata, se_fit = TRUE) ------------------------
for (m in list(m1, m2)) {
    nd <- datagrid(depth_scaled = c(-1, 0, 1), fsex = c("a", "b", "c"), model = m)
    ref <- predict(m, newdata = nd, re_form = NA, re_form_iid = NA, se_fit = TRUE)
    p <- predictions(m, newdata = nd, type = "link")
    expect_equivalent(p$estimate, ref$est, tolerance = 1e-5)
    expect_equivalent(p$std.error, ref$est_se, tolerance = 1e-3)
    ref <- predict(m, newdata = nd, re_form = NA, re_form_iid = NA, type = "response")
    p <- predictions(m, newdata = nd, type = "response")
    expect_equivalent(p$estimate, ref$est, tolerance = 1e-5)
}

# the response-scale delta method agrees with emmeans (regrid)
nd <- datagrid(fsex = c("a", "b", "c"), model = m1)
p <- predictions(m1, newdata = nd, type = "response")
em <- data.frame(emmeans(m1, ~fsex, regrid = "response"))
expect_equivalent(p$estimate, em$response, tolerance = 1e-5)
expect_equivalent(p$std.error, em$SE, tolerance = 1e-3)

# random fields are excluded by default and included on request
p_default <- predictions(m1, newdata = dat, type = "link")
p_fixed <- predict(m1, newdata = dat, re_form = NA)
expect_equivalent(p_default$estimate, p_fixed$est, tolerance = 1e-5)
p_fields <- predictions(m1, newdata = dat, type = "link", re_form = "all", vcov = FALSE)
ref <- predict(m1, newdata = dat, re_form = NULL)
expect_equivalent(p_fields$estimate, ref$est, tolerance = 1e-5)
expect_true(max(abs(p_fields$estimate - p_default$estimate)) > 0.1)

# standard errors with the random fields ignore their uncertainty
op <- options(marginaleffects_safe = TRUE)
expect_warning(predictions(m1, newdata = dat[1:5, ], type = "link", re_form = "all"), pattern = "fixed-effect")
expect_silent(predictions(m1, newdata = dat[1:5, ], type = "link"))
options(op)

# `NULL` cannot pass through `...`, and other values would include the fields
expect_error(predictions(m1, newdata = dat[1:5, ], re_form = NULL), pattern = "all")
expect_error(predictions(m1, newdata = dat[1:5, ], re_form_iid = NULL), pattern = "all")
expect_error(predictions(m1, newdata = dat[1:5, ], re_form = FALSE), pattern = "re_form")
expect_error(predictions(m1, newdata = dat[1:5, ], re_form = "none"), pattern = "re_form")

# `~0` excludes the random fields like `NA`
p_na <- predictions(m1, newdata = dat[1:5, ], type = "link", re_form = NA)
p_0 <- predictions(m1, newdata = dat[1:5, ], type = "link", re_form = ~0)
expect_equivalent(p_0$estimate, p_na$estimate)
expect_equivalent(p_0$std.error, p_na$std.error)

# the random fields need the coordinates
expect_error(
    predictions(m1, newdata = datagrid(depth_scaled = 0, model = m1), re_form = "all", vcov = FALSE),
    pattern = "coordinate"
)


# slopes and comparisons against emmeans ---------------------------------------
# link scale: the slope of a linear term is its coefficient. marginaleffects
# averages over the observed factor levels and emmeans over equal weights, so
# the grid holds each level once.
em <- data.frame(emtrends(m2, ~1, var = "depth_scaled"))
nd <- datagrid(fsex = unique, model = m2)
s <- avg_slopes(m2, variables = "depth_scaled", type = "link", newdata = nd)
expect_equivalent(s$estimate, em$depth_scaled.trend, tolerance = 1e-5)
expect_equivalent(s$std.error, em$SE, tolerance = 1e-3)

# link scale: factor contrasts match emmeans (additive model)
m3 <- sdmTMB::sdmTMB(
    present ~ depth_scaled + fsex,
    data = dat,
    mesh = mesh,
    family = binomial(),
    spatial = "off"
)
cmp <- avg_comparisons(m3, variables = "fsex", type = "link")
pw <- data.frame(pairs(emmeans(m3, ~fsex), reverse = TRUE))
pw <- pw[pw$contrast %in% c("b - a", "c - a"), ]
expect_equivalent(cmp$estimate, pw$estimate, tolerance = 1e-5)
expect_equivalent(cmp$std.error, pw$SE, tolerance = 1e-3)

# response scale on a balanced grid: contrasts match emmeans regrid
cmp <- comparisons(m3, variables = "fsex", newdata = datagrid(depth_scaled = mean, model = m3), type = "response")
em <- data.frame(pairs(emmeans(m3, ~fsex, regrid = "response"), reverse = TRUE))
em <- em[em$contrast %in% c("b - a", "c - a"), ]
expect_equivalent(cmp$estimate, em$estimate, tolerance = 1e-5)
expect_equivalent(cmp$std.error, em$SE, tolerance = 1e-3)

# slopes on the response scale for the spatial model: exact derivative of exp(Xb)
s <- slopes(m1, variables = "depth_scaled", newdata = datagrid(depth_scaled = c(-1, 0, 1), fsex = "a", model = m1))
X <- cbind(1, c(-1, 0, 1), c(-1, 0, 1)^2, 0, 0)
b <- get_coef(m1)
dX <- cbind(0, 1, 2 * c(-1, 0, 1), 0, 0)
mu <- exp(X %*% b)
expect_equivalent(s$estimate, as.vector(mu * (dX %*% b)), tolerance = 1e-4)

# basic expectations
expect_predictions(m1, newdata = datagrid(fsex = c("a", "b", "c"), model = m1))
expect_slopes(m2, type = "link")
expect_comparisons(m3, type = "link")


# spatiotemporal fields ---------------------------------------------------------
dat_st <- subset(sdmTMB::pcod, year %in% c(2011, 2013))
dat_st$fyear <- factor(dat_st$year)
mesh_st <- sdmTMB::make_mesh(dat_st, c("X", "Y"), cutoff = 30)
m4 <- sdmTMB::sdmTMB(
    density ~ fyear + depth_scaled,
    data = dat_st,
    mesh = mesh_st,
    time = "year",
    family = sdmTMB::tweedie(link = "log"),
    spatial = "on",
    spatiotemporal = "iid"
)
nd <- datagrid(fyear = c("2011", "2013"), model = m4)
ref <- predict(m4, newdata = transform(nd, year = 2011), re_form = NA, se_fit = TRUE)
p <- predictions(m4, newdata = nd, type = "link")
expect_equivalent(p$estimate, ref$est, tolerance = 1e-5)
expect_equivalent(p$std.error, ref$est_se, tolerance = 1e-3)
em <- data.frame(emmeans(m4, ~fyear))
expect_equivalent(p$estimate, em$emmean, tolerance = 1e-5)
expect_equivalent(p$std.error, em$SE, tolerance = 1e-3)
p0 <- predictions(m4, newdata = nd, type = "link", re_form = ~0)
expect_equivalent(p0$estimate, p$estimate)

# `time` passed through a variable
time_col <- "year"
m4b <- sdmTMB::sdmTMB(
    density ~ fyear + depth_scaled,
    data = dat_st,
    mesh = mesh_st,
    time = time_col,
    family = sdmTMB::tweedie(link = "log"),
    spatial = "on",
    spatiotemporal = "iid"
)
expect_equivalent(
    avg_predictions(m4b, type = "link")$estimate,
    avg_predictions(m4, type = "link")$estimate,
    tolerance = 1e-5
)

# the time column as a factor predictor keeps its fitted class in `predict()`
m5 <- sdmTMB::sdmTMB(
    density ~ as.factor(year) + depth_scaled,
    data = dat_st,
    mesh = mesh_st,
    time = "year",
    family = sdmTMB::tweedie(link = "log"),
    spatial = "on",
    spatiotemporal = "iid"
)
nd <- datagrid(year = unique, model = m5)
p <- predictions(m5, newdata = nd, type = "link")
ref <- predict(m5, newdata = transform(nd, year = as.integer(as.character(year))), re_form = NA, se_fit = TRUE)
expect_equivalent(p$estimate, ref$est, tolerance = 1e-5)
expect_equivalent(p$std.error, ref$est_se, tolerance = 1e-3)

# a numeric time predictor: fitted years work, other values give a clear error
m6 <- sdmTMB::sdmTMB(
    density ~ I(year - 2012) + depth_scaled,
    data = dat_st,
    mesh = mesh_st,
    time = "year",
    family = sdmTMB::tweedie(link = "log"),
    spatial = "on",
    spatiotemporal = "iid"
)
nd <- datagrid(year = c(2011, 2013), model = m6)
p <- predictions(m6, newdata = nd, type = "link")
ref <- predict(m6, newdata = nd, re_form = NA, se_fit = TRUE)
expect_equivalent(p$estimate, ref$est, tolerance = 1e-5)
expect_equivalent(p$std.error, ref$est_se, tolerance = 1e-3)
expect_error(avg_slopes(m6, variables = "year"), pattern = "time variable")


# transformations evaluated on `newdata` ----------------------------------------
pb <- stats::poly(dat$depth_scaled, 2)
dat_p <- transform(dat, pd1 = pb[, 1], pd2 = pb[, 2])
m7 <- sdmTMB::sdmTMB(
    density ~ poly(depth_scaled, 2) + fsex,
    data = dat_p,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    spatial = "off"
)
m7b <- sdmTMB::sdmTMB(
    density ~ pd1 + pd2 + fsex,
    data = dat_p,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    spatial = "off"
)
nd <- datagrid(fsex = c("a", "b"), model = m7)
p <- predictions(m7, newdata = nd, type = "link")
basis <- stats::predict(pb, nd$depth_scaled)
ref <- predictions(m7b, newdata = data.frame(pd1 = basis[, 1], pd2 = basis[, 2], fsex = nd$fsex), type = "link")
expect_equivalent(p$estimate, ref$estimate, tolerance = 1e-4)
expect_equivalent(p$std.error, ref$std.error, tolerance = 1e-3)


# columns outside the fixed-effect formula ------------------------------------
m8 <- sdmTMB::sdmTMB(
    density ~ fsex,
    data = dat,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    dispformula = ~depth_scaled,
    spatial = "off"
)
p <- avg_predictions(m8, variables = "fsex", type = "link")
b <- coef(m8)
expect_equivalent(p$estimate, c(b[[1]], b[[1]] + b[[2]], b[[1]] + b[[3]]), tolerance = 1e-6)
m9 <- sdmTMB::sdmTMB(
    density ~ fsex,
    data = dat,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    spatial_varying = ~ 0 + depth_scaled,
    spatial = "on"
)
p <- avg_predictions(m9, variables = "fsex", type = "link")
b <- coef(m9)
expect_equivalent(p$estimate, c(b[[1]], b[[1]] + b[[2]], b[[1]] + b[[3]]), tolerance = 1e-6)


# offsets ----------------------------------------------------------------------
dat_o <- dat
dat_o$log_eff <- log(seq(0.5, 2, length.out = nrow(dat_o)))
m10 <- sdmTMB::sdmTMB(
    density ~ fsex + depth_scaled,
    data = dat_o,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    offset = "log_eff",
    spatial = "off"
)
p <- avg_predictions(m10)
expect_equivalent(p$estimate, mean(fitted(m10)), tolerance = 1e-5)
cmp <- avg_comparisons(m10, variables = "fsex", type = "link")
expect_equivalent(cmp$estimate, coef(m10)[2:3], tolerance = 1e-6)
# grids without the offset column hold it at its mean, as for `offset()` terms
nd <- datagrid(fsex = c("a", "b"), model = m10)
ref <- predict(m10, newdata = nd, offset = rep(mean(dat_o$log_eff), 2), type = "response")$est
expect_equivalent(predictions(m10, newdata = nd)$estimate, ref, tolerance = 1e-5)
expect_error(avg_comparisons(m10, variables = "fsex", offset = dat_o$log_eff), pattern = "offset")
# an offset vector cannot be matched to the rows of `newdata`
m11 <- sdmTMB::sdmTMB(
    density ~ fsex + depth_scaled,
    data = dat_o,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    offset = dat_o$log_eff,
    spatial = "off"
)
op <- options(marginaleffects_safe = TRUE, marginaleffects_warning_sdmTMB_offset = TRUE)
expect_warning(p <- predictions(m11, newdata = dat_o[1:3, ]), pattern = "offset vector")
options(op)
ref <- predict(m11, newdata = dat_o[1:3, ], offset = rep(mean(dat_o$log_eff), 3), type = "response")$est
expect_equivalent(p$estimate, ref, tolerance = 1e-5)


# bootstrap refits rebuild the mesh on the resampled rows -----------------------
set.seed(48103)
d <- dat[sample(nrow(dat), replace = TRUE), ]
p <- avg_predictions(m1, type = "link", vcov = FALSE)
r <- marginaleffects:::refit(p, data = d)
mr <- attr(r, "marginaleffects")@model
expect_equivalent(unname(as.matrix(mr$spde$loc_xy)), unname(as.matrix(d[, c("X", "Y")])))


# unsupported models ------------------------------------------------------------
m_delta <- sdmTMB::sdmTMB(
    density ~ depth_scaled,
    data = dat,
    mesh = mesh,
    family = sdmTMB::delta_gamma(),
    spatial = "off"
)
expect_error(predictions(m_delta, newdata = dat), pattern = "[Dd]elta")

dat_mf <- transform(dat, dist = rep(c("tw", "dg"), length.out = nrow(dat)))
m_multi <- sdmTMB::sdmTMB(
    density ~ depth_scaled,
    data = dat_mf,
    mesh = mesh,
    family = list(tw = sdmTMB::tweedie(), dg = sdmTMB::delta_gamma()),
    distribution_column = "dist",
    spatial = "off"
)
expect_error(predictions(m_multi, newdata = dat_mf[1:2, ]), pattern = "two linear predictors")

m_smooth <- sdmTMB::sdmTMB(
    density ~ s(depth_scaled, k = 4),
    data = dat,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    spatial = "off"
)
expect_error(predictions(m_smooth, newdata = dat), pattern = "smooth")

m_nl <- sdmTMB::sdmTMB(
    density ~ fsex,
    data = dat,
    mesh = sdmTMB::make_mesh(dat, c("X", "Y"), cutoff = 40),
    family = sdmTMB::tweedie(link = "log"),
    nonlocal_formula = ~ diffusion(depth_scaled),
    nonlocal_data = sdmTMB::qcs_grid,
    spatial = "off"
)
expect_error(predictions(m_nl, newdata = dat[1:2, ]), pattern = "nonlocal")

# standard errors that `vcov()` cannot provide; point estimates still work
pos <- subset(dat, density > 0)
m_mix <- sdmTMB::sdmTMB(
    density ~ depth_scaled,
    data = pos,
    mesh = sdmTMB::make_mesh(pos, c("X", "Y"), cutoff = 20),
    family = sdmTMB::gamma_mix(),
    spatial = "off"
)
expect_error(predictions(m_mix, newdata = pos[1:2, ]), pattern = "mixture")
p <- predictions(m_mix, newdata = pos[1:2, ], vcov = FALSE)
expect_equivalent(p$estimate, predict(m_mix, newdata = pos[1:2, ], re_form = NA, type = "response")$est)

cnt <- subset(transform(dat, count = round(density)), count > 0)
m_tnb <- sdmTMB::sdmTMB(
    count ~ depth_scaled,
    data = cnt,
    mesh = sdmTMB::make_mesh(cnt, c("X", "Y"), cutoff = 20),
    family = sdmTMB::truncated_nbinom2(),
    spatial = "off"
)
expect_error(predictions(m_tnb, newdata = cnt[1:3, ], type = "response"), pattern = "truncated_nbinom2")
p <- predictions(m_tnb, newdata = cnt[1:3, ], type = "link")
ref <- predict(m_tnb, newdata = cnt[1:3, ], re_form = NA, se_fit = TRUE)
expect_equivalent(p$std.error, ref$est_se, tolerance = 1e-3)

m_reml <- sdmTMB::sdmTMB(
    density ~ depth_scaled + fsex,
    data = dat,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    spatial = "on",
    reml = TRUE
)
expect_error(predictions(m_reml, newdata = dat[1:2, ]), pattern = "reml")
p <- predictions(m_reml, newdata = dat[1:2, ], vcov = FALSE)
expect_equivalent(p$estimate, predict(m_reml, newdata = dat[1:2, ], re_form = NA, type = "response")$est)

m_bp <- sdmTMB::sdmTMB(
    density ~ fsex + breakpt(depth_scaled),
    data = dat,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    spatial = "off"
)
expect_error(predictions(m_bp, newdata = dat[1:2, ]), pattern = "breakpt")


# Regression tests from the review of #1801 -----------------------------------
collect_warnings <- function(expr) {
    out <- character()
    withCallingHandlers(expr, warning = function(w) {
        out <<- c(out, conditionMessage(w))
        invokeRestart("muffleWarning")
    })
    out
}

set.seed(48103)
dg <- data.frame(x = 1:60, g = factor(rep(1:10, each = 6)), o = 0)
dg$y <- 2 + dg$x * 0.1 + rep(rnorm(10), each = 6) + rnorm(60)
m_ns <- sdmTMB::sdmTMB(y ~ x, data = dg, spatial = "off")

# simulation-based inference cannot bypass the guards
p <- predictions(m_mix, newdata = pos[1:2, ], type = "link", vcov = FALSE)
expect_error(inferences(p, method = "simulation", R = 20), pattern = "mixture")
p <- predictions(m_tnb, newdata = cnt[1:3, ], vcov = FALSE)
expect_error(inferences(p, method = "simulation", R = 20), pattern = "truncated_nbinom2")
p <- predictions(m_tnb, newdata = cnt[1:3, ], type = "link", vcov = FALSE)
expect_false(anyNA(inferences(p, method = "simulation", R = 20)$conf.low))

# the bootstrap is suggested only for models without random fields
expect_error(predictions(m_mix, newdata = pos[1:2, ]), pattern = "bootstrap")
msg <- tryCatch(predictions(m_reml, newdata = dat[1:2, ]), error = conditionMessage)
expect_false(grepl("bootstrap", msg))

# resampling warns when the model has random fields
op <- options(marginaleffects_safe = TRUE)
w <- collect_warnings(inferences(avg_predictions(m1, type = "link", vcov = FALSE), method = "boot", R = 2))
expect_true(any(grepl("random fields", w)))
w <- collect_warnings(inferences(avg_predictions(m_ns, vcov = FALSE), method = "boot", R = 2))
expect_false(any(grepl("random fields", w)))
options(op)

# models without spatial fields refit and predict without coordinates
b <- inferences(avg_predictions(m_ns, vcov = FALSE), method = "boot", R = 5)
expect_false(anyNA(b$conf.low))
p <- suppressWarnings(predictions(m_ns, newdata = dg[1:2, c("x", "y")], re_form = "all"))
expect_equivalent(p$estimate, predict(m_ns, newdata = dg[1:2, ], re_form = NULL)$est)

# weights: fwb refuses them, and refits explain why
dg$w <- rep(c(1, 10), each = 30)
m_w <- sdmTMB::sdmTMB(y ~ x, data = dg, spatial = "off", weights = dg$w)
expect_error(inferences(predictions(m_w, newdata = dg[1, ], vcov = FALSE), method = "fwb", R = 5), pattern = "weights")
expect_error(inferences(avg_predictions(m_w, vcov = FALSE), method = "boot", R = 5), pattern = "weights")

# barrier meshes cannot be rebuilt on new rows
m_bar <- m1
m_bar$spde$spde_barrier <- list()
expect_error(marginaleffects:::refit(avg_predictions(m_bar, vcov = FALSE), data = dat), pattern = "barrier")

# offsets: a zero training offset, and a column name held in a variable
m_o0 <- sdmTMB::sdmTMB(y ~ x, data = dg, spatial = "off", offset = "o")
nd <- transform(dg[1:3, ], o = 1:3)
expect_equivalent(predictions(m_o0, newdata = nd)$estimate, predict(m_o0, newdata = nd, offset = nd$o)$est)
dg$o2 <- seq(0, 1, length.out = 60)^2
off_col <- "o2"
m_ov <- sdmTMB::sdmTMB(y ~ x, data = dg, spatial = "off", offset = off_col)
nd <- transform(dg[1:3, ], o2 = 1:3)
expect_equivalent(predictions(m_ov, newdata = nd)$estimate, predict(m_ov, newdata = nd, offset = nd$o2)$est)

# IID random intercepts, and typed `NA`
m_iid <- sdmTMB::sdmTMB(y ~ x + (1 | g), data = dg, spatial = "off")
p_in <- predictions(m_iid, newdata = dg[1:3, ], re_form_iid = "all", vcov = FALSE)
expect_equivalent(p_in$estimate, predict(m_iid, newdata = dg[1:3, ], re_form_iid = NULL)$est)
p_out <- predictions(m_iid, newdata = dg[1:3, ], re_form_iid = NA_real_)
expect_equivalent(p_out$estimate, predict(m_iid, newdata = dg[1:3, ], re_form_iid = NA)$est)
expect_true(max(abs(p_in$estimate - p_out$estimate)) > 0.1)

# time: `extra_time` values are valid, fractional labels are not
dg$t <- rep(c(1L, 3L), 30)
m_xt <- suppressWarnings(sdmTMB::sdmTMB(
    y ~ x + t,
    data = dg,
    time = "t",
    spatial = "off",
    spatiotemporal = "off",
    extra_time = 2L
))
nd <- transform(dg[1:3, ], t = 2L)
expect_equivalent(predictions(m_xt, newdata = nd)$estimate, predict(m_xt, newdata = nd, re_form = NA)$est)
expect_error(predictions(m_xt, newdata = transform(dg[1:3, ], t = c("1.9", "3.1", "1.1"))), pattern = "time variable")

# a time column of another class when time is not a predictor
nd <- datagrid(fyear = "2011", model = m4)
p_chr <- predictions(m4, newdata = transform(nd, year = "2011"), type = "link")
p_int <- predictions(m4, newdata = transform(nd, year = 2011L), type = "link")
expect_equivalent(p_chr$estimate, p_int$estimate)

# the TMB backend
m_tmb <- sdmTMB::sdmTMB(
    density ~ depth_scaled + fsex,
    data = dat,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    spatial = "on",
    control = sdmTMB::sdmTMBcontrol(backend = "tmb")
)
p <- predictions(m_tmb, newdata = dat[1:3, ], type = "link")
ref <- predict(m_tmb, newdata = dat[1:3, ], re_form = NA, se_fit = TRUE)
expect_equivalent(p$estimate, ref$est, tolerance = 1e-5)
expect_equivalent(p$std.error, ref$est_se, tolerance = 1e-3)

# `time_varying` coefficients
m_tv <- sdmTMB::sdmTMB(
    density ~ 1,
    time_varying = ~ 0 + depth_scaled,
    data = dat_st,
    mesh = mesh_st,
    time = "year",
    family = sdmTMB::tweedie(link = "log"),
    spatial = "off",
    spatiotemporal = "off"
)
expect_error(predictions(m_tv), pattern = "time_varying")
