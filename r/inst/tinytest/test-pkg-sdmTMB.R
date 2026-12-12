source("helpers.R")
using("marginaleffects")

exit_if_not(requiet("sdmTMB"))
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
expect_equivalent(get_coef(set_coef(m1, get_coef(m1))), get_coef(m1))
expect_error(predictions(m1, vcov = "HC3"), pattern = "vcov")
expect_error(hypotheses(m1, vcov = "HC3"), pattern = "vcov")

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


# slopes and comparisons against emmeans ---------------------------------------
# link scale: the slope of a linear term is its coefficient
s <- avg_slopes(m2, variables = "depth_scaled", type = "link")
em <- data.frame(emtrends(m2, ~1, var = "depth_scaled"))
# averages over the observed factor levels; emmeans averages over equal weights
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
nd <- datagrid(fsex = c("a", "b", "c"), model = m3)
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
expect_predictions(m1, newdata = nd)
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


# unsupported models ------------------------------------------------------------
m_delta <- sdmTMB::sdmTMB(
    density ~ depth_scaled,
    data = dat,
    mesh = mesh,
    family = sdmTMB::delta_gamma(),
    spatial = "off"
)
expect_error(predictions(m_delta, newdata = dat), pattern = "[Dd]elta")

m_smooth <- sdmTMB::sdmTMB(
    density ~ s(depth_scaled, k = 4),
    data = dat,
    mesh = mesh,
    family = sdmTMB::tweedie(link = "log"),
    spatial = "off"
)
expect_error(predictions(m_smooth, newdata = dat), pattern = "smooth")
