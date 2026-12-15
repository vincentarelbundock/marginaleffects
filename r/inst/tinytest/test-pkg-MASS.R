# TODO: emtrends not clear what it computes for polr
source("helpers.R")
using("marginaleffects")

requiet("margins")
requiet("MASS")
requiet("broom")
requiet("emmeans")
tol <- 0.0001
tol_se <- 0.001

# Basic expectation tests
mod_simple <- MASS::rlm(mpg ~ wt + am, data = mtcars)
expect_slopes(mod_simple)
expect_predictions(mod_simple)
expect_hypotheses(mod_simple)
expect_comparisons(mod_simple)

# MASS::rlm delegates prediction to predict.lm after refreshing its weighted
# QR decomposition, so its cached matrix and analytic Jacobian are linear.
mod_rlm_analytic <- MASS::rlm(
    mpg ~ wt * factor(cyl) + splines::ns(hp, 3),
    data = mtcars
)
newdata <- mtcars[1:12, , drop = FALSE]
X <- marginaleffects:::get_model_matrix(mod_rlm_analytic, newdata)
expect_equivalent(
    drop(X %*% coef(mod_rlm_analytic)),
    as.numeric(predict(mod_rlm_analytic, newdata = newdata))
)
cmp_rlm_analytic <- avg_comparisons(
    mod_rlm_analytic,
    variables = "wt",
    by = "am",
    wts = "cyl",
    hypothesis = matrix(c(1, -1), ncol = 1)
)
old_option <- options(marginaleffects_analytic_jacobian = FALSE)
cmp_rlm_fallback <- avg_comparisons(
    mod_rlm_analytic,
    variables = "wt",
    by = "am",
    wts = "cyl",
    hypothesis = matrix(c(1, -1), ncol = 1)
)
options(old_option)
expect_equivalent(
    components(cmp_rlm_analytic, "jacobian"),
    components(cmp_rlm_fallback, "jacobian"),
    tolerance = 1e-5
)

# glm.nb returns an ordinary GLM-shaped fit and inherits predict.glm(). Check
# both the linear predictor and the negative-binomial response derivative.
mod_nb_analytic <- suppressWarnings(MASS::glm.nb(
    carb ~ wt * factor(cyl) + splines::ns(hp, 2),
    data = mtcars
))
X <- marginaleffects:::get_model_matrix(mod_nb_analytic, newdata)
expect_equivalent(
    drop(X %*% coef(mod_nb_analytic)),
    as.numeric(predict(mod_nb_analytic, newdata = newdata, type = "link"))
)
pred_nb_analytic <- predictions(
    mod_nb_analytic,
    newdata = newdata,
    type = "response"
)
old_option <- options(marginaleffects_analytic_jacobian = FALSE)
pred_nb_fallback <- predictions(
    mod_nb_analytic,
    newdata = newdata,
    type = "response"
)
options(old_option)
expect_equivalent(pred_nb_analytic$estimate, pred_nb_fallback$estimate)
expect_equivalent(
    components(pred_nb_analytic, "jacobian"),
    components(pred_nb_fallback, "jacobian"),
    tolerance = 1e-5
)

cmp_nb_analytic <- avg_comparisons(
    mod_nb_analytic,
    variables = "wt",
    by = "am",
    wts = "cyl",
    hypothesis = matrix(c(1, -1), ncol = 1),
    type = "response"
)
old_option <- options(marginaleffects_analytic_jacobian = FALSE)
cmp_nb_fallback <- avg_comparisons(
    mod_nb_analytic,
    variables = "wt",
    by = "am",
    wts = "cyl",
    hypothesis = matrix(c(1, -1), ncol = 1),
    type = "response"
)
options(old_option)
expect_equivalent(
    components(cmp_nb_analytic, "jacobian"),
    components(cmp_nb_fallback, "jacobian"),
    tolerance = 1e-5
)

assign("mass_fd_calls", 0L, envir = .GlobalEnv)
suppressMessages(invisible(utils::capture.output(
    trace(
        "get_jacobian_fdforward",
        where = asNamespace("marginaleffects"),
        tracer = quote({
            .GlobalEnv$mass_fd_calls <- .GlobalEnv$mass_fd_calls + 1L
        }),
        print = FALSE
    )
)))
tryCatch(
    {
        avg_comparisons(mod_rlm_analytic, variables = "wt")
        avg_comparisons(mod_nb_analytic, variables = "wt", type = "response")
        expect_equal(.GlobalEnv$mass_fd_calls, 0L)

        old_option <- options(marginaleffects_analytic_jacobian = FALSE)
        tryCatch(
            avg_comparisons(mod_nb_analytic, variables = "wt", type = "response"),
            finally = options(old_option)
        )
        expect_equal(.GlobalEnv$mass_fd_calls, 1L)
    },
    finally = {
        suppressMessages(invisible(utils::capture.output(
            untrace(
                "get_jacobian_fdforward",
                where = asNamespace("marginaleffects")
            )
        )))
        rm("mass_fd_calls", envir = .GlobalEnv)
    }
)

### marginaleffects
# rlm: marginaleffects: vs. margins vs. emmeans
dat <- mtcars
model <- MASS::rlm(mpg ~ hp + drat, dat)
expect_slopes(model, n_unique = 1)

# margins
mfx <- slopes(model)
mar <- margins(model, unit_ses = TRUE)
expect_true(expect_margins(mfx, mar, verbose = TRUE, tolerance = tol_se))

# emmeans
mfx <- slopes(model, newdata = datagrid(drat = 3.9, hp = 110)) |> dplyr::arrange(term)
em1 <- emmeans::emtrends(model, ~hp, "hp", at = list(hp = 110, drat = 3.9))
em2 <- emmeans::emtrends(model, ~drat, "drat", at = list(hp = 110, drat = 3.9))
em1 <- tidy(em1)
em2 <- tidy(em2)
expect_equivalent(mfx$estimate[2], em1$hp.trend)
expect_equivalent(mfx$std.error[2], em1$std.error, tolerance = .002)
expect_equivalent(mfx$estimate[1], em2$drat.trend)
expect_equivalent(mfx$std.error[1], em2$std.error, tolerance = .002)

# glm.nb: marginaleffects: vs. margins vs. emmeans
model <- suppressWarnings(MASS::glm.nb(carb ~ wt + factor(cyl), data = mtcars))

# margins does not support unit-level standard errors
mar <- margins(model)
mfx <- slopes(model)
expect_margins(mfx, mar, se = FALSE)


# margins: standard errors at mean gradient
mfx_tid <- avg_slopes(model)
mar_tid <- tidy(mar)[, c("term", "estimate", "std.error")]
mar_tid <- setNames(mar_tid, c("term", "mar_estimate", "mar_std.error"))
tmp <- merge(mfx_tid, mar_tid)
expect_equivalent(tmp$estimate, tmp$mar_estimate, tolerance = .0001)
expect_equivalent(tmp$std.error, tmp$mar_std.error, tolerance = .001)

# emmeans::emtrends
mfx <- slopes(model, newdata = datagrid(wt = 2.6, cyl = 4), type = "link")
em <- emtrends(model, ~wt, "wt", at = list(wt = 2.6, cyl = 4))
em <- tidy(em)
expect_equivalent(mfx$estimate[mfx$term == "wt"], em$wt.trend)
expect_equivalent(mfx$std.error[mfx$term == "wt"], em$std.error, tolerance = 1e-3)

# emmeans contrasts
mfx <- slopes(model, type = "link", newdata = datagrid(wt = 3, cyl = 4))
em <- emmeans(model, specs = "cyl")
em <- emmeans::contrast(em, method = "revpairwise", at = list(wt = 3, cyl = 4))
em <- tidy(em)
expect_equivalent(mfx$estimate[mfx$contrast == "6 - 4"], em$estimate[em$contrast == "cyl6 - cyl4"])
expect_equivalent(mfx$std.error[mfx$contrast == "6 - 4"], em$std.error[em$contrast == "cyl6 - cyl4"], tolerance = 1e-4)
expect_equivalent(mfx$estimate[mfx$contrast == "8 - 4"], em$estimate[em$contrast == "cyl8 - cyl4"])
expect_equivalent(mfx$std.error[mfx$contrast == "8 - 4"], em$std.error[em$contrast == "cyl8 - cyl4"], tolerance = 1e-4)


# glm.nb: marginaleffects: vs. Stata
stata <- readRDS(testing_path("stata/stata.rds"))$mass_glm_nb
model <- suppressWarnings(
    MASS::glm.nb(carb ~ wt + factor(cyl), data = mtcars)
)
mfx <- avg_slopes(model)
stata$contrast <- ifelse(stata$term == "factor(cyl)6", "6 - 4", "")
stata$contrast <- ifelse(stata$term == "factor(cyl)8", "8 - 4", stata$contrast)
stata$term <- ifelse(grepl("cyl", stata$term), "cyl", stata$term)
mfx <- merge(mfx, stata)
expect_equivalent(mfx$estimate, mfx$dydxstata, tolerance = .0001)
expect_equivalent(mfx$std.error, mfx$std.errorstata, tolerance = .001)

# polr: marginaleffects: vs. Stata
# Hess=TRUE otherwise breaks in the test environment via MASS:::vcov() -> update()
stata <- readRDS(testing_path("stata/stata.rds"))[["MASS_polr_01"]]
dat <- read.csv(testing_path("stata/databases/MASS_polr_01.csv"))
mod <- MASS::polr(factor(y) ~ x1 + x2, data = dat, Hess = TRUE)
mfx <- avg_slopes(mod, type = "probs")
mfx <- merge(mfx, stata)
expect_equivalent(mfx$estimate, mfx$dydxstata, tolerance = .01)
expect_equivalent(mfx$std.error, mfx$std.errorstata, tolerance = .01)
expect_slopes(mod, type = "probs")


# bugs stay dead: polr with 1 row newdata
# Hess=TRUE otherwise breaks in the test environment via MASS:::vcov() -> update()
dat <- read.csv(testing_path("stata/databases/MASS_polr_01.csv"))
dat$y <- factor(dat$y)
mod <- MASS::polr(y ~ x1, data = dat, Hess = TRUE)
mfx <- slopes(mod, type = "probs", newdata = datagrid(x1 = 0))
expect_inherits(mfx, "marginaleffects")


# marginaleffects vs. emmeans
# skip_if_not_installed("emmeans", minimum_version = "1.7.1.9")
# Hess=TRUE otherwise breaks in the test environment via MASS:::vcov() -> update()
dat <- read.csv(testing_path("stata/databases/MASS_polr_01.csv"))
dat$y <- factor(dat$y)
mod <- MASS::polr(y ~ x1 + x2, data = dat, Hess = TRUE)
em <- emmeans::emtrends(mod, ~y, var = "x1", mode = "prob", at = list(x1 = 0, x2 = 0))
em <- tidy(em)
mfx <- slopes(mod, newdata = datagrid(x1 = 0, x2 = 0), type = "probs", variables = "x1")
expect_equivalent(mfx$estimate, em$x1.trend, tolerance = .01)
expect_equivalent(mfx$std.error, em$std.error, tolerance = .01)


### predictions

# polr: predictions: no validity
mod <- MASS::polr(factor(gear) ~ mpg + factor(cyl), data = mtcars, Hess = TRUE)
pred <- suppressMessages(predictions(mod, type = "probs"))
expect_predictions(mod, type = "probs")
# bugs stay dead
expect_true(all(c("rowid", "estimate", "std.error", "group") %in% colnames(pred)))


# glm.nb: predictions: no validity
model <- suppressWarnings(MASS::glm.nb(carb ~ wt + factor(cyl), data = mtcars))
pred <- predictions(model)
expect_predictions(model, se = FALSE)


# rlm: predictions: no validity
model <- MASS::rlm(mpg ~ hp + drat, mtcars)
pred <- predictions(model)
expect_predictions(model, n_row = nrow(mtcars))
pred <- predictions(model, newdata = head(mtcars))
expect_predictions(model, newdata = head(mtcars), n_row = 6)

### marginalmeans

# glm.nb: marginalmeans: vs. emmeans
dat <- mtcars
dat$cyl <- as.factor(dat$cyl)
dat$am <- as.logical(dat$am)
dat <- dat
model <- suppressWarnings(MASS::glm.nb(carb ~ am + cyl, data = dat))
mm <- predictions(model, type = "link", by = "cyl", newdata = datagrid(grid_type = "balanced"))
ti <- mm |> dplyr::arrange(cyl)
em <- tidy(emmeans::emmeans(model, "cyl"))
expect_equivalent(ti$estimate, em$estimate)
expect_equivalent(ti$std.error, em$std.error, tolerance = 1e-4)

# rlm: marginalmeans: vs. emmeans
dat <- mtcars
dat$cyl <- as.factor(dat$cyl)
dat$am <- as.logical(dat$am)
model <- MASS::rlm(mpg ~ cyl + am, dat)
ti <- predictions(model, by = "cyl", newdata = datagrid(grid_type = "balanced")) |> dplyr::arrange(cyl)
em <- tidy(emmeans::emmeans(model, "cyl"))
expect_equivalent(ti$estimate, em$estimate)
expect_equivalent(ti$std.error, em$std.error, tolerance = 1e-4)


# glmmPQL

# glmmPQL: no validity
requiet("lme4") # glmmPQL fails when lme4 is not installed
tmp <- bacteria
tmp$week_bin <- tmp$week > 2
mod <- glmmPQL(
    y ~ trt + week_bin,
    random = ~ 1 | ID,
    family = binomial,
    verbose = FALSE,
    data = tmp
)
expect_slopes(mod, type = "link", n_unique = 1)
expect_slopes(mod, type = "response")
expect_predictions(mod)

# emtrends
em <- emmeans::emtrends(mod, ~week_bin, "week_bin", at = list(week_bin = 0))
em <- tidy(em)
mfx <- slopes(mod, newdata = datagrid(week_bin = 0), type = "link")
expect_equivalent(mfx$estimate[3], em$week_bin.trend)
expect_equivalent(mfx$std.error[3], em$std.error, tolerance = .01)


# bugs stay dead: character regressor with categorical outcome
dat <- mtcars
dat$cyl <- as.character(dat$cyl)
dat <- dat
mod <- polr(factor(gear) ~ cyl, data = dat, Hess = TRUE)
# not clear why this generates a warning only on CI
tid <- suppressMessages(avg_slopes(mod, type = "probs"))
expect_equivalent(nrow(tid), 6)


# polr: average predictions by group against Stata
mod <- polr(factor(gear) ~ hp, data = mtcars, Hess = TRUE)
p <- suppressMessages(avg_predictions(mod, type = "probs"))
expect_equivalent(
    p$estimate,
    c(.4933237, .363384, .1432922),
    tolerance = tol
)
expect_equivalent(
    p$std.error,
    c(.0867256, .0838539, .0591208),
    tolerance = tol_se
)

# Predictive margins                              Number of obs     =         32
# Model VCE    : OIM

# 1._predict   : Pr(gear==1), predict(pr outcome(1))
# 2._predict   : Pr(gear==2), predict(pr outcome(2))
# 3._predict   : Pr(gear==3), predict(pr outcome(3))

# ------------------------------------------------------------------------------
#              |            Delta-method
#              |     Margin   Std. Err.      z    P>|z|     [95% Conf. Interval]
# -------------+----------------------------------------------------------------
#     _predict |
#           1  |   .4933237   .0867256     5.69   0.000     .3233448    .6633027
#           2  |    .363384   .0838539     4.33   0.000     .1990335    .5277346
#           3  |   .1432922   .0591208     2.42   0.015     .0274175    .2591669

# polr: marginalmeans vs. emmeans
k <- mtcars
k$vs <- as.factor(k$vs)
k$am <- as.logical(k$am)
mod <- suppressWarnings(MASS::polr(factor(gear) ~ vs + am, data = k, Hess = TRUE))
# TODO: emmeans seems broken at the moment
# em <- emmeans(mod, specs = "am", type = "response")
# em <- tidy(em)
mm <- predictions(mod, by = "am", type = "probs", newdata = datagrid(grid_type = "balanced"))
expect_equivalent(nrow(mm), 6)


# Issue #896: polr returns mean of binary instead of median
mtcars$gear <- as.factor(mtcars$gear)
mod <- polr(
    gear ~ mpg + cyl + vs,
    data = mtcars,
    method = "probit",
    Hess = TRUE
)
p <- predictions(mod, newdata = "median", type = "probs")
expect_true(all(p$vs == 0))


# polr with an offset: `predict.polr()` ignores the offset when `newdata` is
# supplied, so the estimates were wrong. These models are rejected.
dat_off <- mtcars
set.seed(1)
dat_off$off <- rnorm(nrow(dat_off), 0, 0.5)
mod_off <- polr(factor(gear) ~ mpg + offset(off), data = dat_off, Hess = TRUE)
expect_error(predictions(mod_off, vcov = FALSE), pattern = "offset")
expect_error(avg_comparisons(mod_off), pattern = "offset")
expect_error(avg_predictions(mod_off, vcov = "unconditional"), pattern = "offset")
expect_error(get_predict(mod_off, newdata = head(dat_off)), pattern = "offset")
# `hypotheses()` on the model tests its coefficients, without predictions.
expect_inherits(hypotheses(mod_off), "hypotheses")
