source("helpers.R")
using("marginaleffects")


# Bug stay dead: Issue 55
# Error: Argument 1 must have names.
# vab: possibly caused by a version of `emmeans` < 1.6.3
dat <- get_dataset("penguins", "palmerpenguins")
dat$large_penguin <- ifelse(dat$body_mass_g > median(dat$body_mass_g, na.rm = TRUE), 1, 0)
mod <- glm(large_penguin ~ bill_length_mm + flipper_length_mm + species, data = dat, family = binomial)
mfx <- slopes(mod, variables = "species")
expect_inherits(mfx, "data.frame")
expect_true(nrow(mfx) > 0)
expect_true(ncol(mfx) > 0)


# Hernan & Robins replication: bug would not detect `as.factor()` in formula()
nhefs <- get_dataset("nhefs", "causaldata")
f <- wt82_71 ~
    qsmk +
    sex +
    race +
    age +
    I(age * age) +
    factor(education) +
    smokeintensity +
    I(smokeintensity * smokeintensity) +
    smokeyrs +
    I(smokeyrs * smokeyrs) +
    as.factor(exercise) +
    as.factor(active) +
    wt71 +
    I(wt71 * wt71) +
    I(qsmk * smokeintensity)

fit <- glm(f, data = nhefs)
pre <- predictions(fit, newdata = nhefs)
mfx <- slopes(fit, newdata = nhefs)
cmp <- comparisons(fit, newdata = nhefs)
expect_inherits(pre, "predictions")
expect_inherits(cmp, "comparisons")
expect_inherits(mfx, "marginaleffects")


# Issue 372: reserved variable names
dat <- mtcars
dat$group <- dat$am
mod <- lm(mpg ~ group, data = dat)
expect_error(comparisons(mod), pattern = "forbidden")
mod <- lm(mpg ~ group + hp, data = dat)
expect_error(comparisons(mod), pattern = "forbidden")


# Issue #556
set.seed(12345)
n = 500
x = sample(1:3, n, replace = TRUE)
y = rnorm(n)
z = ifelse(x + y + rlogis(n) > 1.5, 1, 0)
dat = data.frame(x = factor(x), y = y, z = z)
dat <- dat

m1 = glm(z ~ x + y, family = binomial, data = dat)
nd <- datagrid(model = m1, y = seq(-2.5, 2.5, by = 0.25))
p1 <- predictions(m1, newdata = nd, type = "link")
p2 <- as.data.frame(predict(m1, newdata = nd, se.fit = TRUE))

expect_equal(p1$estimate, p2$fit, tolerance = 1e-6)
expect_equal(p1$std.error, p2$se.fit, tolerance = 1e-6)

set.seed(12345)
n = 60
x = sample(1:3, n, replace = TRUE)
z = ifelse(x + rlogis(n) > 1.5, 1, 0)
dat = data.frame(x = factor(x), z = z)
dat <- dat

m2 = glm(z ~ I(x == 2) + I(x == 3), family = binomial, data = dat)

p1 <- predictions(m2, type = "link")
p2 <- predictions(m2, newdata = dat, type = "link")
p3 <- as.data.frame(predict(m2, se.fit = TRUE, type = "link"))

expect_equal(p1$estimate, p3$fit, tolerance = 1e-6)
expect_equal(p1$std.error, p3$se.fit, tolerance = 1e-6)
expect_equal(p2$estimate, p3$fit, tolerance = 1e-6)
expect_equal(p2$std.error, p3$se.fit, tolerance = 1e-6)


# Issue #671
dta <- data.frame(
    lab = sample(0:1, size = 1000, replace = T),
    age_group = sample(c("old", "young"), size = 1000, replace = TRUE)
)
mod <- lm(lab ~ age_group, dta)
mfx <- avg_slopes(mod)
expect_equivalent(nrow(mfx), 1)
expect_true("young - old" %in% mfx$contrast)


# Issue #697
dat <- data.frame(
    outcome = rbinom(n = 100, size = 1, prob = 0.35),
    var_binom = as.factor(rbinom(n = 100, size = 1, prob = 0.2)),
    var_cont = rnorm(n = 100, mean = 10, sd = 7),
    group = sample(letters[1:4], size = 100, replace = TRUE),
    groups = sample(letters[1:4], size = 100, replace = TRUE)
)

m1 <- glm(
    outcome ~ var_binom + var_cont + group,
    data = dat,
    family = binomial()
)
expect_error(avg_slopes(m1), pattern = "forbidden")
expect_error(avg_slopes(m1, variables = "var_cont"), pattern = "forbidden")

dat$group <- NULL
m2 <- glm(
    outcome ~ var_binom + var_cont + groups,
    data = dat,
    family = binomial()
)
expect_inherits(avg_slopes(m2), "slopes")
expect_inherits(avg_slopes(m2, variables = "var_cont"), "slopes")

# Issue #723
dat <- data.frame(
    rbind(
        c(10., "A", "AU"),
        c(20., "A", "AU"),
        c(30., "A", "AU"),
        c(20., "B", "AU"),
        c(30., "B", "AU"),
        c(40., "B", "AU"),
        c(10., "B", "NZ"),
        c(20., "B", "NZ"),
        c(30., "B", "NZ"),
        c(20., "A", "NZ"),
        c(30., "A", "NZ"),
        c(40., "A", "NZ")
    )
)
colnames(dat) <- c("y", "treatment", "country")
mod <- lm(y ~ treatment * country, dat)
cmp <- comparisons(mod, variables = "treatment", by = "country")
expect_inherits(cmp, "comparisons")
expect_equivalent(nrow(cmp), 2)
expect_equivalent(
    cmp$estimate[cmp$country == "AU"],
    coef(mod)["treatmentB"]
)
expect_equivalent(
    cmp$estimate[cmp$country == "NZ"],
    coef(mod)["treatmentB"] + coef(mod)["treatmentB:countryNZ"]
)


# Issue #1005
d1 <- d2 <- mtcars
d2[["horse power"]] <- d2$hp
m1 <- lm(mpg ~ hp, data = d1)
m2 <- lm(mpg ~ `horse power`, data = d2)
p1 <- plot_predictions(m1, condition = "hp", draw = FALSE)
p2 <- plot_predictions(m2, condition = "horse power", draw = FALSE) |> suppressWarnings()
expect_equivalent(p1$estimate, p2$estimate)
expect_equivalent(p1$std.error, p2$std.error)


# Issue #1230
mod <- lm(mpg ~ 1, mtcars)
p <- avg_predictions(mod)
expect_false(is.na(p$estimate))
expect_error(avg_slopes(mod), "no valid predictor")
expect_error(avg_comparisons(mod), "no valid predictor")


# Issue #1660: avg_slopes() should not strip data.table class
dt <- data.table::data.table(x = rnorm(1000))
dt[, y := 4 + x + rnorm(1000)]
mod <- lm(data = dt, y ~ x)
avg_slopes(mod, variables = "x")
expect_true(data.table::is.data.table(dt))


# Issue #1744: warn when coefficients are NA (rank deficiency)
options(marginaleffects_safe = TRUE)
options(marginaleffects_rank_deficient = TRUE)
set.seed(42)
n <- 30
dat <- data.frame(
    arm = rep(c("control", "A", "A", "B", "B"), each = n),
    dose = rep(c("none", "low", "high", "low", "high"), each = n))
dat$y <- rnorm(nrow(dat))
dat$arm <- factor(dat$arm, levels = c("control", "A", "B"))
dat$dose <- factor(dat$dose, levels = c("none", "low", "high"))
mod <- lm(y ~ arm * dose, data = dat)
expect_warning(avg_predictions(mod, vcov = FALSE), pattern = "order of factor levels")
# once per session
expect_silent(avg_comparisons(mod, vcov = FALSE))
options(marginaleffects_rank_deficient = TRUE)
expect_warning(avg_comparisons(mod, vcov = FALSE), pattern = "order of factor levels")
options(marginaleffects_rank_deficient = TRUE)
options(marginaleffects_safe = FALSE)


# ---------------------------------------------------------------------------
# External review 2026-08: uncertainty machinery on the analytic Jacobian path
# ---------------------------------------------------------------------------

# Mixed-scale predictions: the comparison-stage derivative must stay exact
# when predictions span many orders of magnitude. A shared probe step scaled
# to the largest prediction used to overstep the smallest ones and corrupt
# ratio-type standard errors by orders of magnitude, silently.
set.seed(7)
n_span <- 300
dat_span <- data.frame(x = runif(n_span, -7, 7), z = rbinom(n_span, 1, 0.5))
dat_span$y <- rpois(n_span, exp(0.5 + 0.95 * dat_span$x + 0.3 * dat_span$z))
mod_span <- glm(y ~ x + z, data = dat_span, family = poisson)
for (cmp_fun in c("ratio", "lift", "lnratio")) {
    old <- options(marginaleffects_analytic_jacobian = TRUE)
    a <- comparisons(mod_span, variables = "z", comparison = cmp_fun)
    options(marginaleffects_analytic_jacobian = FALSE)
    b <- comparisons(mod_span, variables = "z", comparison = cmp_fun)
    options(old)
    expect_equal(components(a, "jacobian_method"), "analytic", info = cmp_fun)
    expect_equal(a$std.error, b$std.error, tolerance = 1e-5, info = cmp_fun)
}

# A custom comparison closure must fall back to the numeric path: probing
# arbitrary code cannot prove the structure the composition would rely on.
old <- options(marginaleffects_analytic_jacobian = TRUE)
cmp_custom <- comparisons(
    mod_span,
    variables = "z",
    comparison = function(hi, lo) hi - lo
)
options(old)
expect_equal(components(cmp_custom, "jacobian_method"), "numeric")

# User-supplied vcov matrices with permuted names are aligned everywhere:
# reported standard errors, the vcov() extractor, and stored slots.
mod_perm <- lm(mpg ~ hp + wt, data = mtcars)
V_perm <- vcov(mod_perm)
V_perm <- V_perm[rev(rownames(V_perm)), rev(colnames(V_perm))]
cmp_named <- comparisons(mod_perm, variables = c("hp", "wt"), newdata = "mean")
cmp_permuted <- comparisons(
    mod_perm,
    variables = c("hp", "wt"),
    newdata = "mean",
    vcov = V_perm
)
expect_equivalent(cmp_named$std.error, cmp_permuted$std.error)
expect_equivalent(diag(vcov(cmp_named)), diag(vcov(cmp_permuted)))
V_bad <- vcov(mod_perm)
dimnames(V_bad) <- list(c("a", "b", "c"), c("a", "b", "c"))
expect_error(
    comparisons(mod_perm, variables = "hp", newdata = "mean", vcov = V_bad),
    pattern = "names do not match"
)

# Simulation-based Wald tests subtract the stored null hypothesis value and
# never a hard-coded zero.
set.seed(1)
sim_got <- inferences(
    hypotheses(
        avg_comparisons(mod_perm, variables = "hp", comparison = "ratio"),
        hypothesis = "b1 = 1"
    ),
    method = "simulation",
    R = 200,
    conf_type = "wald"
)
sim_stored_null <- components(sim_got, "hypothesis_null")
if (!isTRUE(checkmate::check_number(sim_stored_null))) {
    sim_stored_null <- 0
}
expect_equivalent(
    sim_got$statistic,
    (sim_got$estimate - sim_stored_null) / sim_got$std.error
)
# A scalar numeric `hypothesis` stores a nonzero null; the simulation
# statistic must subtract it, not test against zero.
set.seed(1)
sim_null1 <- inferences(
    avg_comparisons(mod_perm, variables = "hp", comparison = "ratio", hypothesis = 1),
    method = "simulation",
    R = 200,
    conf_type = "wald"
)
expect_equivalent(
    sim_null1$statistic,
    (sim_null1$estimate - 1) / sim_null1$std.error
)

# Inferential quantities are unavailable for a constant estimand.
cmp_zero <- comparisons(
    mod_perm,
    variables = c("hp", "wt"),
    newdata = "mean",
    hypothesis = matrix(c(0, 0), ncol = 1)
)
expect_true(is.na(cmp_zero$std.error))
expect_true(is.na(cmp_zero$conf.low))
expect_true(is.na(cmp_zero$conf.high))

# Stata's vce(robust) is HC1.
expect_equivalent(
    marginaleffects:::get_vcov(mod_perm, vcov = "stata"),
    sandwich::vcovHC(mod_perm, type = "HC1")
)

# Formula offsets are detected for models which store no $offset component.
if (requireNamespace("quantreg", quietly = TRUE)) {
    mod_rq_offset <- quantreg::rq(mpg ~ hp + offset(wt), data = mtcars, tau = 0.5)
    expect_true(marginaleffects:::model_has_effective_offset(mod_rq_offset))
    mod_rq_plain <- quantreg::rq(mpg ~ hp, data = mtcars, tau = 0.5)
    expect_false(marginaleffects:::model_has_effective_offset(mod_rq_plain))
}

# Richardson accepts its real `side` argument.
expect_silent(
    comparisons(
        mod_perm,
        variables = "hp",
        newdata = "mean",
        numderiv = list("richardson", side = 1)
    )
)

# A joint-test name matching zero or several estimates errors instead of
# silently building a wrong restriction row. (These labels match nothing:
# the comparison names carry contrast suffixes.)
cmp_joint <- comparisons(mod_perm, variables = c("hp", "wt"), newdata = "mean")
expect_error(
    hypotheses(cmp_joint, joint = c("hp", "hp")),
    pattern = "exactly one"
)


# Issue #1748: `stats::predict()` fails when `qr$qr` is deleted from the fit to
# save memory. Linear predictions do not need a QR decomposition, so the model
# matrix path produces the same estimates.
options(marginaleffects_rank_deficient = TRUE)
dat <- mtcars
dat$hp2 <- dat$hp + 2
mod <- lm(mpg ~ hp + hp2, data = dat)
stripped <- mod
stripped$qr$qr <- NULL
for (FUN in list(avg_predictions, avg_comparisons, avg_slopes)) {
    known <- suppressWarnings(FUN(mod, vcov = FALSE))
    unknown <- suppressWarnings(FUN(stripped, vcov = FALSE))
    expect_equivalent(known$estimate, unknown$estimate)
}

mod <- glm(am ~ hp + hp2, data = dat, family = binomial())
stripped <- mod
stripped$qr$qr <- NULL
for (ty in c("response", "link")) {
    known <- suppressWarnings(avg_predictions(mod, type = ty, vcov = FALSE))
    unknown <- suppressWarnings(avg_predictions(stripped, type = ty, vcov = FALSE))
    expect_equivalent(known$estimate, unknown$estimate)
}
known <- suppressWarnings(avg_comparisons(mod, vcov = FALSE))
unknown <- suppressWarnings(avg_comparisons(stripped, vcov = FALSE))
expect_equivalent(known$estimate, unknown$estimate)

# unrelated `predict()` failures still report their own cause
expect_error(
    predictions(mod, newdata = data.frame(zzz = 1)),
    pattern = "object 'hp' not found"
)
options(marginaleffects_rank_deficient = TRUE)

# get_coef() must label the precision parameter the way get_vcov() does, so a
# user-supplied variance-covariance matrix is accepted. betareg names the lone
# precision coefficient "(phi)" when the model has no precision formula, and
# prefixing it again produced "(phi)_(phi)".
requiet("betareg")
data("GasolineYield", package = "betareg")
mod <- betareg::betareg(yield ~ batch + temp, data = GasolineYield)
expect_equal(names(get_coef(mod)), colnames(get_vcov(mod)))
expect_inherits(
    avg_slopes(mod, variables = "temp", vcov = stats::vcov(mod)),
    "slopes"
)
# a precision formula gives the precision coefficients ordinary names, and
# those must still be prefixed
mod <- betareg::betareg(yield ~ batch + temp | temp, data = GasolineYield)
expect_equal(names(get_coef(mod)), colnames(get_vcov(mod)))


# Zero or missing weights poisoned the redundant re-aggregation of comparison
# estimates the `*avgwts` functions had already collapsed: each (term,
# contrast) group survived as a single row carrying the stale unit-level
# weight of its first source row, and re-averaging that lone row by a zero
# weight is 0/0 = NaN. Zero weights are routine (ATT/matching), and the
# failure depended on which row happened to sort first.
set.seed(1024)
n <- 40
dat <- data.frame(
    x = rnorm(n),
    f = factor(rep(c("u", "v"), n / 2))
)
dat$y <- rbinom(n, 1, plogis(dat$x))
dat$w <- c(0, runif(n - 1, .5, 1)) # zero weight on the first row
mod <- glm(y ~ x + f, family = binomial, data = dat)
cmp <- avg_comparisons(mod, wts = dat$w)
expect_false(anyNA(cmp$estimate))
expect_false(anyNA(cmp$std.error))
# the aggregate must equal the weighted mean of the unit-level comparisons
uni <- comparisons(mod, wts = dat$w)
for (i in seq_len(nrow(cmp))) {
    idx <- uni$term == cmp$term[i] & uni$contrast == cmp$contrast[i]
    expect_equivalent(
        cmp$estimate[i],
        stats::weighted.mean(uni$estimate[idx], dat$w[uni$rowid][idx])
    )
}


# An affine hypothesis -- linear plus a constant -- was not promoted to an
# exact contrast matrix, so its derivative came from a finite-difference probe
# through the hypothesis arithmetic. A large additive constant cancels the
# probe catastrophically: "b1 + 1e16 = 0" reported SE = 0 with full
# confidence. The derivative of an affine map does not depend on the
# constant, so the SE must equal the unhypothesized one exactly.
mod <- lm(mpg ~ hp + wt, mtcars)
for (analytic in c(TRUE, FALSE)) {
    options(marginaleffects_analytic_jacobian = analytic)
    base <- predictions(mod, newdata = "mean")
    aff <- predictions(mod, newdata = "mean", hypothesis = "b1 + 1e16 = 0")
    expect_equivalent(aff$estimate, base$estimate + 1e16)
    expect_equivalent(aff$std.error, base$std.error, tolerance = 1e-10)
    aff2 <- predictions(mod, newdata = "mean", hypothesis = "b1 + 1e8 = 0")
    expect_equivalent(aff2$std.error, base$std.error, tolerance = 1e-10)
    # nonzero right-hand side is the same affine map
    aff3 <- predictions(mod, newdata = "mean", hypothesis = "b1 = 5")
    expect_equivalent(aff3$estimate, base$estimate - 5)
    expect_equivalent(aff3$std.error, base$std.error, tolerance = 1e-10)
}
options(marginaleffects_analytic_jacobian = TRUE)


# Policy: a genuine singleton group whose only member has zero weight is an
# undefined weighted mean and must stay NaN. Only rows the comparison stage
# already collapsed carry a group-total weight into further aggregation.
d0 <- data.frame(y = c(1, 2), x = c(0, 1), g = c("a", "b"), w = c(0, 1))
m0 <- lm(y ~ x, d0)
p0 <- avg_predictions(m0, newdata = d0, by = "g", wts = "w", vcov = FALSE)
expect_true(is.nan(p0$estimate[p0$g == "a"]))
expect_equivalent(p0$estimate[p0$g == "b"], 2)


# The centering hypothesis shortcuts must not materialize their dense n x n
# operators; their structured pullback must equal the dense algebra exactly
# (here: the same contrast supplied as an explicit block-diagonal matrix),
# and end-to-end standard errors must agree with the numeric path.
dense_block <- function(shortcut, n) {
    if (shortcut == "meandev") {
        diag(n) - matrix(1 / n, n, n)
    } else {
        H <- diag(n) - matrix(1 / (n - 1), n, n)
        diag(H) <- 1
        H
    }
}
dat_pb <- transform(mtcars, cyl = factor(cyl), am = factor(am))
mod_pb <- lm(mpg ~ hp + cyl * am, data = dat_pb)
base_pb <- avg_predictions(mod_pb, by = c("cyl", "am"))
for (shortcut in c("meandev", "meanotherdev")) {
    # columns of the explicit matrix follow the grouped output order
    H <- matrix(0, nrow(base_pb), nrow(base_pb))
    ord <- integer(0)
    for (g in sort(unique(as.character(base_pb$am)))) {
        idx <- which(as.character(base_pb$am) == g)
        H[idx, idx] <- t(dense_block(shortcut, length(idx)))
        ord <- c(ord, idx)
    }
    H <- H[, ord, drop = FALSE]
    form <- stats::as.formula(paste("~", shortcut, "| am"))
    a <- avg_predictions(mod_pb, by = c("cyl", "am"), hypothesis = form)
    b <- avg_predictions(mod_pb, by = c("cyl", "am"), hypothesis = H)
    expect_equivalent(a$estimate, b$estimate)
    expect_equivalent(a$std.error, b$std.error, tolerance = 1e-10)
}
dat <- transform(mtcars, cyl = factor(cyl))
mod <- glm(am ~ mpg + cyl, family = binomial, data = dat)
for (shortcut in list(~meandev, ~meanotherdev)) {
    a <- avg_predictions(mod, by = "cyl", hypothesis = shortcut)
    expect_equal(components(a, "jacobian_method"), "analytic")
    options(marginaleffects_analytic_jacobian = FALSE)
    b <- avg_predictions(mod, by = "cyl", hypothesis = shortcut)
    options(marginaleffects_analytic_jacobian = TRUE)
    expect_equivalent(a$estimate, b$estimate)
    expect_equivalent(a$std.error, b$std.error, tolerance = 1e-6)
}


# Deep review (2026-09): user-supplied `vcov` matrix covering only a subset
# of the coefficients must error instead of treating the missing ones as constants
mod <- glm(am ~ hp + wt, mtcars, family = binomial)
expect_error(
    avg_comparisons(mod, variables = "hp", vcov = vcov(mod)[1:2, 1:2]),
    pattern = "coefficient"
)
# a `vcov` function that raises an error must not silently fall back to the default
expect_error(
    avg_comparisons(mod, variables = "hp", vcov = function(m) stop("boom")),
    pattern = "boom"
)
# a `vcov` function that returns something other than a matrix must error
# instead of silently falling back to the model's default covariance matrix
expect_error(
    get_vcov(mod, vcov = stats::coef),
    pattern = "must return a matrix"
)

# Deep review (2026-09): `by=` merge must join on row identifiers, not on
# internal column names such as `predicted`
dat <- transform(mtcars, cyl = factor(cyl), gear = factor(gear))
dat$predicted <- fitted(lm(mpg ~ hp * cyl + wt, dat))
mod <- lm(mpg ~ hp * cyl + wt, dat)
cmp <- avg_comparisons(mod, variables = "hp", by = "cyl", vcov = FALSE)
manual <- tapply(comparisons(mod, variables = "hp", vcov = FALSE)$estimate, dat$cyl, mean)
expect_equal(nrow(cmp), 3)
expect_equivalent(cmp$estimate, as.numeric(manual))

# Deep review (2026-09): `"all"` contrasts must not depend on which
# categorical variable happens to come first in the model
mod <- lm(mpg ~ hp + cyl + gear, dat)
expect_equal(nrow(avg_comparisons(mod, variables = list(cyl = "all"), vcov = FALSE)), 9)
expect_equal(nrow(avg_comparisons(mod, variables = list(gear = "all"), vcov = FALSE)), 9)

# Deep review (2026-09): `multcomp` must respect the hypothesis null and direction
if (requiet("multcomp")) {
    mod <- lm(mpg ~ hp + wt + factor(cyl), mtcars)
    p <- avg_predictions(mod, by = "gear")
    r1 <- hypotheses(p, hypothesis = ratio ~ pairwise)
    r2 <- hypotheses(p, hypothesis = ratio ~ pairwise, multcomp = "holm")
    expect_equivalent(r2$p.value, p.adjust(r1$p.value, "holm"), tolerance = 1e-6)
    h1 <- hypotheses(mod, hypothesis = c("hp <= 0", "wt <= 0"))
    h2 <- hypotheses(mod, hypothesis = c("hp <= 0", "wt <= 0"), multcomp = "holm")
    expect_equivalent(h2$p.value, p.adjust(h1$p.value, "holm"), tolerance = 1e-6)
}

# Deep review (2026-09): `factor(x, levels = ...)` in a formula must be
# recognized as an in-formula factor so `datagrid()` fills it with a level
set.seed(4)
dd <- data.frame(y = rnorm(40), z = rnorm(40), x = sample(c(1L, 10L), 40, TRUE))
mod <- lm(y ~ z + factor(x, levels = c(10, 1)), dd)
expect_true(datagrid(model = mod, z = 0)$x %in% c(1, 10))
expect_false(anyNA(predictions(mod, newdata = datagrid(z = 0))$estimate))

# Deep review (2026-09): user-supplied `newdata` must not be converted to a
# data.table by reference (happened when it already had a `rowid` column)
mod <- lm(mpg ~ hp + wt, mtcars)
nd <- datagrid(model = mod, hp = 1:3)
invisible(predictions(mod, newdata = nd))
expect_false(inherits(nd, "data.table"))
p <- predictions(mod, newdata = datagrid(hp = c(100, 150)))
invisible(predictions(mod, newdata = p))
expect_inherits(p, "predictions")

# Deep review (2026-09): bootstrap refit with a `weights=` vector that is
# not a column of the data would silently pair resampled rows with the
# original weights; must error clearly. Column weights keep working.
wvec <- mtcars$carb
mod <- lm(mpg ~ hp + wt, data = mtcars, weights = wvec)
expect_error(
    inferences(avg_predictions(mod, by = "cyl"), method = "boot", R = 5),
    pattern = "weights"
)
mod <- lm(mpg ~ hp + wt, data = mtcars, weights = carb)
expect_inherits(
    inferences(avg_predictions(mod, by = "cyl"), method = "boot", R = 5),
    "predictions"
)

# Deep review (2026-09): split conformal half-width must be the
# ceiling((n + 1) * conf_level)-th smallest calibration score, and the
# score must use the transformed response when the formula transforms it
set.seed(1)
dtr <- data.frame(x = rnorm(200))
dtr$y <- 1 + 2 * dtr$x + rnorm(200)
dtr$w <- exp(dtr$y)
dcal <- data.frame(x = rnorm(22))
dcal$y <- 1 + 2 * dcal$x + rnorm(22)
dcal$w <- exp(dcal$y)
mod <- lm(y ~ x, dtr)
o <- inferences(
    predictions(mod, newdata = dtr[1:5, ], conf_level = 0.9),
    method = "conformal_split",
    data_calib = dcal
)
d <- sort(abs(dcal$y - predict(mod, newdata = dcal)))[ceiling(23 * 0.9)]
expect_equivalent(o$pred.high - o$estimate, rep(d, 5))
expect_equivalent(o$estimate - o$pred.low, rep(d, 5))
modlog <- lm(log(w) ~ x, dtr)
o2 <- inferences(
    predictions(modlog, newdata = dtr[1:5, ], conf_level = 0.9),
    method = "conformal_split",
    data_calib = dcal
)
expect_equivalent(o2$pred.high - o2$estimate, rep(d, 5))


# Deep review (2026-09), batch 2

# numeric `variables=` data frame / function: honour `lo`/`hi` column names
mod <- lm(mpg ~ hp + wt + factor(cyl), mtcars)
expected <- unname(10 * coef(mod)["hp"])
a <- avg_comparisons(mod, variables = list(hp = data.frame(hi = mtcars$hp + 10, lo = mtcars$hp)), vcov = FALSE)
b <- avg_comparisons(mod, variables = list(hp = function(x) data.frame(high = x + 10, low = x)), vcov = FALSE)
d <- avg_comparisons(mod, variables = list(hp = function(x) data.table::data.table(lo = x, hi = x + 10)), vcov = FALSE)
expect_equivalent(a$estimate, expected)
expect_equivalent(b$estimate, expected)
expect_equivalent(d$estimate, expected)

# logical variables: honour user-supplied contrast specifications
dat <- transform(mtcars, am = as.logical(am))
mod <- lm(mpg ~ hp + am, dat)
ref <- avg_comparisons(mod, variables = "am", vcov = FALSE)$estimate
expect_equivalent(avg_comparisons(mod, variables = list(am = c(FALSE, TRUE)), vcov = FALSE)$estimate, ref)
expect_equivalent(avg_comparisons(mod, variables = list(am = c(TRUE, FALSE)), vcov = FALSE)$estimate, -ref)
expect_equivalent(avg_comparisons(mod, variables = list(am = "revreference"), vcov = FALSE)$estimate, -ref)

# counterfactual datagrid with `by=`: rowidcf identifies the original row
mod <- lm(mpg ~ hp + wt, mtcars)
d <- datagrid(model = mod, hp = c(1, 2), by = "cyl", grid_type = "counterfactual")
expect_equal(nrow(d), 64)
expect_equal(length(unique(d$rowidcf)), 32)

# fwb: refit on modeldata, so NA rows and function-local data work
if (requiet("fwb")) {
    dat <- mtcars
    dat$hp[c(1, 5)] <- NA
    mna <- lm(mpg ~ hp + wt, data = dat)
    expect_inherits(inferences(avg_predictions(mna, by = "cyl"), method = "fwb", R = 10), "predictions")
    fit_in_fun <- function() {
        dd <- mtcars
        lm(mpg ~ hp + wt, data = dd)
    }
    expect_inherits(inferences(avg_predictions(fit_in_fun(), by = "cyl"), method = "fwb", R = 10), "predictions")
}

# backtransform: NaN bounds must not crash; bad transform output must error
mod <- lm(mpg ~ hp + wt, mtcars)
cmp <- suppressWarnings(avg_comparisons(mod, variables = "wt", transform = log))
expect_true(is.nan(cmp$conf.low) || is.na(cmp$conf.low))
expect_error(predictions(mod, newdata = head(mtcars, 3), transform = function(x) x[1]), pattern = "length")

# plot: fivenum labels which collide at 2 digits must not crash
set.seed(1)
dd <- data.frame(y = rnorm(100), x = rnorm(100), z = 10 + runif(100) / 10)
mod <- lm(y ~ x * z, dd)
p <- plot_predictions(mod, condition = c("x", "z"), draw = FALSE)
expect_equal(length(unique(p$z)), 5)

# newdata = "median" with a logical predictor
set.seed(3)
dat <- data.frame(y = rnorm(40), x = rnorm(40), lg = sample(c(TRUE, FALSE), 40, TRUE))
mod <- lm(y ~ x + lg, dat)
expect_inherits(predictions(mod, newdata = "median"), "predictions")

# mice: newdata = datagrid() works with `mira` objects
if (requiet("mice")) {
    dat <- mtcars
    dat$hp[c(2, 7)] <- NA
    imp <- mice::mice(dat, m = 3, printFlag = FALSE, seed = 1)
    fit <- with(imp, lm(mpg ~ hp + wt))
    p <- predictions(fit, newdata = datagrid(hp = c(100, 200)))
    expect_equal(nrow(p), 2)
}

# datagrid(response=) is honoured
mod <- lm(mpg ~ hp + wt, mtcars)
expect_false("mpg" %in% names(datagrid(model = mod, hp = 1, response = FALSE)))
expect_true("mpg" %in% names(datagrid(model = mod, hp = 1, response = TRUE)))
expect_true("mpg" %in% names(datagrid(model = mod, hp = 1, response = TRUE, grid_type = "balanced")))

# unnamed user vcov matrix: warn, since it is multiplied positionally
mod <- glm(am ~ hp + wt, mtcars, family = binomial)
options(marginaleffects_safe = TRUE)
expect_warning(avg_comparisons(mod, variables = "hp", vcov = unname(vcov(mod))), pattern = "names")
options(marginaleffects_safe = FALSE)

# df vector is rejected when estimates are aggregated
mod <- lm(mpg ~ hp + wt, mtcars)
expect_error(avg_predictions(mod, df = seq_len(32)), pattern = "df")
expect_error(predictions(mod, newdata = mtcars[c(1, 3, 5), ], by = "cyl", df = c(1, 100, 1000)), pattern = "df")
# df = NULL is accepted
expect_inherits(avg_predictions(mod, df = NULL), "predictions")

# joint: single string tries an exact match before regex; no match errors clearly
mod <- lm(mpg ~ hp + wt + factor(cyl), mtcars)
j <- hypotheses(mod, joint = "factor(cyl)6")
expect_equal(j$df1, 1)
expect_error(hypotheses(mod, joint = "nonexistent_term"), pattern = "match")

# equivalence bounds must be ordered
expect_error(hypotheses(mod, hypothesis = "wt = 0", equivalence = c(-2, -4)), pattern = "equivalence")

# hypothesis function returning nothing must error, not return 0 rows
expect_error(hypotheses(mod, hypothesis = function(x) x$estimate[1] / x$estimate[2]), pattern = "hypothesis")

# multcomp = "bonferroni" reports Bonferroni confidence intervals
if (requiet("multcomp")) {
    h <- hypotheses(mod, multcomp = "bonferroni")
    k <- nrow(h)
    q <- qnorm(1 - 0.025 / k)
    expect_equivalent(h$conf.low, h$estimate - q * h$std.error, tolerance = 1e-6)
    expect_equivalent(h$conf.high, h$estimate + q * h$std.error, tolerance = 1e-6)
}

# print(style = "tinytable") keeps Term/Comparison information as notes
if (requiet("tinytable")) {
    x <- comparisons(lm(mpg ~ hp * wt, mtcars), variables = "hp")
    tab <- print(x, style = "tinytable")
    notes <- unlist(tab@notes)
    expect_true(any(grepl("Term: hp", notes)))
    expect_true(any(grepl("Comparison", notes)))
}

# points= / rug= with a cbind() response
set.seed(2)
dd3 <- data.frame(s = rbinom(50, 10, .5), x = rnorm(50))
dd3$f <- 10 - dd3$s
mb <- glm(cbind(s, f) ~ x, family = binomial, dd3)
p <- plot_predictions(mb, condition = "x", points = 0.5, rug = TRUE)
expect_inherits(ggplot2::ggplot_build(p), "ggplot_built")

# get_mode ignores NA; datagrid(by=) warns on NA groups; tukey/grid expand integer columns
nd <- data.frame(y = rnorm(10), g = c(rep(NA, 4), rep("a", 3), rep("b", 3)), x = rnorm(10))
expect_true(datagrid(newdata = nd)$g %in% c("a", "b"))
nd <- mtcars
nd$cyl[1:3] <- NA
options(marginaleffects_safe = TRUE)
expect_warning(datagrid(newdata = nd, by = "cyl"), pattern = "missing")
options(marginaleffects_safe = FALSE)
set.seed(3)
dat <- data.frame(y = rnorm(40), x = rnorm(40), hp = sample(1:4, 40, TRUE), bin = sample(0:1, 40, TRUE))
mod <- lm(y ~ x + hp + bin, dat)
g <- predictions(mod, newdata = "grid")
expect_true(length(unique(g$hp)) > 1)
expect_equal(length(unique(g$bin)), 2)
t <- predictions(mod, newdata = "tukey")
expect_true(length(unique(t$hp)) > 1)

# expect_margins() must not pass vacuously on NA references
mod <- glm(am ~ hp + wt, family = binomial, data = mtcars)
res <- slopes(mod, variables = "hp")
fake <- data.frame(dydx_hp = rep(NA_real_, 32), SE_dydx_hp = NA_real_)
flag <- isTRUE(as.logical(marginaleffects:::expect_margins(res, fake, se = TRUE)))
expect_false(flag)


# Issue #1768: padding rows shared one rowid, so `newdata` columns were
# dropped for models with a `group` column, and `by` silently pruned them
if (requiet("nnet")) {
    dat_1768 <- transform(mtcars, gear = factor(gear), am_f = factor(am))
    mod_1768 <- nnet::multinom(gear ~ mpg + am_f, data = dat_1768, trace = FALSE)
    grid_1768 <- datagrid(mpg = c(15, 25), am_f = "0", model = mod_1768)
    p <- predictions(mod_1768, newdata = grid_1768, type = "probs")
    expect_true(all(c("mpg", "am_f") %in% colnames(p)))
    expect_equal(nrow(p), 6)
    p <- predictions(mod_1768, newdata = grid_1768, by = c("group", "mpg"), type = "probs")
    expect_equal(nrow(p), 6)
    expect_true("mpg" %in% colnames(p))
}

# Issue #1768: brms strips `_` from response names, so datagrid() kept the
# response in the grid
if (requiet("brms")) {
    mod_1768_brms <- readRDS(testing_path("modelarchive/data/brms_categorical_underscore.rds"))
    nd <- datagrid(model = mod_1768_brms, mpg = c(15, 25))
    expect_false("gear_f" %in% colnames(nd))
    p <- predictions(mod_1768_brms, newdata = datagrid(mpg = c(15, 25)))
    expect_true("mpg" %in% colnames(p))
    expect_equal(nrow(p), 6)
}


# Issue #1771: `by` variables named Predicted, SE, CI_low, or CI_high were
# renamed to estimate, std.error, conf.low, conf.high and overwrote the output
dat_1771 <- mtcars
dat_1771$SE <- factor(dat_1771$cyl)
dat_1771$Predicted <- factor(dat_1771$am)
dat_1771$CI_low <- factor(dat_1771$vs)
dat_1771$CI_high <- factor(dat_1771$gear)
dat_1771$grp <- factor(dat_1771$cyl)
mod_1771 <- lm(mpg ~ SE + Predicted + CI_low + CI_high + hp, data = dat_1771)
mod_1771_ref <- lm(mpg ~ grp + Predicted + CI_low + CI_high + hp, data = dat_1771)
for (v in c("SE", "Predicted", "CI_low", "CI_high")) {
    p <- avg_predictions(mod_1771, by = v)
    expect_true(v %in% colnames(p), info = v)
    expect_true(is.numeric(p$estimate), info = v)
    expect_true(is.numeric(p$std.error), info = v)
    expect_false(anyNA(p$conf.low), info = v)
}
p <- avg_predictions(mod_1771, by = "SE")
p_ref <- avg_predictions(mod_1771_ref, by = "grp")
expect_equivalent(p$estimate, p_ref$estimate)
expect_equivalent(p$std.error, p_ref$std.error)
expect_equivalent(p$conf.low, p_ref$conf.low)


# `hypotheses(x)` stripped the class of `x` by reference (data.table::setDT)
mod <- lm(mpg ~ hp * wt + factor(cyl), data = mtcars)
x <- avg_comparisons(mod, variables = "hp", by = "cyl")
hypotheses(x)
expect_inherits(x, "comparisons")
hypotheses(x, multcomp = "holm")
expect_inherits(x, "comparisons")


# `inferences(method = "fwb")` failed with a `newdata` holding other rows than
# the model data, raised an error with `wts`, and weighted the averaging by the
# model weights when the point estimate is unweighted
if (requireNamespace("fwb", quietly = TRUE) && packageVersion("fwb") > "0.5.0") {
    old <- options(marginaleffects_fwb_newdata_fixed = TRUE, marginaleffects_safe = TRUE)

    # model weights are not used in the averaging unless `wts = TRUE`
    modw <- lm(mpg ~ hp * wt + factor(cyl), mtcars, weights = qsec)
    set.seed(48103)
    x <- suppressWarnings(inferences(avg_comparisons(modw, variables = "hp"), method = "fwb", R = 20))
    set.seed(48103)
    y <- suppressWarnings(inferences(avg_comparisons(modw, variables = "hp", wts = TRUE), method = "fwb", R = 20))
    expect_false(isTRUE(all.equal(x$std.error, y$std.error)))

    # rows of the model data in `newdata` reweight the averaging, without
    # warning: another order, a subset, a counterfactual grid
    fixed_warning <- function(expr) {
        msgs <- character()
        out <- withCallingHandlers(expr, warning = function(w) {
            msgs <<- c(msgs, conditionMessage(w))
            invokeRestart("muffleWarning")
        })
        list(out = out, fixed = any(grepl("treated as fixed", msgs)))
    }
    fwb_draws <- function(x) as.numeric(attr(x, "marginaleffects")@draws)
    mod <- lm(mpg ~ hp * wt + factor(cyl), mtcars)
    set.seed(48103)
    ref <- suppressWarnings(inferences(avg_comparisons(mod, variables = "hp"), method = "fwb", R = 20))
    set.seed(48103)
    x <- fixed_warning(inferences(avg_comparisons(mod, variables = "hp", newdata = mtcars[32:1, ]), method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_equivalent(x$out$std.error, ref$std.error)

    # subset: same draws as a bootstrap which reweights the treated rows.
    # `mtcars` holds two rows which are identical on the model variables.
    mod <- lm(mpg ~ hp * am, mtcars)
    stat <- function(data, w) {
        b <- coef(lm(mpg ~ hp * am, data = data, weights = w))
        g <- b[["am"]] + b[["hp:am"]] * data$hp
        k <- data$am == 1
        sum(w[k] * g[k]) / sum(w[k])
    }
    set.seed(48103)
    ref <- fwb::fwb(mtcars, stat, R = 20, verbose = FALSE)
    set.seed(48103)
    x <- fixed_warning(inferences(avg_comparisons(mod, variables = "am", newdata = subset(mtcars, am == 1)), method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_equivalent(fwb_draws(x$out), as.numeric(ref$t))
    set.seed(48103)
    x <- fixed_warning(inferences(avg_comparisons(mod, variables = "am", newdata = subset(am == 1)), method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_equivalent(fwb_draws(x$out), as.numeric(ref$t))

    # counterfactual grid: each copy of a row gets the weight of that row
    stat <- function(data, w) {
        fit <- lm(mpg ~ hp * am, data = data, weights = w)
        p0 <- predict(fit, transform(data, am = 0))
        p1 <- predict(fit, transform(data, am = 1))
        c(sum(w * p0), sum(w * p1)) / sum(w)
    }
    set.seed(48103)
    ref <- fwb::fwb(mtcars, stat, R = 20, verbose = FALSE)
    set.seed(48103)
    x <- fixed_warning(inferences(avg_predictions(mod, variables = "am"), method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_equivalent(fwb_draws(x$out), as.numeric(t(ref$t)))
    set.seed(48103)
    x <- fixed_warning(inferences(
        avg_predictions(mod, newdata = datagrid(am = 0:1, grid_type = "counterfactual"), by = "am"),
        method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_equivalent(fwb_draws(x$out), as.numeric(t(ref$t)))

    # a matrix column in the model data does not break the row matching
    dat <- mtcars
    dat$P <- poly(dat$hp, 2)
    mod_p <- lm(mpg ~ P + wt, dat)
    x <- fixed_warning(inferences(avg_predictions(mod_p), method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_true(all(is.finite(x$out$std.error)))

    # other rows: model refit, averaging fixed, with a warning. Rows are
    # compared exactly.
    mod <- lm(mpg ~ hp * wt + factor(cyl), mtcars)
    nd <- transform(mtcars, hp = hp + 1e-9)
    set.seed(1024)
    x <- fixed_warning(inferences(avg_comparisons(mod, variables = "hp", newdata = nd), method = "fwb", R = 20))
    expect_true(x$fixed)
    expect_equivalent(x$out$estimate, avg_comparisons(mod, variables = "hp", newdata = nd)$estimate)
    expect_true(all(is.finite(x$out$std.error)))
    expect_true(all(x$out$std.error > 0))
    options(marginaleffects_fwb_newdata_fixed = TRUE)
    x <- fixed_warning(inferences(avg_comparisons(mod, variables = "hp", newdata = datagrid(cyl = c(4, 6))), method = "fwb", R = 20))
    expect_true(x$fixed)
    expect_true(all(is.finite(x$out$std.error)))

    # no averaging, no warning
    options(marginaleffects_fwb_newdata_fixed = TRUE)
    x <- fixed_warning(inferences(predictions(mod, newdata = datagrid(cyl = c(4, 6))), method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_true(all(is.finite(x$out$std.error)))

    # user `wts` are honoured, over the model data and over another `newdata`
    set.seed(1024)
    dat <- transform(mtcars, w = runif(32))
    mod <- lm(mpg ~ hp * wt, data = dat)
    ref <- avg_comparisons(mod, variables = "hp", wts = "w")
    x <- suppressWarnings(inferences(avg_comparisons(mod, variables = "hp", wts = "w"), method = "fwb", R = 20))
    expect_equivalent(x$estimate, ref$estimate)
    expect_true(all(is.finite(x$std.error)))
    x <- suppressWarnings(inferences(avg_comparisons(mod, variables = "hp", wts = dat$w), method = "fwb", R = 20))
    expect_equivalent(x$estimate, ref$estimate)
    expect_true(all(is.finite(x$std.error)))
    nd <- subset(dat, cyl == 4)
    ref <- avg_comparisons(mod, variables = "hp", newdata = nd, wts = "w")
    x <- suppressWarnings(inferences(avg_comparisons(mod, variables = "hp", newdata = nd, wts = "w"), method = "fwb", R = 20))
    expect_equivalent(x$estimate, ref$estimate)
    expect_true(all(is.finite(x$std.error)))

    options(old)
}


# `vcov = "unconditional"` with `newdata = subset(...)` failed when the model
# data held duplicated rows: a subset's `rowid` restarts at 1, and the value
# matcher refuses duplicated rows. The rows of a `subset()` call are now traced
# back to the model data, so the result matches the subgroup of `by`. PR #1793.
set.seed(1)
dat_dup <- mtcars[c(1:32, 1:10), c("am", "hp", "wt", "vs")]
dat_dup <- dat_dup[sample(nrow(dat_dup)), ]
rownames(dat_dup) <- NULL
mod_dup <- suppressWarnings(glm(vs ~ am * hp + wt, data = dat_dup, family = binomial))
ref <- avg_comparisons(mod_dup, variables = "hp", by = "am", vcov = "unconditional")
ref <- ref[ref$am == 1, ]
att <- avg_comparisons(mod_dup, variables = "hp", newdata = subset(am == 1), vcov = "unconditional")
expect_equivalent(att$estimate, ref$estimate, tolerance = 1e-10)
expect_equivalent(att$std.error, ref$std.error, tolerance = 1e-10)

# The row map does not modify a data.table by reference.
dt_dup <- data.table::as.data.table(dat_dup)
mod_dt <- suppressWarnings(glm(vs ~ am * hp + wt, data = dt_dup, family = binomial))
att_dt <- avg_comparisons(mod_dt, variables = "hp", newdata = subset(am == 1), vcov = "unconditional")
expect_equivalent(att_dt$std.error, ref$std.error, tolerance = 1e-10)
expect_equal(colnames(dt_dup), c("am", "hp", "wt", "vs"))

# `inferences(method = "fwb")` maps the rows of the subset to their rows in the
# model data.
mfx_att <- attr(att, "marginaleffects")
idx <- marginaleffects:::fwb_row_index(mfx_att)
expect_equivalent(dat_dup[idx, c("am", "hp", "wt", "vs")], as.data.frame(mfx_att@newdata)[, c("am", "hp", "wt", "vs")])

# Aggregating scalar comparisons over a group with an infinite weight errored
# with "missing value where TRUE/FALSE needed" because Inf / Inf is NaN.
# The group should get zero influence.
n_agg <- 5
phi_agg <- matrix(rnorm(2 * n_agg), n_agg, 2)
agg <- list(n = 1L, weighted = TRUE, blocks = list(list(
    idx = matrix(1:2, ncol = 1), w = matrix(c(Inf, 1), ncol = 1), cols = list(1L))))
out <- marginaleffects:::get_unconditional_aggregate_phi(
    agg, base_est = c(1, 2), rowid = c(NA_integer_, NA_integer_), n = n_agg, base_phi = phi_agg)
expect_equivalent(out, matrix(0, n_agg, 1))


# `inferences(method = "fwb")` after `newdata = subset(...)` on a factor treated
# the averaging as fixed, and failed with `wts`. `predictions()` pads `newdata`
# with a row for each factor level the subset lacks, and those rows are not
# rows of the model data. The other rows now reweight the averaging.
if (requireNamespace("fwb", quietly = TRUE) && packageVersion("fwb") > "0.5.0") {
    old <- options(marginaleffects_fwb_newdata_fixed = TRUE)
    set.seed(1)
    dat_pad <- transform(mtcars, cyl = factor(cyl), uw = runif(32, 0.5, 2))
    mod_pad <- lm(mpg ~ hp + cyl, dat_pad)
    p <- avg_predictions(mod_pad, newdata = subset(cyl == "4"))
    expect_false(any(attr(p, "marginaleffects")@newdata$rowid < 0))

    # same draws as a bootstrap which reweights the rows of the subset
    stat <- function(data, w) {
        fit <- lm(mpg ~ hp + cyl, data = data, weights = w)
        k <- data$cyl == "4"
        sum(w[k] * predict(fit, data)[k]) / sum(w[k])
    }
    set.seed(48103)
    ref <- fwb::fwb(dat_pad, stat, R = 20, verbose = FALSE)
    set.seed(48103)
    x <- fixed_warning(inferences(p, method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_equivalent(fwb_draws(x$out), as.numeric(ref$t))
    expect_equivalent(x$out$estimate, p$estimate)
    set.seed(48103)
    x <- fixed_warning(inferences(
        avg_predictions(mod_pad, newdata = subset(dat_pad, cyl == "4")),
        method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_equivalent(fwb_draws(x$out), as.numeric(ref$t))

    # with `by`
    stat <- function(data, w) {
        fit <- lm(mpg ~ hp + cyl, data = data, weights = w)
        pred <- predict(fit, data)
        sapply(0:1, function(a) {
            k <- data$cyl != "8" & data$am == a
            sum(w[k] * pred[k]) / sum(w[k])
        })
    }
    set.seed(48103)
    ref <- fwb::fwb(dat_pad, stat, R = 20, verbose = FALSE)
    set.seed(48103)
    x <- fixed_warning(inferences(
        avg_predictions(mod_pad, newdata = subset(cyl != "8"), by = "am"),
        method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_equivalent(fwb_draws(x$out), as.numeric(t(ref$t)))

    # with `wts`
    stat <- function(data, w) {
        fit <- lm(mpg ~ hp + cyl, data = data, weights = w)
        k <- data$cyl == "4"
        sum(w[k] * data$uw[k] * predict(fit, data)[k]) / sum(w[k] * data$uw[k])
    }
    set.seed(48103)
    ref <- fwb::fwb(dat_pad, stat, R = 20, verbose = FALSE)
    set.seed(48103)
    x <- fixed_warning(inferences(
        avg_predictions(mod_pad, newdata = subset(cyl == "4"), wts = "uw"),
        method = "fwb", R = 20))
    expect_false(x$fixed)
    expect_equivalent(fwb_draws(x$out), as.numeric(ref$t))

    options(old)
}


# Issue #1803: refit() attached rows excluded from estimation (subset, NA)
m <- lm(mpg ~ wt, mtcars, subset = cyl == 4)
x <- avg_predictions(m)
expect_equivalent(refit(x, data = mtcars)$estimate, x$estimate)
expect_equal(nrow(refit(predictions(m), data = mtcars)), 11L)
# explicit newdata is preserved
expect_equal(nrow(refit(predictions(m), data = mtcars, newdata = mtcars)), 32L)
# missing response under na.exclude
d <- mtcars
d$mpg[1] <- NA
m <- lm(mpg ~ wt, d, na.action = na.exclude)
x <- avg_predictions(m)
expect_equivalent(refit(x, data = d)$estimate, x$estimate)
# duplicated (bootstrap-style) rows are kept when all are used in fitting
d <- mtcars[c(1, 1, 2:32), ]
x <- avg_predictions(lm(mpg ~ wt, mtcars))
r <- refit(x, data = d)
expect_equal(nrow(components(r, "modeldata")), 33L)
expect_equivalent(r$estimate, mean(fitted(lm(mpg ~ wt, d))))
# duplicated rows combined with a subset
d <- mtcars[c(3, 3, 1:32), ]
m <- lm(mpg ~ wt, d, subset = cyl == 4)
x <- avg_predictions(m)
expect_equivalent(x$estimate, mean(fitted(m)))
expect_equivalent(refit(x, data = d)$estimate, x$estimate)


# Issue #1803: one-sided Bonferroni intervals used a two-sided, wrongly signed
# critical value and could exclude their own estimate
requiet("multcomp")
m <- lm(mpg ~ wt + hp, mtcars)
for (h in c("b1 <= 35", "b1 >= 35")) {
    bon <- hypotheses(m, hypothesis = h, multcomp = "bonferroni")
    hol <- hypotheses(m, hypothesis = h, multcomp = "holm")
    expect_equivalent(bon$conf.low, hol$conf.low, tolerance = 1e-6)
    expect_equivalent(bon$conf.high, hol$conf.high, tolerance = 1e-6)
    expect_true(bon$conf.low <= bon$estimate && bon$estimate <= bon$conf.high)
}
bon <- hypotheses(m, hypothesis = "b1 <= 35", multcomp = "bonferroni")
expect_equivalent(bon$conf.low, bon$estimate - qnorm(0.95) * bon$std.error, tolerance = 1e-6)
expect_equivalent(bon$conf.high, Inf)
# two-sided interval unchanged
bon <- hypotheses(m, hypothesis = "b1 = 35", multcomp = "bonferroni")
expect_equivalent(bon$conf.low, bon$estimate - qnorm(0.975) * bon$std.error, tolerance = 1e-6)
expect_equivalent(bon$conf.high, bon$estimate + qnorm(0.975) * bon$std.error, tolerance = 1e-6)
# Bonferroni divisor with two one-sided hypotheses
bon <- hypotheses(m, hypothesis = c("b2 >= 0", "b3 >= 0"), multcomp = "bonferroni")
expect_equivalent(bon$conf.high, bon$estimate + qnorm(1 - 0.05 / 2) * bon$std.error, tolerance = 1e-6)
expect_equivalent(bon$conf.low, c(-Inf, -Inf))


# Issue #1803: split conformal dropped classes tied at the cutoff, and dropped
# rows whose prediction set was empty
requiet("nnet")
d <- data.frame(y = factor(rep(letters[1:4], 20)), x = rep(1:20, each = 4))
m <- nnet::multinom(y ~ x, d[1:40, ], trace = FALSE)
x <- predictions(m, newdata = d[77:80, ], vcov = FALSE)
r <- inferences(x, method = "conformal_split", data_calib = d[41:76, ], conformal_score = "softmax")
expect_equal(nrow(r), 4L)
expect_equal(lengths(r$pred.set), rep(4L, 4))
set.seed(1)
n <- 600
yy <- factor(rep(c("a", "b", "c"), each = n / 3))
dd <- data.frame(y = yy, x = c(-6, 0, 6)[as.integer(yy)] + rnorm(n))
m <- nnet::multinom(y ~ x, dd[seq(1, n, 2), ], trace = FALSE)
nd <- data.frame(x = c(-3, -6, 6), y = factor(c("a", "a", "c"), levels = c("a", "b", "c")))
x <- predictions(m, newdata = nd, vcov = FALSE, conf_level = 0.8)
r <- inferences(x, method = "conformal_split", data_calib = dd[seq(2, n, 2), ], conformal_score = "softmax")
expect_equal(r$rowid, 1:3)
expect_equal(lengths(r$pred.set), c(0L, 1L, 1L))


# Issue #1803: conformal methods mixed raw and transformed response scales
d <- mtcars[, c("mpg", "wt")]
d2 <- transform(d, mpg = log(mpg))
x <- predictions(lm(log(mpg) ~ wt, d), newdata = data.frame(wt = 3), vcov = FALSE)
expect_error(
    inferences(x, method = "conformal_full", data_train = d),
    pattern = "untransformed response"
)
if (requireNamespace("quantregForest", quietly = TRUE)) {
    x1 <- predictions(lm(log(mpg) ~ wt, d[1:20, ]), newdata = data.frame(wt = 3), vcov = FALSE)
    x2 <- predictions(lm(mpg ~ wt, d2[1:20, ]), newdata = data.frame(wt = 3), vcov = FALSE)
    set.seed(1)
    a <- inferences(x1, method = "conformal_quantile", data_train = d[1:20, ], data_calib = d[21:32, ])
    set.seed(1)
    b <- inferences(x2, method = "conformal_quantile", data_train = d2[1:20, ], data_calib = d2[21:32, ])
    expect_equivalent(a$pred.low, b$pred.low)
    expect_equivalent(a$pred.high, b$pred.high)
}


# Issue #1803: full and quantile conformal returned finite intervals when the
# finite-sample rank was unavailable
old_safe <- options(marginaleffects_safe = TRUE)
d <- mtcars[, c("mpg", "wt")]
a <- d[1:10, ]
x <- predictions(lm(mpg ~ wt, a), newdata = data.frame(wt = 3), vcov = FALSE)
expect_warning(r <- inferences(x, method = "conformal_full", data_train = a), pattern = "infinite")
expect_equivalent(c(r$pred.low, r$pred.high), c(-Inf, Inf))
x <- predictions(lm(mpg ~ wt, d), newdata = data.frame(wt = c(2.5, 3.5)), vcov = FALSE)
r <- inferences(x, method = "conformal_full", data_train = d)
expect_true(all(is.finite(c(r$pred.low, r$pred.high))))
expect_true(all(r$pred.low < r$estimate & r$estimate < r$pred.high))
if (requireNamespace("quantregForest", quietly = TRUE)) {
    b <- d[1:20, ]
    z <- predictions(lm(mpg ~ wt, b), newdata = d[31:32, ], vcov = FALSE)
    set.seed(1)
    expect_warning(
        r <- inferences(z, method = "conformal_quantile", data_train = b, data_calib = d[21:30, ]),
        pattern = "infinite"
    )
    expect_equivalent(r$pred.low, c(-Inf, -Inf))
    expect_equivalent(r$pred.high, c(Inf, Inf))
}
options(old_safe)


# Issue #1803: coefficient and vcov names that cannot be aligned must not be
# multiplied by position
J <- matrix(1, 1, 3, dimnames = list(NULL, c("Intercept: 4|6", "Intercept: 6|8", "wt")))
V <- diag(3)
dimnames(V) <- list(c("wt", "4|6", "6|8"), c("wt", "4|6", "6|8"))
expect_error(marginaleffects:::std_error_from_jacobian(J, V, NULL), pattern = "cannot be aligned")
colnames(J) <- c("6|8", "4|6", "wt")
expect_equivalent(marginaleffects:::std_error_from_jacobian(J, V, NULL)$std.error, sqrt(3))


# Issue #1803: lda ignored the prior, dimen, and method prediction arguments
m <- MASS::lda(Species ~ Sepal.Length, iris)
nd <- data.frame(Sepal.Length = 5.5)
pr <- c(.98, .01, .01)
p <- predictions(m, newdata = nd, type = "posterior", prior = pr)
expect_equivalent(p$estimate, as.vector(predict(m, nd, prior = pr)$posterior))
p <- predictions(m, newdata = nd, type = "class", prior = pr)
expect_equal(as.character(p$estimate), "setosa")
m2 <- MASS::lda(Species ~ Sepal.Length + Sepal.Width, iris)
nd2 <- iris[c(1, 51, 101), c("Sepal.Length", "Sepal.Width")]
p <- predictions(m2, newdata = nd2, type = "posterior", method = "debiased", dimen = 1)
ref <- predict(m2, nd2, method = "debiased", dimen = 1)$posterior
expect_equivalent(p$estimate, as.vector(ref))


# Issue #1803: the cached lm model matrix ignored an explicit `rankdeficient`
if (getRversion() >= "4.3.0") {
    d <- transform(mtcars, z = 2 * wt)
    m <- lm(mpg ~ wt + z + hp, d)
    nd <- d[1:2, ]
    nd$z[2] <- 0
    p <- suppressWarnings(predictions(m, newdata = nd, rankdeficient = "NA"))
    expect_equivalent(p$estimate, unname(predict(m, nd, rankdeficient = "NA")))
    expect_true(is.na(p$std.error[2]) && !is.na(p$std.error[1]))
    expect_null(attr(p$estimate, "non-estim"))
    expect_error(suppressWarnings(predictions(m, newdata = nd, rankdeficient = "bogus")))
    expect_error(
        suppressWarnings(comparisons(m, variables = "wt", newdata = nd, rankdeficient = "NA")),
        pattern = "All the comparisons are missing"
    )
    cmp <- suppressWarnings(comparisons(m, variables = "hp", newdata = nd, rankdeficient = "NA"))
    expect_equal(nrow(cmp), 1L)
}


# Issue #1803: dataframe grids de-duplicated each explicit vector separately
m <- lm(mpg ~ wt + hp, mtcars)
nd <- data.frame(wt = c(2, 2, 3), hp = c(100, 150, 100))
g <- datagrid(model = m, grid_type = "dataframe", wt = nd$wt, hp = nd$hp)
expect_equivalent(g[, c("wt", "hp")], nd)
expect_equivalent(predictions(m, newdata = g)$estimate, unname(predict(m, nd)))
g <- datagrid(model = m, grid_type = "dataframe", wt = c(2, 2, 3), hp = 1:3)
expect_equal(nrow(g), 3L)
q <- datagrid(model = m, grid_type = "dataframe", wt = c(3, 3, 2), hp = 100)
expect_equal(nrow(q), 3L)
expect_equivalent(avg_predictions(m, newdata = q)$estimate, mean(predict(m, q)))
expect_error(datagrid(model = m, grid_type = "dataframe", wt = c(2, 2), hp = 1:3), pattern = "length")


# Issue #1803: datagrid() merged `by` strata whose labels collide once joined by "."
d <- data.frame(a = c("x.y", "x"), b = c("z", "y.z"), v = c(1, 9))
g <- datagrid(newdata = d, by = c("a", "b"))
expect_equal(nrow(g), 2L)
expect_equal(sort(g$v), c(1, 9))


# Issue #1803: pairwise contrasts whose labels collided were averaged together;
# colliding labels now raise an error
lev <- c("c", "b - c", "a", "a - b")
df <- data.frame(f = factor(rep(lev, 2), levels = lev), y = rep(c(0, 1, 4, 10), 2))
m <- lm(y ~ f, df)
expect_error(avg_comparisons(m, variables = list(f = "pairwise"), vcov = FALSE), pattern = "share the same label")

# Issue #1803: duplicated hypothesis labels within groups were never detected
d <- data.frame(a = c("x y", "x"), b = c("z", "y z"), v = c(1, 9))
d <- rbind(transform(d, g = 1), transform(d, g = 2, v = v + 2))
m <- lm(v ~ a + g, d)
h <- avg_predictions(m, newdata = d, by = c("a", "b", "g"), hypothesis = ~ pairwise | g, vcov = FALSE)
expect_false(any(grepl("x y z", h$hypothesis)))
fit <- function(l) {
    df <- data.frame(f = factor(rep(l, 2), levels = l), y = rep(seq_along(l)^2, 2), x = rep(0:1, each = length(l)))
    lm(y ~ f + x, df)
}
expect_error(avg_comparisons(fit(c("c", "b - c", "b) - (c", "a", "a - b", "a) - (b")), variables = list(f = "pairwise"), vcov = FALSE), pattern = "share the same label")
expect_error(avg_comparisons(fit(c("c", "b, c", "a", "a, b")), variables = list(f = "pairwise"), comparison = function(hi, lo) hi - lo, vcov = FALSE), pattern = "share the same label")


# Issue #1803: a `by` data frame mapping one key to several labels depended on
# the row order; partial mappings in comparisons picked estimates by position
m <- lm(mpg ~ hp + factor(cyl), mtcars)
b <- data.frame(cyl = c(4, 6, 6, 8), by = c("A", "A", "B", "B"))
expect_error(avg_predictions(m, by = b, newdata = mtcars), pattern = "at most once")
expect_error(avg_comparisons(m, variables = "hp", by = b), pattern = "at most once")
b2 <- data.frame(cyl = c(4, 6, 8), by = c("A", "A", "B"))
expect_equivalent(
    avg_predictions(m, by = b2, newdata = mtcars)$estimate,
    avg_predictions(m, by = b2[3:1, ], newdata = mtcars)$estimate
)
expect_equivalent(
    avg_predictions(m, by = rbind(b2, b2), newdata = mtcars)$estimate,
    avg_predictions(m, by = b2, newdata = mtcars)$estimate
)
fit <- function(l) {
    df <- data.frame(f = factor(rep(l, 2), levels = l), y = rep(seq_along(l)^2, 2), x = rep(0:1, each = length(l)))
    lm(y ~ f + x, df)
}
m <- fit(c("c", "b", "a"))
a <- suppressWarnings(avg_comparisons(m, variables = list(f = "pairwise"), by = data.frame(contrast = "a - c", by = "wanted"), vcov = FALSE))
expect_equivalent(a$estimate, 8, tolerance = 1e-8)
a <- suppressWarnings(avg_comparisons(m, variables = list(f = "pairwise"), by = data.frame(contrast = c("a - c", "b - c"), by = c("w", "v")), vcov = FALSE))
expect_equivalent(a$estimate[match(c("v", "w"), a$by)], c(3, 8), tolerance = 1e-8)
mt <- lm(mpg ~ hp * factor(cyl), mtcars)
a <- suppressWarnings(avg_comparisons(mt, variables = "hp", by = data.frame(cyl = c(4, 6), by = c("A", "B"))))
r <- avg_comparisons(mt, variables = "hp", by = "cyl")
expect_equivalent(a$estimate, r$estimate[1:2])
expect_equivalent(a$std.error, r$std.error[1:2], tolerance = 1e-6)
m <- lm(mpg ~ wt * cyl, mtcars)
expect_error(
    avg_predictions(m, newdata = mtcars, by = data.frame(cyl = c(6, 8), group = "absent", by = c("V", "W"))),
    pattern = "Unavailable"
)
p <- avg_predictions(m, newdata = mtcars[1, , drop = FALSE], by = data.frame(cyl = 6, by = "Z"))
expect_equal(p$by, "Z")
p <- suppressWarnings(avg_predictions(m, newdata = mtcars[1, , drop = FALSE], by = data.frame(cyl = 4, by = "Z")))
expect_equal(nrow(p), 0L)


# Issue #1803: tied quartiles shifted plot labels onto the wrong values
d <- transform(mtcars, x = rep(c(0, 0, 0, 0, 0, 1, 1, 2), 4))
m <- lm(mpg ~ wt + x, d)
p <- plot_predictions(m, condition = list(wt = c(2, 3), x = "quartile"), draw = FALSE)
expect_equal(levels(p$x), c("Q1, Q2", "Q3"))
ref <- predictions(m, newdata = data.frame(wt = 2, x = 0))$estimate
expect_equivalent(p$estimate[p$wt == 2 & p$x == "Q1, Q2"], ref)
dd <- transform(d, z = -x, k = 1)
mm <- lm(mpg ~ wt + x + z + hp, dd)
p <- plot_predictions(mm, condition = list(wt = c(2, 3), hp = "minmax", x = "quartile", z = "quartile"), draw = FALSE)
expect_equal(levels(p$x), c("Q1, Q2", "Q3"))
expect_equal(levels(p$z), c("Q1", "Q2, Q3"))
mk <- lm(mpg ~ wt + k, dd)
p <- suppressWarnings(plot_predictions(mk, condition = list(wt = c(2, 3), k = "quartile"), draw = FALSE))
expect_equal(levels(p$k), "Q1, Q2, Q3")


# Issue #1803: observed points used the raw response with a transformed outcome;
# they are now omitted with a warning
old_safe <- options(marginaleffects_safe = TRUE)
m <- lm(log(mpg) ~ wt, mtcars)
expect_warning(plot_predictions(m, condition = "wt", points = .5), pattern = "omitted")
expect_warning(plot_predictions(m, condition = "wt", points = .5, transform = exp), pattern = "omitted")
expect_warning(plot_predictions(m, condition = "wt", points = .5, rug = TRUE), pattern = "omitted")
expect_warning(plot_predictions(lm(mpg ~ wt, mtcars), condition = "wt", points = .5, transform = log), pattern = "omitted")
g <- glm(log(mpg) ~ wt, mtcars, family = Gamma())
expect_warning(plot_predictions(g, condition = "wt", points = .5, type = "link"), pattern = "omitted")
mb <- glm(cbind(carb, gear) ~ wt, mtcars, family = binomial())
expect_warning(plot_predictions(mb, condition = "wt", points = .5), pattern = "omitted")
expect_warning(plot_predictions(lm(cbind(mpg, hp) ~ wt, mtcars), condition = "wt", points = .5), pattern = "omitted")
options(old_safe)


# Issue #1803: glmmTMB simulation inference produced zero uncertainty
if (requireNamespace("glmmTMB", quietly = TRUE)) {
    m <- glmmTMB::glmmTMB(mpg ~ wt, data = mtcars)
    a <- avg_predictions(m, re.form = NA)
    set.seed(123)
    z <- inferences(a, method = "simulation", R = 200, conf_type = "wald")
    expect_true(z$std.error > 0.3 && z$std.error < 0.8)
    set.seed(123)
    h <- inferences(hypotheses(m), method = "simulation", R = 200, conf_type = "wald")
    expect_true(all(h$std.error > 0))
    b <- get_coef(m)
    b[1] <- b[1] + 1
    u <- set_coef(m, b)
    expect_equivalent(get_coef(u), b)
    expect_equivalent(avg_predictions(u, re.form = NA, vcov = FALSE)$estimate, a$estimate + 1)
    set.seed(1)
    s <- inferences(avg_predictions(m, re.form = NA, vcov = FALSE), method = "simulation", R = 50)
    expect_true(s$conf.low < s$estimate && s$estimate < s$conf.high)
}


# Issue #1803: subsampled MCMCglmm draws differed between the two sides of a contrast
if (requireNamespace("MCMCglmm", quietly = TRUE)) {
    set.seed(1)
    m <- MCMCglmm::MCMCglmm(mpg ~ wt, random = ~carb, data = mtcars, nitt = 130, burnin = 30, thin = 1, verbose = FALSE)
    m <- set_modeldata(m, mtcars)
    a <- slopes(m, newdata = mtcars, variables = "wt", ndraws = 10)
    r <- range(get_draws(a)$draw)
    expect_true(r[1] >= min(m$Sol[, "wt"]) - 1e-6 && r[2] <= max(m$Sol[, "wt"]) + 1e-6)
}
if (requireNamespace("brms", quietly = TRUE) && file.exists("modelarchive/data/brms_numeric.rds")) {
    m <- readRDS("modelarchive/data/brms_numeric.rds")
    nd <- data.frame(hp = c(100, 120))
    b <- as.matrix(m, variable = c("b_Intercept", "b_hp"))
    truth <- b[, 2] / (b[, 1] + 100 * b[, 2])
    z <- suppressWarnings(slopes(m, newdata = nd, variables = "hp", slope = "eydx", type = "link", ndraws = 10))
    v <- get_draws(z, "PxD")[1, ]
    expect_true(max(sapply(v, function(x) min(abs(truth - x)))) < 1e-8)
}


# Issue #1803: the Bayesian ROPE accepted reversed or scalar equivalence bounds
if (requireNamespace("brms", quietly = TRUE) && file.exists("modelarchive/data/brms_numeric.rds")) {
    m <- readRDS("modelarchive/data/brms_numeric.rds")
    expect_error(suppressWarnings(avg_predictions(m, equivalence = c(.6, .2))), pattern = "lower <= upper")
    expect_error(suppressWarnings(avg_predictions(m, equivalence = .4)), pattern = "region of practical equivalence")
    r <- suppressWarnings(avg_predictions(m, equivalence = c(.2, .6)))
    expect_true(r$p.rope.unconditional > 0)
}


# Issue #1803: singleton groups created spurious grouped formula contrasts
m <- lm(mpg ~ wt + hp, mtcars)
nd <- mtcars[1:3, ]
ref <- predictions(m, newdata = nd, hypothesis = ~ pairwise | cyl)
for (h in c("reference", "sequential", "trt_vs_ctrl", "poly", "helmert", "meanotherdev")) {
    r <- predictions(m, newdata = nd, hypothesis = as.formula(paste("~", h, "| cyl")))
    expect_false(anyNA(r$estimate), info = h)
}
r <- predictions(m, newdata = nd, hypothesis = ~ reference | cyl)
expect_equal(nrow(r), 1L)
expect_equivalent(r$estimate, ref$estimate)
r <- predictions(m, newdata = nd, hypothesis = ~ sequential | cyl)
expect_equal(nrow(r), 1L)
expect_error(predictions(m, newdata = mtcars[1, ], hypothesis = ~ reference), pattern = "produced no estimates")
expect_error(predictions(m, newdata = mtcars[c(1, 3), ], hypothesis = ~ reference | cyl), pattern = "produced no estimates")
r <- comparisons(m, newdata = nd, hypothesis = ~ reference | term + cyl)
expect_equal(nrow(r), 2L)
expect_equal(sort(r$term), c("hp", "wt"))
r <- comparisons(m, newdata = nd, hypothesis = ~ reference | cyl)
expect_equal(nrow(r), 4L)


# Issue #1803: grouped hypothesis labels identified different estimates as the same test
m <- lm(cbind(mpg, hp) ~ wt, mtcars)
r <- predictions(m, newdata = mtcars[1:2, ], hypothesis = ~ pairwise | cyl)
expect_false(anyDuplicated(r$hypothesis) > 0)


# Issue #1803: partial `by` tables reversed the sign of a subgroup effect, and
# "ratioavg" kept the unmapped rows as an NA group
d <- expand.grid(x = 1:6, z = c(-1, 1))
d$y <- d$x * d$z + sin(d$x)
m <- lm(y ~ x * z, d)
b <- data.frame(z = 1, by = "positive")
a <- suppressWarnings(avg_slopes(m, variables = "x", by = b, newdata = d))
expect_equivalent(a$estimate, unname(coef(m)["x"] + coef(m)["x:z"]))
expect_equivalent(components(a, "jacobian"), matrix(c(0, 1, 0, 1), 1))
a <- suppressWarnings(avg_slopes(m, variables = "x", by = b, newdata = d[nrow(d):1, ]))
expect_equivalent(a$estimate, unname(coef(m)["x"] + coef(m)["x:z"]))
r <- suppressWarnings(avg_comparisons(m, variables = "x", by = b, newdata = d, comparison = "ratioavg"))
r2 <- avg_comparisons(m, variables = "x", by = data.frame(z = c(-1, 1), by = c("neg", "pos")), newdata = d, comparison = "ratioavg")
expect_equal(nrow(r), 1L)
expect_equivalent(r$estimate, r2$estimate[r2$by == "pos"])
expect_equivalent(r$std.error, r2$std.error[r2$by == "pos"], tolerance = 1e-6)
m <- lm(mpg ~ wt * hp, mtcars)
nd <- mtcars[c(1, 3, 2, 4), ]
nd$id <- c(4, 1, 3, 2)
expect_error(predictions(m, newdata = nd, by = "id", hypothesis = ~ reference | cyl), pattern = "cannot be aligned")
expect_equal(predictions(m, newdata = nd, by = c("id", "cyl"), hypothesis = ~ reference | cyl)$hypothesis, c("(3) - (2)", "(4) - (2)"))


# Issue #1803: the hypothesis-stage probe could step onto a ratio's pole
for (s in c(1, 3.53e-7, 1e-7)) {
    d <- transform(mtcars, y = mpg * s)
    m <- lm(y ~ wt, d)
    a <- avg_predictions(m, by = "am", hypothesis = ratio ~ reference, newdata = d)
    X <- rowsum(model.matrix(m), d$am) / as.vector(table(d$am))
    p <- drop(X %*% coef(m))
    G <- (X[2, ] - X[1, ] * p[2] / p[1]) / p[1]
    expect_equivalent(a$std.error, sqrt(drop(t(G) %*% vcov(m) %*% G)), tolerance = 1e-4)
}
sjd <- marginaleffects:::stage_jacobian_dense
expect_equivalent(sjd(function(x) x[1] - x[2], c(1, 1e7)), matrix(c(1, -1), 1), tolerance = 1e-4)
expect_equivalent(sjd(function(x) log(x[1]) - x[2], c(1, 1e5)), matrix(c(1, -1), 1), tolerance = 1e-4)
for (a in c(1, 1e-10)) {
    expect_equivalent(sjd(function(x) a * (6e-6)^2 / x, 6e-6) / a, matrix(-1, 1), tolerance = 1e-5)
}


# Issue #1803 (side findings)
# crch: `at` was dropped for densities, probabilities, and quantiles
if (requiet("crch")) {
    cm <- crch(mpg ~ wt, data = mtcars)
    nd <- data.frame(wt = c(3, 4))
    p <- predictions(cm, newdata = nd, type = "density", at = 20)
    expect_equivalent(p$estimate, predict(cm, nd, type = "density", at = 20))
    p <- predictions(cm, newdata = nd, type = "quantile", at = 0.9)
    expect_equivalent(p$estimate, predict(cm, nd, type = "quantile", at = 0.9))
    p <- predictions(cm, newdata = nd, type = "probability", at = 20)
    expect_equivalent(p$estimate, predict(cm, nd, type = "probability", at = 20))
    expect_error(predictions(cm, newdata = nd, type = "density", at = c(10, 20, 30)), pattern = "single value")
}

# lda refits failed when MASS was not attached
if (!"package:MASS" %in% search() && requireNamespace("MASS", quietly = TRUE)) {
    m <- MASS::lda(Species ~ Sepal.Length, data = iris)
    p <- avg_predictions(m, type = "posterior")
    r <- refit(p, data = iris[1:120, ])
    expect_equal(nrow(r), 3L)
}

# split conformal with a binary multinom model only considered one class
if (requiet("nnet")) {
    set.seed(1)
    d <- data.frame(x = rnorm(300))
    d$y <- factor(ifelse(d$x + rnorm(300) > 0, "b", "a"))
    m <- nnet::multinom(y ~ x, d[1:100, ], trace = FALSE)
    p <- predictions(m, newdata = d[201:300, ], vcov = FALSE, conf_level = .8)
    r <- inferences(p, method = "conformal_split", data_calib = d[101:200, ], conformal_score = "softmax")
    sets <- unique(unlist(r$pred.set))
    expect_true(all(c("a", "b") %in% sets))
    # a numeric 0/1 response gives the same sets as a factor response
    sizes <- lapply(list(mtcars, transform(mtcars, am = factor(am))), function(d) {
        set.seed(3)
        i <- sample(32)
        m <- nnet::multinom(am ~ wt, d[i[1:12], ], trace = FALSE)
        p <- predictions(m, newdata = d[i[25:32], ], vcov = FALSE, conf_level = .8)
        r <- inferences(p, method = "conformal_split", data_calib = d[i[13:24], ], conformal_score = "softmax")
        lengths(r$pred.set)
    })
    expect_equal(sizes[[1]], sizes[[2]])
}

# numeric shortcuts on non-numeric condition variables
d <- transform(mtcars, f = factor(gear), l = am == 1)
m <- lm(mpg ~ wt + f + l, d)
expect_error(plot_predictions(m, condition = list("wt", f = "quartile"), draw = FALSE), pattern = "requires a numeric")
expect_error(plot_predictions(m, condition = list("wt", l = "minmax"), draw = FALSE), pattern = "requires a numeric")

# datagrid by-split merged numeric values that differ beyond 15 digits
d <- data.frame(a = c(1, 1 + 1e-15), v = c(1, 9))
expect_equal(nrow(datagrid(newdata = d, by = "a")), 2L)

# Issue #1803: unequal weights distorted unconditional slope SEs. Slope
# averages now use the exact weighted-mean influence.
d <- transform(mtcars, w = c(1000, rep(1, 31)))
m <- lm(mpg ~ wt * hp, d)
v <- vcovUnconditional("HC0")
X <- model.matrix(m)
w <- d$w / sum(d$w)
D <- (X * resid(m)) %*% solve(crossprod(X))
s <- coef(m)[2] + coef(m)[4] * d$hp
U <- drop(D %*% c(0, 1, 0, sum(d$hp * w))) + w * (s - sum(w * s))
expect_equal(avg_slopes(m, variables = "wt", wts = "w", vcov = v)$std.error, sqrt(sum(U^2)), tolerance = 1e-6)
s <- (coef(m)[2] + coef(m)[4] * d$hp) * d$wt
U <- drop(D %*% c(0, sum(w * d$wt), 0, sum(w * d$hp * d$wt))) + w * (s - sum(w * s))
expect_equal(avg_slopes(m, variables = "wt", wts = "w", vcov = v, slope = "dyex")$std.error, sqrt(sum(U^2)), tolerance = 1e-6)
set.seed(4)
d <- transform(mtcars, w = c(50, runif(31)), cl = rep(1:8, 4))
m <- glm(am ~ wt + hp, binomial, d)
v <- vcovUnconditional(cluster = ~cl)
s <- avg_slopes(m, variables = "wt", wts = "w", vcov = v, by = "vs", eps = 1e-4)
cmp <- avg_comparisons(m, variables = list(wt = 1e-4), wts = "w", vcov = v, by = "vs")
expect_equal(s$std.error, cmp$std.error / 1e-4, tolerance = 1e-3)

# Issue #1803: equivalent group definitions switched the target of nonlinear
# comparisons (ratio of means vs. mean of ratios)
d <- transform(mtcars, grp = ifelse(am == 1, "b", "a"))
m <- glm(vs ~ wt * hp, d, family = binomial)
b <- data.frame(am = 0:1, by = c("a", "b"))
for (cmp in c("ratio", "lnratio", "lnor", "lift")) {
    x <- avg_comparisons(m, variables = list(wt = c(2, 4)), comparison = cmp, by = "grp", newdata = d)
    y <- avg_comparisons(m, variables = list(wt = c(2, 4)), comparison = cmp, by = b, newdata = d)
    expect_equal(x$estimate, y$estimate)
    expect_equal(x$std.error, y$std.error)
}
h <- predict(m, transform(d, wt = 4), type = "response")
l <- predict(m, transform(d, wt = 2), type = "response")
y <- avg_comparisons(m, variables = list(wt = c(2, 4)), comparison = "ratio", by = b, newdata = d)
expect_equivalent(y$estimate, as.numeric(tapply(h, d$grp, mean) / tapply(l, d$grp, mean)))
# mappings on output labels are unchanged
u <- comparisons(m, variables = list(wt = c(2, 4)), comparison = "ratio")
y <- avg_comparisons(m, variables = list(wt = c(2, 4)), comparison = "ratio", by = data.frame(contrast = unique(u$contrast), by = "z"))
expect_equivalent(y$estimate, mean(u$estimate))
if (requiet("nnet")) {
    dd <- transform(mtcars, gear = factor(gear))
    mm <- nnet::multinom(gear ~ mpg + am, dd, trace = FALSE)
    x <- avg_comparisons(mm, variables = "mpg", comparison = "ratio", by = "am")
    y <- avg_comparisons(mm, variables = "mpg", comparison = "ratio", by = data.frame(am = 0:1, by = c("a", "b")))
    expect_equal(nrow(y), 6L)
    expect_equal(x$estimate, y$estimate)
    bm <- data.frame(am = 0:1, by = c("0", "1"))
    hx <- avg_comparisons(mm, variables = "mpg", comparison = "lift", by = "am", hypothesis = ~ sequential)
    hy <- avg_comparisons(mm, variables = "mpg", comparison = "lift", by = bm, hypothesis = ~ sequential)
    expect_equal(hx$estimate, hy$estimate)
    # explicit linear avg comparisons keep the data frame convention
    expect_equal(nrow(avg_comparisons(mm, variables = "mpg", comparison = "differenceavg", by = bm)), 2L)
}
# a redundant `term` column selects the same rows
bt <- data.frame(am = 0:1, term = "wt", by = c("a", "b"))
x <- avg_comparisons(m, variables = list(wt = c(2, 4)), comparison = "ratio", by = "grp", newdata = d)
z <- avg_comparisons(m, variables = list(wt = c(2, 4)), comparison = "ratio", by = bt, newdata = d)
expect_equal(x$estimate, z$estimate)
# predictors whose names look like output columns
d2 <- transform(mtcars, contrastDose = am)
m2 <- glm(vs ~ wt + contrastDose, d2, family = binomial)
x <- avg_comparisons(m2, variables = list(wt = c(2, 4)), comparison = "ratio", by = "contrastDose")
y <- avg_comparisons(m2, variables = list(wt = c(2, 4)), comparison = "ratio", by = data.frame(contrastDose = 0:1, by = c("0", "1")))
expect_equal(x$estimate, y$estimate)
# many-to-one predictor mappings, including predictor names like output columns
for (nm in c("contrastDose", "type", "cylx")) {
    d <- mtcars
    d[[nm]] <- d$cyl
    m <- glm(as.formula(paste("vs ~ wt +", nm)), d, family = binomial)
    b <- data.frame(c(4, 6, 8), by = c("a", "a", "b"))
    names(b)[1] <- nm
    g <- ifelse(d$cyl == 8, "b", "a")
    h <- predict(m, transform(d, wt = 4), type = "response")
    l <- predict(m, transform(d, wt = 2), type = "response")
    y <- avg_comparisons(m, variables = list(wt = c(2, 4)), comparison = "ratio", by = b, newdata = d)
    expect_equivalent(y$estimate, as.numeric(tapply(h, g, mean) / tapply(l, g, mean)))
}

# Issue #1803: grouping columns named `idx` and `w` shadowed the recorded row
# indices and weights
d <- transform(mtcars, idx = am + 1, w = am + 1)
m <- lm(mpg ~ wt * hp, d)
a <- avg_predictions(m, by = "idx", newdata = d)
b <- avg_predictions(m, by = "am", newdata = d)
expect_equal(a$estimate, b$estimate)
expect_equivalent(components(a, "jacobian"), components(b, "jacobian"))
a <- avg_predictions(m, by = "w", wts = "hp", newdata = d)
b <- avg_predictions(m, by = "am", wts = "hp", newdata = d)
expect_equal(a$estimate, b$estimate)
expect_equal(a$std.error, b$std.error)
a <- avg_slopes(m, variables = "wt", by = "w", wts = "hp", newdata = d)
b <- avg_slopes(m, variables = "wt", by = "am", wts = "hp", newdata = d)
expect_equal(a$std.error, b$std.error)
# close analogues: local variables and internal columns shadowed by user columns
d <- transform(mtcars, needs_source_id = am, rows = am + 1)
m <- lm(mpg ~ wt * hp, d)
p <- suppressWarnings(avg_predictions(m, by = data.frame(am = 0, by = "zero"), newdata = d))
expect_equal(p$estimate, mean(predict(m, newdata = d[d$am == 0, ])))
a <- avg_comparisons(m, variables = "wt", by = "rows", newdata = d)
b <- avg_comparisons(m, variables = "wt", by = "am", newdata = d)
expect_equal(a$estimate, b$estimate)
d2 <- transform(d, predicted = am)
expect_error(avg_comparisons(m, variables = "wt", by = "predicted", newdata = d2), pattern = "reserved")
# names of local variables used inside data.table calls
d <- transform(mtcars, bycols = am, B = am, V1 = am + 1)
m <- lm(mpg ~ wt * hp, d)
ref <- avg_comparisons(m, variables = "wt", by = "am", newdata = d)$estimate
for (b in c("bycols", "B", "V1")) {
    expect_equal(avg_comparisons(m, variables = "wt", by = b, newdata = d)$estimate, ref)
}
d2 <- transform(d, rowid_dedup = am)
expect_equal(avg_comparisons(m, variables = "wt", by = "rowid_dedup", newdata = d2)$estimate, ref)

# Issue #1803: a `df` column of `newdata` became inferential degrees of
# freedom, and grouping by `predicted` collapsed strata
d <- transform(mtcars, df = am + 1, predicted = am)
m <- lm(mpg ~ wt * hp, d)
c1 <- comparisons(m, variables = "wt", newdata = d)
c2 <- comparisons(m, variables = "wt", newdata = mtcars)
expect_equal(c1$p.value, c2$p.value)
s1 <- slopes(m, variables = "wt", newdata = d, df = 10)
s2 <- slopes(m, variables = "wt", newdata = mtcars, df = 10)
expect_equal(s1$p.value, s2$p.value)
expect_error(avg_slopes(m, variables = "wt", by = "df", newdata = d), pattern = "reserved")
expect_error(avg_predictions(m, by = "predicted", newdata = d), pattern = "reserved")

# Issue #1803: zero-based row IDs silently discarded observations
d <- transform(mtcars, rowid = 0:31)
m <- lm(mpg ~ wt * hp, d)
expect_equivalent(predictions(m)$estimate, predict(m))
expect_equivalent(avg_predictions(m, newdata = d)$estimate, mean(predict(m)))
d$rowid <- rep(c("a", "b"), 16)
p <- predictions(m, newdata = d)
expect_equal(p$rowid, seq_len(nrow(d)))
expect_equal(p$rowid_predictor, d$rowid)
expect_equivalent(avg_predictions(m, newdata = d, by = "rowid")$estimate,
    as.numeric(tapply(predict(m), d$rowid, mean)))
# padded newdata re-evaluated by inferences() still works
d <- transform(mtcars, cyl = factor(cyl))
m <- lm(mpg ~ wt + cyl, d[1:20, ])
p <- predictions(m, newdata = d[c(21, 25), ])
a <- inferences(p, method = "conformal_full", data_train = d[1:20, ], R = 5)
b <- inferences(p, method = "conformal_full", data_train = d[1:20, ], data_test = d[c(21, 25), ], R = 5)
expect_equal(nrow(a), 2L)
expect_equal(a$pred.low, b$pred.low)

# Issue #1803: reducing newdata to the focal predictor mispaired rows in
# unconditional covariance
d <- transform(mtcars, x = wt + seq_along(wt) / 1e5)
m <- lm(mpg ~ x + I(x^2), d)
i <- 23:32
X <- model.matrix(m)
J <- c(0, 1, 2 * mean(d$x[i]))
s <- coef(m)[2] + 2 * d$x * coef(m)[3]
u <- drop((X * resid(m)) %*% solve(crossprod(X)) %*% J)
u[i] <- u[i] + (s[i] - mean(s[i])) / length(i)
for (nd in list(d[i, ], d[i, "x", drop = FALSE], data.frame(x = d$x[i], rowid = i))) {
    a <- avg_slopes(m, newdata = nd, variables = "x", vcov = vcovUnconditional("HC0"))
    expect_equal(a$std.error, sqrt(sum(u^2)), tolerance = 1e-6)
}
expect_error(avg_slopes(m, newdata = data.frame(x = 7:9), variables = "x", vcov = vcovUnconditional("HC0")), pattern = "original model-data rows")

# Issue #1803: vector-valued custom comparisons that depend on other rows;
# any vector-valued custom comparison now raises an error
m <- lm(mpg ~ wt * hp, mtcars)
v <- vcovUnconditional("HC0")
expect_error(avg_comparisons(m, variables = "wt", comparison = function(hi, lo) hi - lo, vcov = v), pattern = "single value")
expect_error(avg_comparisons(m, variables = "wt", comparison = function(hi, lo) hi - lo - mean(hi - lo), vcov = v), pattern = "single value")
expect_error(avg_comparisons(m, variables = "wt", comparison = function(hi, lo) rep(mean(hi - lo), length(hi)), vcov = v), pattern = "single value")
# a non-unique extra column must not validate generated row ids
d <- transform(mtcars, x = wt + seq_along(wt) / 1e5)
m <- lm(mpg ~ x + I(x^2), d)
i <- 30:32
ref <- avg_slopes(m, newdata = data.frame(x = d$x[i], rowid = i), variables = "x", vcov = vcovUnconditional("HC0"))$std.error
a <- avg_slopes(m, newdata = d[i, c("x", "am")], variables = "x", vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, ref)
# row-dependence is detected even when the first row equals the mean of the others
d <- mtcars
d$hp[1] <- mean(d$hp[-1])
m <- lm(mpg ~ wt * hp, d)
expect_error(avg_comparisons(m, variables = "wt", comparison = function(hi, lo) hi - lo - mean(hi - lo), vcov = vcovUnconditional("HC0"), newdata = d), pattern = "single value")
d$w <- c(0, rep(1, 31))
expect_error(avg_comparisons(m, variables = "wt", comparison = function(hi, lo, w) hi - lo - weighted.mean(hi - lo, w), wts = "w", vcov = vcovUnconditional("HC0"), newdata = d), pattern = "single value")
# duplicates elsewhere in the model data do not block value matching, but an
# ambiguous requested row errors
d <- transform(mtcars, x = wt)
m <- lm(mpg ~ x + I(x^2), d)
i <- 30:32
ref <- avg_slopes(m, newdata = d[i, ], variables = "x", vcov = vcovUnconditional("HC0"))$std.error
expect_equal(avg_slopes(m, newdata = d[i, c("x", "am")], variables = "x", vcov = vcovUnconditional("HC0"))$std.error, ref)
expect_error(avg_slopes(m, newdata = d[i, "x", drop = FALSE], variables = "x", vcov = vcovUnconditional("HC0")), pattern = "original model-data rows")
# single-row evaluation catches dependence through extra arguments and untested rows
m <- lm(mpg ~ wt * hp, mtcars)
d <- mtcars
d$w <- 1
d$w[c(1, 16, 32)] <- 0
expect_error(avg_comparisons(m, variables = "wt", comparison = function(hi, lo, w) hi - lo - weighted.mean(hi - lo, w), wts = "w", vcov = vcovUnconditional("HC0"), newdata = d), pattern = "single value")
expect_error(avg_comparisons(m, variables = "wt", comparison = function(hi, lo, x) hi - lo + x - mean(x), vcov = vcovUnconditional("HC0")), pattern = "single value")
expect_error(avg_comparisons(m, variables = "wt", comparison = function(hi, lo, w) (hi - lo) * w, wts = "w", vcov = vcovUnconditional("HC0"), newdata = d), pattern = "single value")
# synthetic focal values are rejected even when another column matches
d <- transform(mtcars, x = wt)
m <- lm(mpg ~ x + I(x^2), d)
expect_error(avg_slopes(m, newdata = data.frame(x = 7:9, qsec = d$qsec[30:32]), variables = "x", vcov = vcovUnconditional("HC0")), pattern = "original model-data rows")
# rows whose influence cancels are still detected
d <- transform(mtcars, hp = 100)
d$hp[c(2, 5)] <- c(50, 150)
m <- lm(mpg ~ wt * hp, d)
expect_error(avg_comparisons(m, variables = "wt", comparison = function(hi, lo) hi - lo - mean(hi - lo), vcov = vcovUnconditional("HC0"), newdata = d), pattern = "single value")
# generated row ids that agree with a non-focal column by coincidence are rejected
m <- lm(mpg ~ cyl + I(cyl^2), mtcars)
i <- c(18, 19, 20, 5, 7, 12)
expect_error(avg_slopes(m, newdata = mtcars[i, c("cyl", "am")], variables = "cyl", vcov = vcovUnconditional("HC0")), pattern = "original model-data rows")
# Standalone grids keep their original rows until the model is available.

m <- lm(mpg ~ wt * am + I(wt^2), mtcars)
nd_full <- datagrid(newdata = mtcars[28:30, ], grid_type = "counterfactual", am = 0:1)
nd_sub <- datagrid(newdata = mtcars[28:30, c("wt", "am")], grid_type = "counterfactual", am = 0:1)
grid_se <- function(m, nd, variable, by) {
    avg_slopes(m, variables = variable, newdata = nd, by = by, vcov = vcovUnconditional("HC0"))$std.error
}
ref <- datagrid(model = m, newdata = mtcars[28:30, ], grid_type = "counterfactual", am = 0:1)
expect_equal(grid_se(m, nd_full, "wt", "am"), grid_se(m, ref, "wt", "am"))
expect_equal(grid_se(m, nd_sub, "wt", "am"), grid_se(m, ref, "wt", "am"))
m <- lm(mpg ~ wt * vs + I(wt^2) + am, mtcars)
nd <- datagrid(newdata = mtcars[28:30, c("wt", "vs", "am")], grid_type = "counterfactual", vs = 0:1)
ref <- datagrid(model = m, newdata = mtcars[28:30, ], grid_type = "counterfactual", vs = 0:1)
expect_equal(grid_se(m, nd, "wt", "vs"), grid_se(m, ref, "wt", "vs"))
# duplicated focal values on a grid are not evidence of a counterfactual overwrite
m <- lm(mpg ~ cyl * vs + I(cyl^2) + am, mtcars)
nd <- datagrid(newdata = mtcars[28:30, c("cyl", "vs", "am")], grid_type = "counterfactual", vs = 0:1)
expect_error(avg_slopes(m, variables = "cyl", newdata = nd, by = "vs", vcov = vcovUnconditional("HC0")), pattern = "original model-data rows")
nd <- datagrid(newdata = mtcars[28:30, ], grid_type = "counterfactual", vs = 0:1)
ref <- datagrid(model = m, newdata = mtcars[28:30, ], grid_type = "counterfactual", vs = 0:1)
expect_equal(grid_se(m, nd, "cyl", "vs"), grid_se(m, ref, "cyl", "vs"))
# genuine counterfactual ids are not overridden by value matching
d <- expand.grid(treat = 0:1, age = 20:29)
set.seed(1)
d$y <- with(d, age * (1 + treat) + rnorm(nrow(d)))
m <- lm(y ~ treat * age, d)
a <- avg_predictions(m, variables = "treat", newdata = d, vcov = vcovUnconditional("HC0"), hypothesis = ~sequential)
b <- avg_predictions(m, variables = "treat", newdata = d[1:2], vcov = vcovUnconditional("HC0"), hypothesis = ~sequential)
expect_equal(b$std.error, a$std.error)
# rows are resolved before the counterfactual expansion overwrites the focal variable
b <- avg_predictions(m, variables = "treat", newdata = d[20:1, 1:2], vcov = vcovUnconditional("HC0"), hypothesis = ~sequential)
expect_equal(b$std.error, a$std.error)
a <- avg_predictions(m, variables = "treat", newdata = d[d$treat == 1, ], vcov = vcovUnconditional("HC0"), hypothesis = ~sequential)
b <- avg_predictions(m, variables = "treat", newdata = d[d$treat == 1, 1:2], vcov = vcovUnconditional("HC0"), hypothesis = ~sequential)
expect_equal(a$std.error, 0.856347, tolerance = 1e-6)
expect_equal(b$std.error, a$std.error)
a <- avg_predictions(m, variables = list(treat = 0), newdata = d[20:1, 1:2], vcov = vcovUnconditional("HC0"))
b <- avg_predictions(m, variables = list(treat = 0), newdata = d[1:2], vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, b$std.error)
expect_equal(a$std.error, 0.7511432, tolerance = 1e-6)
# generated ids that point at units with the same covariates
d <- d[order(d$treat), ]
m <- lm(y ~ treat * age, d)
i <- which(d$treat == 1 & d$age < 25)
a <- avg_predictions(m, variables = list(treat = 0), newdata = d[i, ], vcov = vcovUnconditional("HC0"))
b <- avg_predictions(m, variables = list(treat = 0), newdata = d[i, 1:2], vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, 0.744181, tolerance = 1e-6)
expect_equal(b$std.error, a$std.error)
# Standalone grids resolve observed treatment before it is overwritten.
nd <- datagrid(newdata = d[i, 1:2], treat = 0, grid_type = "counterfactual")
expect_equal(avg_predictions(m, newdata = nd, vcov = vcovUnconditional("HC0"))$std.error, a$std.error)
nd <- datagrid(newdata = d[i, ], treat = 0, grid_type = "counterfactual")
expect_equal(avg_predictions(m, newdata = nd, vcov = vcovUnconditional("HC0"))$std.error, a$std.error)
# repeated observed covariates: unresolvable rows error before expansion
d <- expand.grid(rep = 1:2, age = 20:29, treat = 0:1)
set.seed(1)
d$y <- with(d, age * (1 + treat) + rnorm(nrow(d)))
m <- lm(y ~ treat * age, d)
i <- which(d$treat == 1 & d$age < 25)
expect_equal(avg_predictions(m, variables = list(treat = 0), newdata = d[i, ], vcov = vcovUnconditional("HC0"))$std.error, 0.5269698, tolerance = 1e-6)
expect_error(avg_predictions(m, variables = list(treat = 0), newdata = d[i, c("age", "treat")], vcov = vcovUnconditional("HC0")), pattern = "unique row")
# conditional predictions keep their row ids
p <- predictions(m, variables = list(treat = 0), newdata = d[i, ])
expect_equal(p$rowidcf, seq_along(i))
# generated row ids are not trusted when units share predictor values
d <- expand.grid(treat = 0:1, age = 20:29, site = c("A", "B"))
set.seed(1)
d$y <- with(d, age * (1 + treat) + rnorm(nrow(d)))
m <- lm(y ~ treat * age, d)
i <- 21:40
expect_error(avg_predictions(m, newdata = d[i, 1:2], variables = list(treat = 0), vcov = vcovUnconditional("HC0")), pattern = "unique row")
a <- avg_predictions(m, newdata = d[i, ], variables = list(treat = 0), vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, 0.660238, tolerance = 1e-6)
# full coverage of a reordered sample is not provenance
ix <- c(21:40, 1:20)
w <- rep(c(3, 1), each = 20)
expect_error(avg_predictions(m, newdata = d[ix, 1:2], variables = list(treat = 0), wts = w, vcov = vcovUnconditional("HC0")), pattern = "unique row")
a <- avg_predictions(m, newdata = d[ix, ], variables = list(treat = 0), wts = w, vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, 0.536730, tolerance = 1e-6)
# exact duplicate rows in an explicit full newdata are interchangeable
dd <- rbind(mtcars, mtcars[1:3, ])
m <- lm(mpg ~ factor(cyl) + am, dd)
a <- avg_comparisons(m, variables = "am", newdata = dd, vcov = vcovUnconditional("HC0"))
b <- avg_comparisons(m, variables = "am", vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, b$std.error)
# duplicate rows with different evaluation weights stay distinct
d <- expand.grid(treat = 0:1, age = 20:29)
set.seed(1)
d$y <- with(d, age * (1 + treat) + rnorm(nrow(d)))
d <- rbind(d, d)
m <- lm(y ~ treat * age, d)
ix <- c(20:1, 40:21)
w <- rep(c(3, 1), each = 20)
a <- avg_predictions(m, newdata = d, wts = w, vcov = vcovUnconditional("HC0"))
b <- avg_predictions(m, newdata = d[ix, ], wts = w, vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, 2.303299, tolerance = 1e-6)
expect_equal(b$std.error, a$std.error)
# rows that tie except on an overwritten column are not interchangeable
d <- expand.grid(age = 20:29, treat = 0:1)
d$y <- c(0, 0, 0, 1, 0, 0, 1, 1, 1, 1, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1)
m <- lm(y ~ treat * age, d)
nd <- datagrid(newdata = d[11:20, ], treat = 0, grid_type = "counterfactual")
ref <- avg_predictions(m, newdata = d[11:20, ], variables = list(treat = 0), vcov = vcovUnconditional("HC0"))
expect_equal(avg_predictions(m, newdata = nd, vcov = vcovUnconditional("HC0"))$std.error, ref$std.error)
# counterfactual grids built from the model data are trusted
nd <- datagrid(model = m, treat = 0:1, grid_type = "counterfactual")
a <- avg_predictions(m, newdata = nd, by = "treat", vcov = vcovUnconditional("HC0"))
b <- avg_predictions(m, variables = list(treat = 0:1), vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, b$std.error)
# subsets of a model-data grid keep valid ids
s <- nd[nd$rowidcf > 10, ]
a <- avg_predictions(m, newdata = s, by = "treat", vcov = vcovUnconditional("HC0"))
b <- avg_predictions(m, newdata = d[11:20, ], variables = list(treat = 0:1), vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, b$std.error)
# extra columns, such as named weights, do not split exact duplicates
d <- expand.grid(treat = 0:1, age = 20:29)
set.seed(1)
d$y <- with(d, age * (1 + treat) + rnorm(nrow(d)))
d <- rbind(d, d)
m <- lm(y ~ treat * age, d)
ix <- c(20:1, 40:21)
z <- cbind(d[ix, ], wt = rep(c(3, 1), each = 20))
a <- avg_predictions(m, newdata = z, wts = "wt", vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, 2.303299, tolerance = 1e-6)
# nested counterfactual expansion keeps trusted ids
d <- expand.grid(age = 20:29, site = 0:1)
d$treat <- rep(0:1, 10)
d$y <- c(0, 0, 0, 1, 0, 0, 1, 1, 1, 1, 0, 0, 0, 1, 0, 1, 1, 1, 1, 1)
m <- lm(y ~ age * site + treat, d)
nd <- datagrid(model = m, site = 0, grid_type = "counterfactual")
a <- avg_predictions(m, newdata = nd[11:15, ], variables = list(treat = 0:1), by = "treat", vcov = vcovUnconditional("HC0"))
b <- avg_predictions(m, newdata = d[11:15, ], variables = list(site = 0, treat = 0:1), by = "treat", vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, c(0.1232052, 0.2042907), tolerance = 1e-6)
expect_equal(b$std.error, a$std.error)
nd <- datagrid(newdata = d[11:15, ], site = 0, grid_type = "counterfactual")
expect_equal(avg_predictions(m, newdata = nd, variables = list(treat = 0:1), by = "treat", vcov = vcovUnconditional("HC0"))$std.error, a$std.error)
# grid provenance: lost metadata and a different model data order
nd <- datagrid(model = m, site = 0, grid_type = "counterfactual")
expect_equal(avg_predictions(m, newdata = nd[11:15, ], vcov = vcovUnconditional("HC0"))$std.error, 0.1485237, tolerance = 1e-6)
expect_error(avg_predictions(m, newdata = nd[11:15, names(nd)], vcov = vcovUnconditional("HC0")), pattern = "original model-data rows")
m2 <- lm(y ~ age * site + treat, d[order(-d$site), ])
expect_error(avg_predictions(m2, newdata = nd[11:15, ], vcov = vcovUnconditional("HC0")), pattern = "original model-data rows")
# filtered grids: trusted ids work, stripped metadata errors
nd <- datagrid(model = m, site = 0:1, grid_type = "counterfactual")
keep <- nd$rowidcf %in% 11:15 & nd$site == (nd$age >= 23)
expect_equal(avg_predictions(m, newdata = nd[keep, ], vcov = vcovUnconditional("HC0"))$std.error, 0.1389901, tolerance = 1e-6)
expect_error(avg_predictions(m, newdata = nd[keep, names(nd)], vcov = vcovUnconditional("HC0")), pattern = "original model-data rows")
# nested datagrid() calls keep the model-data row ids of the earlier grid
a <- datagrid(model = m, site = 0, grid_type = "counterfactual")[11:15, ]
b <- datagrid(newdata = a, treat = 0:1, grid_type = "counterfactual")
expect_equal(attr(b, "variable_names_datagrid"), c("site", "treat"))
expect_equal(avg_predictions(m, newdata = b, by = "treat", vcov = vcovUnconditional("HC0"))$std.error, c(0.1232052, 0.2042907), tolerance = 1e-6)
# nested grids built after the earlier metadata was stripped are refused
b <- datagrid(newdata = a[, setdiff(names(a), "rowid")], treat = 0:1, grid_type = "counterfactual")
expect_error(avg_predictions(m, newdata = b, by = "treat", vcov = vcovUnconditional("HC0")), pattern = "original model-data rows")
# exact matching: large values a few units apart are distinct rows
d <- data.frame(time = 1700000000 + 0:19, y = rep(0:1, each = 10))
m <- lm(y ~ I(time - 1700000000), d)
a <- avg_predictions(m, newdata = d[6:10, ], vcov = vcovUnconditional("HC0"))
b <- avg_predictions(m, newdata = d[10:6, ], vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, 0.06785821, tolerance = 1e-6)
expect_equal(b$std.error, a$std.error)
# date-times compare by value across the daylight-saving fallback
d <- data.frame(
    time = as.POSIXct(1730610000 + (0:19) * 720, origin = "1970-01-01", tz = "America/New_York"),
    y = rep(0:1, each = 10))
m <- lm(y ~ I(as.numeric(time) - 1730610000), d)
a <- avg_predictions(m, newdata = d[6:10, ], vcov = vcovUnconditional("HC0"))
b <- avg_predictions(m, newdata = d[10:6, ], vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, 0.06785821, tolerance = 1e-6)
expect_equal(b$std.error, a$std.error)
# durations compare in common units
d <- data.frame(t = as.difftime(c(1:5, 60 * (1:5)), units = "secs"), y = rep(c(0, 0, 0, 1, 1), 2))
m <- lm(y ~ I(as.numeric(t, units = "secs")), d)
z <- d[6:10, ]
a <- avg_predictions(m, newdata = z, vcov = vcovUnconditional("HC0"))
units(z$t) <- "mins"
b <- avg_predictions(m, newdata = z, vcov = vcovUnconditional("HC0"))
expect_equal(a$std.error, 0.2009931, tolerance = 1e-6)
expect_equal(b$std.error, a$std.error)
# cluster labels supplied through newdata follow the model-data rows
d <- mtcars[, c("mpg", "wt", "am")]
m <- lm(mpg ~ wt * am, d)
z <- transform(d, cyl = mtcars$cyl)
v <- vcovUnconditional("HC0", cluster = ~cyl)
a <- avg_predictions(m, newdata = z, vcov = v)
b <- avg_predictions(m, newdata = z[order(z$wt), ], vcov = v)
expect_equal(a$std.error, 3.849331, tolerance = 1e-6)
expect_equal(b$std.error, a$std.error)
# a cluster column named like an internal variable does not shadow the row ids
z <- transform(d, ids = mtcars$cyl)
a <- avg_predictions(m, newdata = z[order(z$wt), ], vcov = vcovUnconditional("HC0", cluster = ~ids))
expect_equal(a$std.error, 3.849331, tolerance = 1e-6)


# Issue #1803, review of PR #1805: regressions in the fixes above

# fwb refits: the hidden row id is not a regressor in `y ~ .` models, and a
# positional `subset` is not applied again to the fitted rows
if (requireNamespace("fwb", quietly = TRUE) && packageVersion("fwb") > "0.5.0") {
    d <- mtcars[, c("mpg", "wt", "hp")]
    set.seed(1)
    a <- inferences(avg_slopes(lm(mpg ~ ., d)), method = "fwb", R = 20)
    set.seed(1)
    b <- inferences(avg_slopes(lm(mpg ~ wt + hp, d)), method = "fwb", R = 20)
    expect_equal(a$std.error, b$std.error)
    m1 <- lm(mpg ~ wt + hp, mtcars, subset = 11:30)
    m2 <- lm(mpg ~ wt + hp, mtcars[11:30, ])
    set.seed(1)
    a <- inferences(avg_predictions(m1), method = "fwb", R = 20)
    set.seed(1)
    b <- inferences(avg_predictions(m2), method = "fwb", R = 20)
    expect_equal(a$std.error, b$std.error)
}
if (requireNamespace("boot", quietly = TRUE)) {
    # numeric grids computed from the data change across resamples
    m <- lm(mpg ~ wt + hp, mtcars)
    set.seed(1)
    b <- inferences(avg_predictions(m, variables = list(hp = "threenum")), method = "boot", R = 20)
    expect_equal(nrow(b), 3L)
    expect_false(anyNA(b$conf.low))
}
# only grid values are left out of the row keys, not observed groups
m <- lm(mpg ~ wt + hp, mtcars)
keys <- function(x) names(marginaleffects:::estimate_row_keys(x)$keys)
expect_false("hp" %in% keys(avg_predictions(m, variables = list(hp = "threenum"))))
expect_true("cyl" %in% keys(avg_predictions(m, by = "cyl")))
if (requireNamespace("mice", quietly = TRUE)) {
    d <- mtcars[, c("mpg", "wt", "hp")]
    d$hp[c(3, 9, 20)] <- NA
    imp <- mice::mice(d, m = 3, printFlag = FALSE, seed = 1)
    p <- avg_predictions(with(imp, lm(mpg ~ wt + hp)), variables = list(hp = "threenum"))
    expect_equal(nrow(p), 3L)
    expect_false(anyNA(p$std.error))
}

# one missing prediction does not disable vcov() for the other rows
m <- glm(am ~ hp, mtcars, family = binomial)
nd <- mtcars
nd$hp[1] <- NA
V <- vcov(predictions(m, newdata = nd))
expect_equal(dim(V), c(32L, 32L))
expect_true(all(is.na(V[1, ])))
expect_equivalent(V[-1, -1], vcov(predictions(m, newdata = nd[-1, ], type = "response")), tolerance = 1e-6)

# vcov = "unconditional": columns which cannot be compared do not block the
# match of `newdata` rows to model-data rows, but must agree on matched rows
d <- mtcars
d$l <- as.list(seq_len(nrow(d)))
m <- lm(mpg ~ wt * hp, d)
v <- vcovUnconditional("HC0")
expect_equal(avg_predictions(m, newdata = d[1:10, ], vcov = v)$std.error, 0.9118464, tolerance = 1e-6)
expect_equal(avg_predictions(m, newdata = d[1:10, c("mpg", "wt", "hp")], vcov = v)$std.error, 0.9118464, tolerance = 1e-6)
z <- d[1:10, ]
z$l <- rev(z$l)
expect_error(avg_predictions(m, newdata = z, vcov = v), pattern = "original model-data rows")
if (requireNamespace("haven", quietly = TRUE)) {
    d <- mtcars
    d$hp <- haven::labelled(d$hp, c(low = 52))
    m <- lm(mpg ~ wt * hp, d)
    expect_equal(avg_predictions(m, newdata = d[1:10, ], vcov = v)$std.error, 0.9118464, tolerance = 1e-6)
    expect_equal(avg_predictions(m, newdata = d[10:1, c("mpg", "wt", "hp")], vcov = v)$std.error, 0.9118464, tolerance = 1e-6)
}
# repeated copies of a model-data row identify that row
m <- lm(mpg ~ wt + hp, mtcars)
a <- avg_predictions(m, newdata = mtcars[c(1, 1, 2), ], vcov = v)
b <- avg_predictions(m, newdata = mtcars[1:2, ], wts = c(2, 1), vcov = v)
expect_equal(a$std.error, 0.6451232, tolerance = 1e-6)
expect_equal(a$std.error, b$std.error)

# a user column which starts like the hidden row id is not internal
d <- transform(mtcars, marginaleffects_rowid_user = hp)
m <- lm(mpg ~ wt + marginaleffects_rowid_user, d)
expect_equivalent(predictions(m)$estimate, fitted(m))

# relabelling a result is not a subset or a reorder
m <- lm(mpg ~ wt + hp, mtcars)
cmp <- avg_comparisons(m)
h1 <- hypotheses(cmp, "b1 = b2")
cmp$term <- c("Horsepower", "Weight")
h2 <- hypotheses(cmp, "b1 = b2")
expect_equal(h2$estimate, h1$estimate)
expect_equal(h2$std.error, h1$std.error)
p <- avg_predictions(m, by = "cyl")
V <- vcov(p)
z <- p
z$cyl <- factor(z$cyl, labels = c("four", "six", "eight"))
expect_equal(vcov(z), V)
expect_error(vcov(p[1:2, ]), pattern = "subset or reordered")
expect_error(vcov(p[3:1, ]), pattern = "subset or reordered")
# also when the identifying columns are dropped
z <- p[3:1, ]
z$cyl <- NULL
expect_error(vcov(z), pattern = "subset or reordered")

# plot_predictions(points = ): observed responses on the scale of the predictions
has_points <- function(p) any(vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))
old_safe <- options(marginaleffects_safe = TRUE)
if (requireNamespace("plm", quietly = TRUE)) {
    data("Grunfeld", package = "plm")
    m <- plm::plm(inv ~ value + capital, data = Grunfeld, model = "within")
    expect_true(has_points(plot_predictions(m, condition = "value", points = 0.5, vcov = FALSE)))
    m <- plm::plm(log(inv) ~ value + capital, data = Grunfeld, model = "within")
    expect_warning(plot_predictions(m, condition = "value", points = 0.5, vcov = FALSE), pattern = "omitted")
}
if (requireNamespace("rms", quietly = TRUE)) {
    # the linear predictor of a model with an identity link
    m <- rms::ols(mpg ~ hp + wt, data = mtcars)
    expect_true(has_points(plot_predictions(m, condition = "hp", points = 0.5)))
}
if (requireNamespace("mgcv", quietly = TRUE)) {
    # a list of formulas
    m <- mgcv::gam(list(mpg ~ s(hp), ~1), family = mgcv::gaulss(), data = mtcars)
    expect_true(has_points(plot_predictions(m, condition = "hp", points = 0.5)))
}
if (requireNamespace("parsnip", quietly = TRUE)) {
    # no formula to inspect
    m <- parsnip::fit(parsnip::linear_reg(), mpg ~ hp + wt, data = mtcars)
    expect_true(has_points(plot_predictions(m, condition = "hp", points = 0.5, vcov = FALSE)))
}
m <- glm(mpg ~ wt, data = mtcars)
expect_true(has_points(plot_predictions(m, condition = "wt", points = 0.5, type = "link")))
options(old_safe)

# counterfactual grids of rows of the model data, built with the model or in
# the `newdata` argument, carry the ids of their model-data rows
m <- lm(mpg ~ hp * wt + am, mtcars)
v <- vcovUnconditional("HC0")
ref <- avg_predictions(m, variables = list(hp = c(100, 200)), vcov = v)
a <- avg_predictions(m, newdata = datagrid(newdata = mtcars, hp = c(100, 200), grid_type = "counterfactual"), by = "hp", vcov = v)
expect_equal(a$std.error, ref$std.error)
g <- datagrid(model = m, newdata = mtcars, hp = c(100, 200), grid_type = "counterfactual")
expect_false(any(grepl("^marginaleffects_rowid", colnames(g))))
expect_equal(avg_predictions(m, newdata = g, by = "hp", vcov = v)$std.error, ref$std.error)
# a subset in another order
s <- mtcars[c(30, 5, 12, 20, 8), ]
ref <- avg_predictions(m, newdata = s, variables = list(hp = c(100, 200)), vcov = v)
a <- avg_predictions(m, newdata = datagrid(newdata = s, hp = c(100, 200), grid_type = "counterfactual"), by = "hp", vcov = v)
expect_equal(a$std.error, ref$std.error)
g <- datagrid(model = m, newdata = s, hp = c(100, 200), grid_type = "counterfactual")
expect_equal(g$rowidcf, rep(1:5, 2))
expect_equal(avg_predictions(m, newdata = g, by = "hp", vcov = v)$std.error, ref$std.error)
ref <- avg_predictions(m, newdata = s[3:5, ], variables = list(hp = c(100, 200)), vcov = v)
expect_equal(avg_predictions(m, newdata = g[g$rowidcf > 2, ], by = "hp", vcov = v)$std.error, ref$std.error)
# Without the stored source rows, assigned counterfactual values cannot identify observations.
g <- datagrid(newdata = mtcars, hp = c(100, 200), grid_type = "counterfactual")
expect_error(avg_predictions(m, newdata = g[, names(g)], by = "hp", vcov = v), pattern = "datagrid\\(model")
if (requireNamespace("fwb", quietly = TRUE) && packageVersion("fwb") > "0.5.0") {
    set.seed(1)
    a <- inferences(
        avg_predictions(m, newdata = datagrid(newdata = mtcars, am = 0:1, grid_type = "counterfactual"), by = "am"),
        method = "fwb", R = 20)
    set.seed(1)
    b <- inferences(
        avg_predictions(m, newdata = datagrid(am = 0:1, grid_type = "counterfactual"), by = "am"),
        method = "fwb", R = 20)
    expect_equal(a$std.error, b$std.error)
}

# bootstrap refits do not apply a positional `subset` again to the fitted rows
m1 <- lm(mpg ~ wt + hp, mtcars, subset = 11:30)
m2 <- lm(mpg ~ wt + hp, mtcars[11:30, ])
for (method in c("boot", "rsample")) {
    if (requireNamespace(method, quietly = TRUE)) {
        set.seed(1)
        a <- inferences(avg_predictions(m1), method = method, R = 20)
        set.seed(1)
        b <- inferences(avg_predictions(m2), method = method, R = 20)
        expect_equal(a$conf.low, b$conf.low)
        expect_equal(a$conf.high, b$conf.high)
    }
}
# refit() on the original data still applies it
x <- avg_predictions(m1)
expect_equivalent(refit(x, data = mtcars)$estimate, x$estimate)

# plot_predictions(points = ): censored responses and location parameters
old_safe <- options(marginaleffects_safe = TRUE)
if (requireNamespace("AER", quietly = TRUE)) {
    m <- AER::tobit(mpg ~ hp + wt, data = mtcars)
    expect_true(has_points(plot_predictions(m, condition = "hp", points = 0.5)))
    m <- AER::tobit(log(mpg) ~ hp + wt, data = mtcars)
    expect_warning(plot_predictions(m, condition = "hp", points = 0.5), pattern = "omitted")
}
if (requireNamespace("crch", quietly = TRUE)) {
    m <- crch::crch(mpg ~ hp + wt | 1, data = mtcars)
    expect_true(has_points(plot_predictions(m, condition = "hp", points = 0.5, type = "location")))
}
options(old_safe)

# a `transform` which is not elementwise has no diagonal jacobian
m <- lm(mpg ~ wt + hp, mtcars)
p <- predictions(m, transform = function(x) x - mean(x))
expect_error(vcov(p), pattern = "elementwise")
expect_equal(dim(vcov(predictions(m, transform = exp))), c(32L, 32L))

# Issue #1803, Roborev review of the fixes above

# a `transform` which uses another estimate is detected wherever that estimate is
m <- lm(mpg ~ wt + hp, mtcars)
for (n in 2:5) {
    for (k in seq_len(n)) {
        p <- predictions(m, newdata = mtcars[seq_len(n), ], transform = function(x) x - x[k])
        expect_error(vcov(p), pattern = "elementwise")
    }
    p <- predictions(m, newdata = mtcars[seq_len(n), ], transform = exp)
    expect_equal(dim(vcov(p)), c(n, n))
}

# rows with equal estimates: a permutation is not a relabelling
p <- avg_predictions(lm(mpg ~ wt + factor(cyl), mtcars), by = "cyl")
mfx <- attr(p, "marginaleffects")
p$estimate[2] <- mfx@row_keys$estimate[2] <- p$estimate[1]
attr(p, "marginaleffects") <- mfx
expect_equal(dim(vcov(p)), c(3L, 3L))
expect_error(vcov(p[c(2, 1, 3), ]), pattern = "subset or reordered")
q <- p
q$cyl <- c("four", "six", "eight")
expect_equal(dim(vcov(q)), c(3L, 3L))

# imputations with different levels of a numeric variable are not pooled
if (requireNamespace("mice", quietly = TRUE)) {
    set.seed(1)
    d1 <- data.frame(x = rep(c(1, 2, 3), 20), z = rnorm(60))
    d1$y <- d1$x + d1$z + rnorm(60)
    d2 <- d1
    d2$x[d2$x == 3] <- 4
    mira <- mice::as.mira(list(lm(y ~ x + z, d1), lm(y ~ x + z, d2)))
    expect_error(avg_predictions(mira, variables = "x"), pattern = "differ across imputations")
    mira <- mice::as.mira(list(lm(y ~ x + z, d1), lm(y ~ x + z, d1[60:1, ])))
    expect_equal(avg_predictions(mira, variables = "x")$x, c(1, 2, 3))
}

# bootstrap refits never apply a `subset` again to the fitted rows
m0 <- lm(mpg ~ wt + hp, mtcars[11:32, ])
m1 <- lm(mpg ~ wt + hp, mtcars, subset = seq_along(wt) > 10)
for (method in c("boot", "rsample", "fwb")) {
    if (requireNamespace(method, quietly = TRUE) && (method != "fwb" || packageVersion("fwb") > "0.5.0")) {
        set.seed(1)
        a <- inferences(avg_predictions(m1), method = method, R = 20)
        set.seed(1)
        b <- inferences(avg_predictions(m0), method = method, R = 20)
        expect_equal(a$conf.low, b$conf.low)
        expect_equal(a$conf.high, b$conf.high)
    }
}
# a `subset` on a variable which is not in the model
if (requireNamespace("boot", quietly = TRUE)) {
    m0 <- lm(mpg ~ wt + hp, mtcars[mtcars$cyl == 4, ])
    m1 <- lm(mpg ~ wt + hp, mtcars, subset = cyl == 4)
    set.seed(1)
    a <- inferences(avg_predictions(m1), method = "boot", R = 20)
    set.seed(1)
    b <- inferences(avg_predictions(m0), method = "boot", R = 20)
    expect_equal(a$conf.low, b$conf.low)
    expect_equal(a$conf.high, b$conf.high)
}

# a contrast stored in a row must not cancel when the estimates take equal steps
m <- lm(mpg ~ 1, mtcars)
p <- predictions(m, newdata = mtcars[1:6, ], transform = function(x) {
    x[5] <- (x[1] - x[2]) - (x[3] - x[4])
    x
})
expect_error(vcov(p), pattern = "elementwise")

# a fixed grid which holds every observed value, one of them rare: resamples
# without that value estimate the same quantities
set.seed(1)
d <- data.frame(x = c(rep(1:2, 20), 3), z = rnorm(41))
d$y <- d$x + d$z + rnorm(41)
m <- lm(y ~ x + z, d)
if (requireNamespace("boot", quietly = TRUE)) {
    set.seed(1)
    b <- inferences(avg_predictions(m, variables = list(x = c(1, 2, 3))), method = "boot", R = 20)
    expect_equal(nrow(b), 3L)
    expect_false(anyNA(b$conf.low))
}

# observations with zero weights are fitted rows too
d <- mtcars
d$w <- 1
d$w[15] <- 0
m0 <- lm(mpg ~ wt + hp, d[11:32, ], weights = w)
m1 <- lm(mpg ~ wt + hp, d, subset = seq_along(wt) > 10, weights = w)
if (requireNamespace("boot", quietly = TRUE)) {
    set.seed(1)
    a <- inferences(avg_predictions(m1), method = "boot", R = 20)
    set.seed(1)
    b <- inferences(avg_predictions(m0), method = "boot", R = 20)
    expect_equal(a$conf.low, b$conf.low)
    expect_equal(a$conf.high, b$conf.high)
}

# a grouping column named like an argument of paste()
d <- mtcars
d$sep <- d$cyl
p <- avg_predictions(lm(mpg ~ wt, d), by = "sep")
p$sep <- c("a", "b", "c")
expect_equal(dim(vcov(p)), c(3L, 3L))

# Issue #1803, third Roborev pass

# tied estimates: `min()` moves only when one of them goes down
m <- lm(mpg ~ factor(cyl), mtcars)
p <- predictions(m, newdata = mtcars[c(3, 5, 7), ], transform = function(x) x - min(x))
expect_error(vcov(p), pattern = "elementwise")
p <- predictions(m, newdata = mtcars[c(3, 8, 5), ], transform = function(x) x - max(x))
expect_error(vcov(p), pattern = "elementwise")
p <- predictions(m, newdata = mtcars[c(3, 5, 7), ], transform = function(x) log(x))
expect_equal(dim(vcov(p)), c(3L, 3L))

# a row which takes the keys of another row with the same estimate may be that row
p <- avg_predictions(lm(mpg ~ wt + factor(cyl), mtcars), by = "cyl")
mfx <- attr(p, "marginaleffects")
p$estimate[2] <- mfx@row_keys$estimate[2] <- p$estimate[1]
attr(p, "marginaleffects") <- mfx
expect_error(vcov(p[c(1, 1, 3), ]), pattern = "subset or reordered")
q <- p
q$cyl <- c("four", "six", "eight")
expect_equal(dim(vcov(q)), c(3L, 3L))

# imputations where a numeric variable is a set of levels in one and summarized
# by quantiles in another are not pooled
if (requireNamespace("mice", quietly = TRUE)) {
    set.seed(1)
    d1 <- data.frame(x = rep(1:5, 12), z = rnorm(60))
    d1$y <- d1$x + d1$z + rnorm(60)
    d2 <- d1
    d2$x[1] <- 6
    mira <- mice::as.mira(list(lm(y ~ x + z, d1), lm(y ~ x + z, d2)))
    expect_error(avg_predictions(mira, variables = "x"), pattern = "differ across imputations")
}


# `newdata = filter(...)` with a predicate over every column, such as
# `if_all(everything(), ...)`, also tested the hidden column which numbers the
# rows of the model data, and selected other rows (regression in #1805).
if (requiet("dplyr")) {
    set.seed(1)
    dat_all <- data.frame(y = rnorm(100, 50), x = rnorm(100, 50))
    mod_all <- lm(y ~ x, data = dat_all)
    p <- predictions(mod_all, newdata = filter(if_all(everything(), ~ .x > 10)), vcov = FALSE)
    expect_equal(nrow(p), 100)
    p <- predictions(mod_all, newdata = filter(if_all(where(is.numeric), ~ .x > 10)), vcov = FALSE)
    expect_equal(nrow(p), 100)
    p <- avg_predictions(mod_all, newdata = filter(if_all(everything(), ~ .x > 10)), vcov = "unconditional")
    ref <- avg_predictions(mod_all, vcov = "unconditional")
    expect_equivalent(p$estimate, ref$estimate, tolerance = 1e-10)
    expect_equivalent(p$std.error, ref$std.error, tolerance = 1e-10)

    # other predicates still trace the rows back to the model data, so that
    # identical rows of the model data are told apart
    dat_dup <- mtcars[c(1:32, 1:10), c("am", "hp", "wt", "vs")]
    mod_dup <- suppressWarnings(glm(vs ~ am * hp + wt, data = dat_dup, family = binomial))
    ref <- avg_comparisons(mod_dup, variables = "hp", by = "am", vcov = "unconditional")
    ref <- ref[ref$am == 1, ]
    for (att in list(
        avg_comparisons(mod_dup, variables = "hp", newdata = filter(am == 1), vcov = "unconditional"),
        avg_comparisons(mod_dup, variables = "hp", newdata = subset(am == 1), vcov = "unconditional"))) {
        expect_equivalent(att$estimate, ref$estimate, tolerance = 1e-10)
        expect_equivalent(att$std.error, ref$std.error, tolerance = 1e-10)
    }
}


# Rows of the model data which tie on every column were treated as
# interchangeable when matched by value, even when fitting weights supplied
# outside the data made them contribute differently to the fit, and when a
# user-built `newdata` repeated a row more often than the model data held
# copies of it. Both are ambiguous, and now raise an error. A grid which
# repeats every row once per counterfactual value is not. PR #1793.
dat_tie <- data.frame(y = c(10, 20, 40, 11, 20, 40), x = c(4, 5, 6, 7, 5, 6))
mod_tie <- lm(y ~ x, data = dat_tie, weights = c(1, 9, 25, 2, 1, 1))
expect_error(
    avg_predictions(mod_tie, newdata = dat_tie[c(1, 4, 5, 6), ], vcov = "unconditional"),
    pattern = "identify a unique row")
mod_tie <- lm(y ~ x, data = dat_tie)
expect_error(
    avg_predictions(mod_tie, newdata = dat_tie[c(1:6, 2), ], vcov = "unconditional"),
    pattern = "identify a unique row")
p <- avg_predictions(mod_tie, newdata = dat_tie[c(1, 4, 5, 6), ], vcov = "unconditional")
ref <- avg_predictions(mod_tie, newdata = subset(seq_len(nrow(dat_tie)) %in% c(1, 4, 5, 6)), vcov = "unconditional")
expect_equivalent(p$std.error, ref$std.error, tolerance = 1e-10)
p <- avg_predictions(mod_tie, variables = list(x = c(4, 5)), newdata = dat_tie, vcov = "unconditional")
ref <- avg_predictions(mod_tie, variables = list(x = c(4, 5)), vcov = "unconditional")
expect_equivalent(p$std.error, ref$std.error, tolerance = 1e-10)


# A model fitted on every row of the data in another order, as with
# `subset = n:1`, gave unconditional standard errors which paired the scores,
# in fitted order, with the model data, in the original order. PR #1793.
set.seed(75)
dat_perm <- data.frame(x = rnorm(60), z = rbinom(60, 1, 0.5))
dat_perm$y <- rnorm(60, dat_perm$x)
dat_perm$g <- rbinom(60, 1, 0.5)
ref <- avg_predictions(lm(y ~ x + z, data = dat_perm), by = "g", vcov = "unconditional")
p <- avg_predictions(lm(y ~ x + z, data = dat_perm, subset = 60:1), by = "g", vcov = "unconditional")
expect_equivalent(p$estimate, ref$estimate, tolerance = 1e-10)
expect_equivalent(p$std.error, ref$std.error, tolerance = 1e-10)


# `inferences(method = "fwb")` on unit-level `predictions(variables = )` failed:
# the stored `newdata` already holds one copy of each row per value, and the
# replayed call expanded it again. With `wts`, the replay expected one weight
# per expanded row. PR #1793.
if (requireNamespace("fwb", quietly = TRUE) && packageVersion("fwb") > "0.5.0") {
    mod_cf <- lm(mpg ~ am + hp, data = mtcars)
    p <- predictions(mod_cf, variables = list(am = 0:1), vcov = FALSE)
    x <- suppressWarnings(inferences(p, method = "fwb", R = 5))
    expect_equal(nrow(x), 64)
    expect_equivalent(x$estimate, p$estimate)
    p <- predictions(mod_cf, variables = list(am = 0:1), newdata = mtcars[1:4, ], wts = 1:4, vcov = FALSE)
    x <- suppressWarnings(inferences(p, method = "fwb", R = 5))
    expect_equal(nrow(x), 8)

    # same draws as a bootstrap which reweights the averaging
    stat <- function(data, w) {
        fit <- lm(mpg ~ am + hp, data = data, weights = w)
        nd <- data[1:4, ]
        ww <- w[1:4] * 1:4
        sapply(0:1, function(v) {
            nd$am <- v
            sum(ww * predict(fit, nd)) / sum(ww)
        })
    }
    set.seed(48103)
    ref <- fwb::fwb(mtcars, stat, R = 20, verbose = FALSE)
    set.seed(48103)
    x <- suppressWarnings(inferences(
        avg_predictions(mod_cf, variables = list(am = 0:1), newdata = mtcars[1:4, ], wts = 1:4, by = "am"),
        method = "fwb", R = 20))
    expect_equivalent(attr(x, "marginaleffects")@draws, t(ref$t))
}


# Issue #1810: the `vcov` shorthands ignored `R`, `conf_type`, and
# `data_train`. These fell through to `...`: the bootstrap ran the default
# 1,000 replicates and warned about the unknown argument in each of them.
warnings_1810 <- function(expr) {
    msg <- character()
    out <- withCallingHandlers(expr, warning = function(w) {
        msg <<- c(msg, conditionMessage(w))
        invokeRestart("muffleWarning")
    })
    list(out = out, unknown = any(grepl("not known to be supported", msg)))
}
mod_1810 <- lm(mpg ~ hp + wt, data = mtcars)
methods_1810 <- c("simulation", Filter(requiet, c("boot", "rsample", "fwb")))
for (method in methods_1810) {
    for (fun in list(avg_predictions, avg_comparisons, avg_slopes)) {
        # the shorthand is the same as a call to `inferences()`
        set.seed(1810)
        short <- warnings_1810(fun(mod_1810, vcov = method, R = 12))
        set.seed(1810)
        long <- warnings_1810(inferences(fun(mod_1810, vcov = FALSE), method = method, R = 12))
        expect_false(short$unknown, info = method)
        expect_equal(ncol(components(short$out, "draws")), 12, info = method)
        expect_equivalent(components(short$out, "draws"), components(long$out, "draws"), info = method)
        expect_equivalent(short$out$conf.low, long$out$conf.low, info = method)
        expect_equivalent(short$out$conf.high, long$out$conf.high, info = method)
    }
}

if (requiet("boot")) {
    # `conf_type` and `data_train`
    set.seed(1810)
    short <- warnings_1810(avg_predictions(mod_1810, vcov = "boot", R = 30, conf_type = "norm", data_train = mtcars[1:25, ]))
    set.seed(1810)
    long <- inferences(avg_predictions(mod_1810, vcov = FALSE), method = "boot", R = 30, conf_type = "norm", data_train = mtcars[1:25, ])
    expect_false(short$unknown)
    expect_equal(nrow(components(short$out, "inferences")$data), 25)
    expect_equivalent(short$out$conf.low, long$conf.low)
    expect_equivalent(short$out$conf.high, long$conf.high)

    # arguments which are local to the calling function, or forwarded through `...`
    fun_1810 <- function() {
        nd <- head(mtcars, 3)
        k <- 6
        predictions(mod_1810, newdata = nd, vcov = "boot", R = k)
    }
    p <- warnings_1810(fun_1810())
    expect_false(p$unknown)
    expect_equal(dim(components(p$out, "draws")), c(3, 6))
    fun_1810 <- function(...) avg_slopes(mod_1810, ...)
    p <- warnings_1810(fun_1810(vcov = "boot", R = 5))
    expect_false(p$unknown)
    expect_equal(ncol(components(p$out, "draws")), 5)
    p <- warnings_1810(do.call(avg_comparisons, list(mod_1810, vcov = "boot", R = 5)))
    expect_false(p$unknown)
    expect_equal(ncol(components(p$out, "draws")), 5)
}

# multiple imputation: the call is replayed once per imputation
if (requiet("mice") && requiet("fwb")) {
    dat_1810 <- mtcars
    set.seed(1810)
    dat_1810$hp[sample(32, 6)] <- NA
    imp_1810 <- suppressWarnings(mice::mice(dat_1810, m = 3, printFlag = FALSE))
    mod_imp_1810 <- with(imp_1810, lm(mpg ~ hp + wt))
    for (fun in list(avg_predictions, avg_comparisons)) {
        p <- warnings_1810(fun(mod_imp_1810, vcov = "fwb", R = 7))
        expect_false(p$unknown)
        expect_equal(ncol(attr(p$out, "marginaleffects")@draws), 7)
    }
}


# PR #1812: the jacobian is transformed when it is requested, not in the
# original call
m <- glm(am ~ wt, data = mtcars, family = binomial)
calls <- 0
transform_count <- function(x) {
    calls <<- calls + 1
    exp(x)
}
for (fun in list(predictions, comparisons)) {
    calls <- 0
    p <- fun(m, transform = transform_count)
    # estimate, conf.low, conf.high
    expect_equal(calls, 3)
    link <- fun(m)
    expect_equivalent(
        components(p, "jacobian"),
        components(link, "jacobian") * exp(link$estimate),
        tolerance = 1e-6)
    # the result does not depend on when the transform is applied
    q <- p
    attr(q, "marginaleffects") <- components(p, "all")
    expect_identical(vcov(p), vcov(q))
}
# a variable used by `transform` is modified before the jacobian is requested
scale_1812 <- 2
p <- predictions(m, transform = function(x) x * scale_1812)
expect_equal(dim(vcov(p)), c(32L, 32L))
scale_1812 <- 3
expect_error(vcov(p), pattern = "no longer returns the same values")
expect_error(hypotheses(p, hypothesis = "b1 = b2"), pattern = "no longer returns the same values")
# post-hoc hypotheses() also refuses a transform which is not elementwise
p <- predictions(m, transform = function(x) x - mean(x))
expect_error(hypotheses(p, hypothesis = "b1 = b2"), pattern = "elementwise")


# PR #1793: assigning IDs before expanding a grid must account for fitting
# weights. Rows 5 and 6 match rows 2 and 3 by value but have different weights.
tied <- data.frame(
    y = c(10, 20, 40, 11, 20, 40),
    x = c(4, 5, 6, 7, 5, 6),
    z = c(1, 0, 1, 0, 0, 1))
fit_tied <- lm(y ~ x + z, data = tied, weights = c(1, 9, 25, 2, 1, 1))
ambiguous <- tied[c(1, 4, 5, 6), ]
expect_error(
    avg_predictions(fit_tied, newdata = ambiguous, variables = list(z = 0:1),
        by = "z", vcov = "unconditional"),
    pattern = "identify a unique row")
grid_tied <- datagrid(model = fit_tied, newdata = ambiguous, z = 0:1,
    grid_type = "counterfactual")
expect_error(
    avg_predictions(fit_tied, newdata = grid_tied, by = "z", vcov = "unconditional"),
    pattern = "identify a unique row")
identified <- avg_predictions(fit_tied, newdata = subset(seq_len(6) %in% c(1, 4, 5, 6)),
    variables = list(z = 0:1), by = "z", vcov = "unconditional")
expect_true(all(is.finite(identified$std.error)))
