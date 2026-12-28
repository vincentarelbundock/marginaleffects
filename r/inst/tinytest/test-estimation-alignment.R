source("helpers.R")
using("marginaleffects")

# Stacking grids can repeat row labels. Grouping and custom comparisons
# still refer to the four distinct input observations.
mod <- lm(mpg ~ hp * am + wt, mtcars)
nd <- transform(mtcars[c(4, 5, 1, 2), ], g = am, rowid = rep(1:2, 2))
hp <- coef(mod)["hp"] + 0:1 * coef(mod)["hp:am"]
out <- avg_comparisons(mod, variables = c("hp", "wt"), newdata = nd, by = "g")
expect_equal(out$g, c(0, 1, 0, 1))
expect_equivalent(out$estimate, c(hp, rep(coef(mod)["wt"], 2)))

out <- comparisons(
    mod, newdata = nd, cross = TRUE, vcov = FALSE,
    variables = list(hp = c(100, 150), am = 0:1),
    comparison = function(hi, lo, newdata) (hi - lo) * newdata$wt
)
hi <- predict(mod, transform(nd, hp = 150, am = 1))
lo <- predict(mod, transform(nd, hp = 100, am = 0))
expect_equivalent(out$estimate, (hi - lo) * nd$wt)

# Grouping columns must not shadow the aggregation inputs.
d <- transform(mtcars, estimate_source = am, agg = am, tmp_idx = am)
means <- as.numeric(tapply(predict(mod, d), d$am, mean))
for (key in c("estimate_source", "agg", "tmp_idx")) {
    out <- avg_predictions(mod, newdata = d, by = key)
    expect_equivalent(out$estimate, means)
}

d <- transform(mtcars, contrastDose = gear)
fit <- lm(mpg ~ hp * contrastDose, d)
out <- avg_comparisons(fit, variables = "hp", newdata = d)
expect_equivalent(out$estimate, mean(predict(fit, transform(d, hp = hp + 1)) - predict(fit, d)))

# A positional adapter must work for stacked terms and permuted input IDs.
# Doubling the estimates catches accidental dispatch to the base lm method.
local({
    adapter <- function(model, newdata, ...) {
        y <- 2 * predict(model, newdata)
        if (isTRUE(model$identity)) return(data.frame(estimate = y))
        if (isTRUE(model$subset_rows)) {
            i <- c(3L, 1L)
            return(data.frame(rowid = i, estimate = y[i]))
        }
        out <- data.frame(rowid = seq_along(y), estimate = y)
        if (isTRUE(model$with_draws)) attr(out, "posterior_draws") <- cbind(0.9 * y, y, 1.1 * y)
        out
    }
    assign("get_predict.positional_lm", adapter, envir = .GlobalEnv)
    on.exit(rm("get_predict.positional_lm", envir = .GlobalEnv), add = TRUE)
    class(mod) <- c("positional_lm", class(mod))
    d <- transform(nd, rowid = 4:1, plan = am, draws = am)
    out <- avg_slopes(mod, variables = c("hp", "wt"), newdata = d)
    expect_equivalent(out$estimate, 2 * c(mean(hp), coef(mod)["wt"]), tolerance = 1e-6)
    expect_equivalent(out$std.error[2], 2 * sqrt(vcov(mod)["wt", "wt"]), tolerance = 1e-4)
    out <- avg_comparisons(mod, variables = "hp", newdata = d, by = "g", vcov = FALSE)
    expect_equivalent(out$estimate, 2 * hp)

    mod$identity <- TRUE
    unit <- predictions(mod, newdata = d, vcov = FALSE)
    expect_equivalent(unit$estimate, 2 * predict(mod, d))
    mod$identity <- FALSE
    mod$subset_rows <- TRUE
    part <- predictions(mod, newdata = d, vcov = FALSE, df = 11:14)
    expect_equal(part$rowid, c(3L, 1L))
    expect_equal(part$rowid_predictor, d$rowid[c(3, 1)])
    expect_equal(part$wt, d$wt[c(3, 1)])
    expect_equal(part$df, c(13L, 11L))
    mod$subset_rows <- FALSE

    if (requiet("collapse")) {
        mod$with_draws <- TRUE
        for (key in c("plan", "draws")) {
            out <- avg_comparisons(mod, variables = "hp", newdata = d, by = key, vcov = FALSE)
            expect_equivalent(out$estimate, 2 * hp)
        }
        out <- avg_predictions(mod, newdata = d, by = "draws", vcov = FALSE)
        expect_equivalent(out$estimate, 2 * as.numeric(tapply(predict(mod, d), d$am, mean)))
    }
})

# A grouping key named labels must not mask the computed hypothesis labels.
x <- data.frame(labels = c(0, 0, 1, 1), term = c("a", "b", "a", "b"))
expect_equal(marginaleffects:::get_labels(x, hypothesis_by = "labels"), x$term)

expect_error(avg_comparisons(mod, by = "contrast_absent"), pattern = "contrast_absent")

# Source positions remain separate from genuine predictors, even when a
# predictor is itself named rowid or the preferred display alias is taken.
d <- transform(mtcars, rowid = rep(c(-2, 0, 7, 9), 8), source = am, rowid_predictor = vs)
fit <- lm(mpg ~ rowid * wt + source, d)
p <- predictions(fit)
expect_equivalent(p$estimate, predict(fit))
expect_equal(p$rowid, seq_len(nrow(d)))
expect_equal(p$rowid_predictor, d$vs)
expect_equal(p$rowid_predictor.1, d$rowid)
cmp <- comparisons(fit, variables = "rowid")
expect_equivalent(cmp$estimate, predict(fit, transform(d, rowid = rowid + 1)) - predict(fit))
expect_equivalent(avg_predictions(fit, by = "rowid")$estimate,
    as.numeric(tapply(predict(fit), d$rowid, mean)))


# Padding is private to the adapter, including its cached design matrix.
d <- transform(mtcars, cylinders = factor(cyl))
fit <- lm(mpg ~ wt + cylinders, d)
nd <- d[1:2, ]
p <- predictions(fit, newdata = nd)
ref <- components(p, "newdata")
expect_equal(nrow(ref), nrow(nd))
expect_equal(nrow(attr(ref, "marginaleffects_model_matrix")), nrow(nd))
expect_equivalent(p$estimate, predict(fit, nd))

# Editing display IDs does not change inference or expose IDs to hypotheses.
V <- vcov(p)
p$rowid <- NA_character_
expect_equal(vcov(p), V)
check_id <- function(x) {
    stopifnot(!"rowid" %in% names(x))
    data.frame(term = "mean", estimate = mean(x$estimate))
}
expect_equivalent(predictions(fit, newdata = nd, hypothesis = check_id)$estimate, mean(p$estimate))
nd$rowid <- c("a", "a")
check_data <- function(x) {
    stopifnot(identical(x$rowid, c("a", "a")))
    data.frame(term = "mean", estimate = mean(x$estimate))
}
expect_equivalent(predictions(fit, newdata = nd, hypothesis = check_data)$estimate, mean(p$estimate))

tied <- predictions(lm(mpg ~ 1, mtcars), newdata = nd)
expect_error(vcov(tied[2:1, ]), pattern = "subset or reordered")

# Inference columns left in `newdata` must not pass for new results
mod <- lm(mpg ~ hp + wt, mtcars)
clean <- mtcars[1:3, ]
for (fun in list(predictions, comparisons, slopes, avg_predictions, avg_comparisons)) {
    ref <- fun(mod, newdata = clean)
    for (col in c("std.error", "statistic", "conf.low", "conf.high", "p.value")) {
        stale <- clean
        stale[[col]] <- c(91, 92, 93)
        out <- fun(mod, newdata = stale)
        for (v in c("estimate", "std.error", "statistic", "p.value", "conf.low", "conf.high")) {
            expect_equal(out[[v]], ref[[v]], info = paste(col, v))
        }
        expect_equivalent(vcov(out), vcov(ref))
        expect_true(col %in% names(stale))
    }
}
stale <- predictions(mod, newdata = clean)
for (col in c("std.error", "conf.low", "conf.high")) stale[[col]] <- -1
for (fun in list(predictions, comparisons)) {
    out <- fun(mod, newdata = stale)
    ref <- fun(mod, newdata = clean)
    expect_equal(out$std.error, ref$std.error)
    expect_equal(out$conf.low, ref$conf.low)
    expect_equivalent(vcov(out), vcov(ref))
    expect_equal(hypotheses(out, "b1 = b2")$std.error, hypotheses(ref, "b1 = b2")$std.error)
}
# weights are read before the column is dropped
stale <- clean
stale$std.error <- 1:3
expect_equal(
    avg_predictions(mod, newdata = stale, wts = "std.error")$estimate,
    stats::weighted.mean(predict(mod, clean), 1:3)
)
# model data with these names are still rejected
bad <- transform(mtcars, std.error = hp)
expect_error(predictions(lm(mpg ~ std.error, bad)), pattern = "forbidden")

# Grouped comparisons keep the class and attributes of `labelled` factors
dat <- mtcars
dat$g <- structure(factor(dat$cyl), class = c("labelled", "factor"), label = "Cylinders")
mod <- lm(mpg ~ hp * g + wt, dat)
for (out in list(
    avg_comparisons(mod, variables = "hp", by = "g"),
    avg_comparisons(mod, variables = c("hp", "wt"), by = "g"),
    avg_slopes(mod, variables = "hp", by = "g"))) {
    expect_identical(class(out$g), c("labelled", "factor"))
    expect_identical(levels(out$g), levels(dat$g))
    expect_identical(attr(out$g, "label"), "Cylinders")
}

# A result reused as `newdata` restores a predictor called `rowid`.
set.seed(1)
d <- data.frame(rowid = sample(40) * 3 + 100, z = rnorm(40))
d$y <- d$rowid * 0.1 + d$z + rnorm(40)
m <- lm(y ~ rowid + z, data = d)
p <- predictions(m)
for (nd in list(p, as.data.frame(p))) {
    q <- predictions(m, newdata = nd)
    expect_equal(q$estimate, p$estimate)
    expect_equal(q$rowid_predictor, d$rowid)
    expect_equivalent(vcov(q), vcov(p))
}

expect_equal(predictions(m, newdata = p[5:9, ])$estimate, p$estimate[5:9])

# Never substitute generated identifiers for a missing predictor.
partial <- as.data.frame(p)
partial$rowid_predictor <- NULL
expect_error(predictions(m, newdata = partial), pattern = "original .*rowid.* missing")

# Plain data frames carry no alias record. Respect their literal column names.
plain <- transform(d, estimate = 1, rowid_predictor = 999)
expect_equal(predictions(m, newdata = plain)$estimate, p$estimate)
k <- lm(y ~ z, data = d)
expect_equal(
    predictions(k, newdata = data.frame(predictions(k, newdata = d)))$estimate,
    predictions(k)$estimate)

# Weights called `rowid` are restored too.
expect_equal(
    avg_predictions(m, newdata = p, wts = "rowid")$estimate,
    avg_predictions(m, wts = "rowid")$estimate)

# A result which had to use another name.
p <- predictions(m, newdata = transform(d, rowid_predictor = 1))
expect_equal(p$rowid_predictor.1, d$rowid)
expect_equal(predictions(m, newdata = p)$estimate, p$estimate)

# The new name fills a gap, so it is not the last of the series.
p <- predictions(m, newdata = transform(d, rowid_predictor.1 = 1))
expect_equal(p$rowid_predictor, d$rowid)
q <- predictions(m, newdata = p)
expect_equal(q$estimate, p$estimate)
expect_equal(q$rowid_predictor.1, rep(1, 40))

# In ordinary data, both columns are what they seem.
nd <- data.frame(rowid = 10, z = 0)
expect_equal(
    predictions(m, newdata = transform(nd, rowid_predictor = 999))$estimate,
    predictions(m, newdata = nd)$estimate)
