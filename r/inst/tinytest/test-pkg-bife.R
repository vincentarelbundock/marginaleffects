source("helpers.R")
# Unsupported since 0.14.0, because the numerical results are wrong. See #809 and #949.
#
# Cause: predict.bife() uses the fixed effect of each individual only when
# `X_new` is missing. With `X_new` and no `alpha_new`, it silently assigns the
# *mean* of the fixed effects to every row. get_predict.bife() always supplies
# `X_new`, so all our estimates are computed at the mean fixed effect.
#
# Illustration: probit LFP ~ KID1 + AGE + log(INCH) | ID, on the rows of
# bife::psid used in the fit:
#
#                           own effect    mean effect (ours)
#   average slope of AGE       0.0084         0.0102
#   average prediction         0.575          0.584
#
# The two sets of unit-level predictions have a correlation of only 0.21. The
# tests below could not detect this, because they compare our results to
# predict(X_new = ...), which makes the same substitution.
#
# To support `bife`:
# 1. get_predict.bife() must match rows to `model$alpha` by individual, and
#    pass the result to `alpha_new`.
# 2. Individuals whose outcome never varies are dropped from the fit and have no
#    fixed effect (7173 of 13149 rows in `psid`). Return NA or an error, not the
#    mean. bife::get_APEs() counts them as zero effects, so its average (0.0038
#    for AGE) differs from the average over the rows used in the fit.
# 3. Check whether standard errors must account for uncertainty in the fixed
#    effects. The delta method only uses the covariance of the coefficients.
# 4. Compare to predict() without `X_new`, not to predict(X_new = ...).
exit_file("bife is not supported")
using("marginaleffects")

requiet("bife")

mod <- bife(LFP ~ AGE + I(INCH / 1000) + KID1 + KID2 + KID3 | ID, data = psid)
dat <- get_modeldata(mod, additional_variables = "KID")
dat <- psid <- transform(dat, KID = ifelse(KID1 > 0, 1, 0))

# marginaleffects: bife: no validity
expect_slopes(mod)

# predictions: bife: no validity
# bife does not store the call, so get_call() does not work and get_data() can
# only retrieve from model.frame, which is shorter than the full data.
pred <- predictions(mod, newdata = dat, type = "response")
expect_equivalent(pred$estimate, predict(mod, newdata = dat, type = "response"))
expect_predictions(mod, newdata = dat, type = "response", n_row = nrow(dat))


# Issue 809
mod <- bife(LFP ~ KID + AGE + KID * AGE + log(INCH) | ID, data = psid, model = "probit")

s1 <- slopes(mod, variables = "AGE", newdata = psid)
setorder(s1, rowid)
xb <- predict(mod, type = "link", X_new = psid)
s2 <- dnorm(xb) * (coef(mod)["AGE"] + coef(mod)["KID:AGE"] * psid$KID)
expect_equivalent(s1$estimate, s2, tolerance = 1e-4)

s3 <- slopes(mod, variables = "AGE", by = "KID", newdata = psid)
s2 <- aggregate(estimate ~ KID, FUN = mean, data = s1)
expect_equivalent(s3$estimate, s2$estimate, tolerance = 1e-4)

mod <- bife::bias_corr(mod)
s1 <- avg_slopes(mod, variables = "AGE", by = "KID", newdata = psid)
xb <- predict(mod, type = "link", X_new = psid)
psid$s <- dnorm(xb) * (coef(mod)["AGE"] + coef(mod)["KID:AGE"] * psid$KID)
s2 <- aggregate(s ~ KID, FUN = mean, data = psid)
s2 <- s2[order(s2$KID), ]
s1 <- s1[order(s1$KID), ]
expect_equivalent(s1$estimate, s2$s, tolerance = 1e-4)
