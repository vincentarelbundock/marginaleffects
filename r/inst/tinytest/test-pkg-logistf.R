source("helpers.R")

# flac: the covariance matrix has syntactic names (`mpg.vs` instead of `mpg:vs`)
# This mock object allows a check without loading {logistf}.
b <- c("(Intercept)" = 1, "mpg" = 2, "mpg:vs" = 3)
V <- diag(3)
dimnames(V) <- list(make.names(names(b)), make.names(names(b)))
mock <- structure(list(coefficients = b, var = V), class = "flac")
expect_equal(colnames(get_vcov(mock)), names(b))
expect_equivalent(get_vcov(mock), V)

# {logistf} imports {formula.tools}, which registers an `as.character()` method
# for formulas. This breaks `fixest`, `MCMCglmm`, and others for the rest of the
# session, even after {logistf} is detached. Run this file in its own session:
# MARGINALEFFECTS_TEST_LOGISTF=true make r-testone testfile="inst/tinytest/test-pkg-logistf.R"
if (!identical(Sys.getenv("MARGINALEFFECTS_TEST_LOGISTF"), "true")) exit_file("breaks other tests: opt-in only")
requiet("logistf")


# logistf: no validity
mod <- logistf(am ~ mpg * vs, data = mtcars)
slo <- avg_slopes(mod)
expect_inherits(slo, "slopes")
cmp <- avg_comparisons(mod, variables = list(mpg = "sd"))
expect_inherits(cmp, "comparisons")
pre <- predictions(mod)
expect_inherits(pre, "predictions")

# flic: no validity
mod <- flic(am ~ mpg * vs, data = mtcars)
slo <- avg_slopes(mod)
expect_inherits(slo, "slopes")
cmp <- avg_comparisons(mod, variables = list(mpg = "sd"))
expect_inherits(cmp, "comparisons")
pre <- predictions(mod)
expect_inherits(pre, "predictions")

# flac: no validity
mod <- flac(am ~ mpg * vs, data = mtcars)
slo <- avg_slopes(mod)
expect_inherits(slo, "slopes")
cmp <- avg_comparisons(mod, variables = list(mpg = "sd"))
expect_inherits(cmp, "comparisons")
pre <- predictions(mod)
expect_inherits(pre, "predictions")

# flac: the covariance matrix has syntactic names (`mpg.vs` instead of `mpg:vs`)
mod <- flac(am ~ mpg * vs + factor(gear), data = mtcars)
expect_false(identical(colnames(mod$var), names(coef(mod))))
expect_equivalent(get_vcov(mod), mod$var)
expect_equal(colnames(get_vcov(mod)), names(coef(mod)))
link <- predictions(mod, type = "link")
X <- model.matrix(am ~ mpg * vs + factor(gear), data = mtcars)
expect_equivalent(link$estimate, drop(X %*% coef(mod)))
expect_equivalent(link$std.error, sqrt(diag(X %*% mod$var %*% t(X))), tolerance = 1e-5)

# important to avoid conflicts
detach("package:logistf", unload = TRUE)
