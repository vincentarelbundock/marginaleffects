source("helpers.R")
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
