source("helpers.R")
using("marginaleffects")

# Only requested predictors should split the comparison groups.
d <- transform(mtcars, type = hp, contrastDose = am)
m <- glm(vs ~ wt + type + contrastDose, data = d, family = binomial)
lo <- predict(m, transform(d, wt = 2), type = "response")
hi <- predict(m, transform(d, wt = 4), type = "response")
ref <- as.numeric(tapply(hi, d$am, mean) / tapply(lo, d$am, mean))
a <- avg_comparisons(m, variables = list(wt = c(2, 4)), comparison = "ratio",
    by = "contrastDose")
b <- avg_comparisons(m, variables = list(wt = c(2, 4)), comparison = "ratio",
    by = data.frame(contrastDose = 0:1, by = c("a", "b")))
expect_equivalent(a$estimate, ref)
expect_equivalent(b$estimate, ref)
expect_false(any(c("type", "contrastDose") %in% names(b)))

# The grouping key and the degrees of freedom have independent values.
h <- data.frame(term = letters[1:4], estimate = c(1, 3, 1, 3), df = c(2, 2, 100, 100))
a <- hypotheses(h, ~ sequential | df, vcov = diag(4))
expect_equal(a$df_group, c(2, 100))
expect_equivalent(a$p.value, rep(2 * pnorm(-sqrt(2)), 2))
b <- hypotheses(h, ~ sequential | df, vcov = diag(4), df = 10)
expect_equal(b$df_group, c(2, 100))
expect_equivalent(b$p.value, rep(2 * pt(-sqrt(2), 10), 2))

# All three plot methods should display the conditioning values.
m <- lm(mpg ~ df * am, data = transform(mtcars, df = wt))
grid <- list(df = c(2, 3, 4))
p <- plot_predictions(m, condition = grid, draw = FALSE)
s <- plot_slopes(m, variables = "am", condition = grid, draw = FALSE)
cmp <- plot_comparisons(m, variables = "am", condition = grid, draw = FALSE)
expect_equivalent(p$df, grid$df)
expect_equivalent(s$df, grid$df)
expect_equivalent(cmp$df, grid$df)

# Standalone and nested counterfactual grids track the original rows
# through filtering and reordering. Ambiguous matches must still fail.
m <- lm(mpg ~ wt * am + I(wt^2), mtcars)
nd <- datagrid(newdata = mtcars[28:30, c("wt", "am")], am = 0, grid_type = "counterfactual")
nd <- datagrid(newdata = nd[c(3, 1), ], am = 0:1, grid_type = "counterfactual")
a <- avg_slopes(m, variables = "wt", newdata = nd, by = "am", vcov = "unconditional")
ref <- datagrid(model = m, newdata = mtcars[c(30, 28), ], am = 0:1, grid_type = "counterfactual")
b <- avg_slopes(m, variables = "wt", newdata = ref, by = "am", vcov = "unconditional")
expect_equal(a$std.error, b$std.error)
d <- rbind(mtcars, mtcars[1, ])
m <- lm(mpg ~ wt + am, d, weights = seq_len(nrow(d)))
nd <- datagrid(newdata = d[1:2, ], am = 0, grid_type = "counterfactual")
expect_error(avg_predictions(m, newdata = nd, vcov = "unconditional"), pattern = "unique row")

# A user-supplied negative ID must never mark an observation as factor padding.
d <- transform(mtcars, rowid = c(-1, 2:32))
m <- lm(mpg ~ wt, data = d)
p <- predictions(m, newdata = d)
expect_equal(nrow(p), nrow(d))
expect_equivalent(p$estimate, predict(m, d))
