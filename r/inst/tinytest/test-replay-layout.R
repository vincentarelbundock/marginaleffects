source("helpers.R")
using("marginaleffects")

# A common permutation of all inputs passes a between-grid check. The
# recorded labels must still agree with the rows used by the Jacobian.
mod <- lm(mpg ~ wt + am, mtcars)
nd <- transform(mtcars[1:5, ], rowid = 1:5)
plan <- list(
    inputs = c(hi = "hi", lo = "lo"),
    predict_args = list(type = "response", hi = nd, lo = nd),
    layout = marginaleffects:::prediction_layout(nd)
)
replay <- marginaleffects:::plan_predict
expect_equivalent(replay(plan, mod)$hi, as.numeric(predict(mod, nd)))
plan$predict_args$hi <- plan$predict_args$lo <- nd[5:1, ]
expect_error(replay(plan, mod), pattern = "changed rows or outcome groups")
plan$inputs <- c(pred = "hi")
expect_error(replay(plan, mod), pattern = "changed rows or outcome groups")
plan$layout <- NULL
expect_equivalent(replay(plan, mod)$pred, rev(as.numeric(predict(mod, nd))))

# Shortcut labels replace the numbers on the plotted axis.
if (requiet("ggplot2") && packageVersion("ggplot2") >= "4.0.0") {
    p <- plot_predictions(mod, condition = list(am = "minmax"), rug = TRUE)
    marks <- ggplot2::ggplot_build(p)$data[[1]]$x
    expect_equal(tabulate(as.integer(marks)), tabulate(mtcars$am + 1L))

    old <- options(marginaleffects_safe = TRUE)
    expect_warning(
        p <- plot_predictions(mod, condition = list(wt = "minmax"), rug = TRUE),
        pattern = "x-axis rug was omitted"
    )
    options(old)
    expect_inherits(ggplot2::ggplot_build(p), "ggplot_built")
}
