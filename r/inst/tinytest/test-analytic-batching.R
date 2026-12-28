source("helpers.R")
using("marginaleffects")

# Grouped scalar comparisons: one contraction for all groups must give the
# Jacobian of each group computed separately.
d <- transform(mtcars, cyl = factor(cyl))
mod <- glm(am ~ hp + vs, data = d, family = binomial())
for (comparison in c("differenceavg", "lnratioavg")) {
    all <- avg_comparisons(mod, variables = "vs", by = "cyl", comparison = comparison, wts = "wt", newdata = d)
    J <- components(all, "jacobian")
    expect_identical(components(all, "jacobian_method"), "analytic")
    for (k in levels(d$cyl)) {
        one <- avg_comparisons(mod, variables = "vs", comparison = comparison, wts = "wt", newdata = d[d$cyl == k, ])
        row <- which(as.character(all$cyl) == k)
        expect_equivalent(all$estimate[row], one$estimate, tolerance = 1e-10)
        expect_equivalent(all$std.error[row], one$std.error, tolerance = 1e-10)
        expect_equivalent(J[row, ], drop(components(one, "jacobian")), tolerance = 1e-10)
    }
}

# Simulation: one matrix product must match one model evaluation per draw.
batched <- function(expr) {
    expr <- substitute(expr)
    env <- parent.frame()
    ns <- asNamespace("marginaleffects")
    set.seed(1024)
    fast <- eval(expr, env)
    fun <- get("simulation_replay_linear", envir = ns)
    count <- new.env()
    count$used <- FALSE
    replace <- function(f) {
        unlockBinding("simulation_replay_linear", ns)
        assign("simulation_replay_linear", f, envir = ns)
        lockBinding("simulation_replay_linear", ns)
    }
    on.exit(replace(fun))
    replace(function(...) {
        count$used <- !is.null(fun(...))
        NULL
    })
    set.seed(1024)
    slow <- eval(expr, env)
    expect_equivalent(as.data.frame(fast), as.data.frame(slow), tolerance = 1e-10)
    expect_equivalent(attr(fast, "marginaleffects")@draws, attr(slow, "marginaleffects")@draws, tolerance = 1e-10)
    count$used
}
lin <- lm(mpg ~ hp * cyl + wt, data = d)
expect_true(batched(predictions(lin) |> inferences(method = "simulation", R = 20)))
expect_true(batched(avg_comparisons(lin, variables = "hp", by = "cyl") |> inferences(method = "simulation", R = 20)))
expect_true(batched(avg_predictions(mod, by = "vs", type = "response") |> inferences(method = "simulation", R = 20)))
expect_true(batched(avg_slopes(mod, type = "link") |> inferences(method = "simulation", R = 20)))
expect_true(batched(avg_comparisons(mod, variables = "hp", comparison = "lnratioavg") |> inferences(method = "simulation", R = 20)))
# Offsets keep one evaluation per draw.
off <- glm(carb ~ hp + offset(log(wt)), data = d, family = poisson())
expect_false(batched(avg_predictions(off, type = "response") |> inferences(method = "simulation", R = 20)))
