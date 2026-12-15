# Rscript r/sandbox/benchmark_plans.R path/to/baseline/r path/to/candidate/r
# Isolate namespaces, alternate run order and time only the public calls.
setup <- function(path) {
    pkgload::load_all(path, quiet = TRUE)
    data.table::setDTthreads(1)
    set.seed(22)
    d <- data.frame(y = rnorm(3000), x = rnorm(3000),
        f = factor(rep(letters[1:6], 500)), matrix(rnorm(90000), 3000))
    large <- lm(y ~ x * f, d)
    small <- lm(mpg ~ wt * hp, mtcars)
    cases <- list(
        small = function() predictions(small),
        grid = function() avg_predictions(large, variables = list(x = 1:15), vcov = FALSE),
        pairwise = function() avg_comparisons(large, variables = list(f = "pairwise"),
            newdata = d, vcov = FALSE),
        analytic = function() avg_comparisons(large, variables = "x", by = "f"),
        numeric = function() avg_slopes(large, variables = "x", by = "f")
    )
    run <- function() {
        vapply(names(cases), function(key) {
            options(marginaleffects_analytic_jacobian = key != "numeric")
            start <- proc.time()[["elapsed"]]
            cases[[key]]()
            1000 * (proc.time()[["elapsed"]] - start)
        }, numeric(1))
    }
    assign("time_cases", run, .GlobalEnv)
    invisible(run())
}

benchmark <- function(paths, iterations = 12L) {
    stopifnot(length(paths) == 2L)
    workers <- lapply(paths, function(path) callr::r_session$new())
    on.exit(lapply(workers, function(w) w$close()))
    for (i in 1:2) workers[[i]]$run(setup, list(normalizePath(paths[i])))
    times <- lapply(workers, function(w) list())
    for (i in seq_len(iterations)) {
        for (j in if (i %% 2L) 1:2 else 2:1) {
            times[[j]][[i]] <- workers[[j]]$run(function() get("time_cases", .GlobalEnv)())
        }
    }
    ms <- lapply(times, function(x) do.call(rbind, x))
    data.frame(baseline_ms = apply(ms[[1]], 2, median),
        candidate_ms = apply(ms[[2]], 2, median),
        paired_change_ms = apply(ms[[2]] - ms[[1]], 2, median))
}

print(benchmark(commandArgs(TRUE)))
