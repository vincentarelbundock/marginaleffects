# Run from the repository root or r/ with Rscript r/sandbox/estimand_algebra.R
# (drop the r/ prefix inside r/). No package installation required.
source(if (file.exists("R/sanitize_comparison.R")) "R/sanitize_comparison.R" else
    "r/R/sanitize_comparison.R")

# Compile trusted expressions once. Either the whole expression is rowwise
# (return the diagonal) or each prediction path crosses one mean (return
# the gradient of a scalar). x, eps and weights are fixed model inputs.
compile_algebra <- function(expr, weighted = FALSE) {
    partial <- list()
    visit <- function(node, seed = 1, reduced = FALSE) {
        if (is.name(node)) {
            key <- as.character(node)
            if (key %in% c("hi", "lo", "y")) {
                old <- partial[[key]]
                partial[[key]] <<- if (is.null(old)) seed else bquote(.(old) + .(seed))
            }
            return(invisible(NULL))
        }
        op <- as.character(node[[1]])
        a <- node[[2]]
        if (length(node) == 3L) b <- node[[3]]
        propagate <- function(arg, d) visit(arg, d, reduced)
        switch(op,
            "(" = propagate(a, seed),
            "-" = {
                propagate(a, seed)
                propagate(b, bquote(-.(seed)))
            },
            "*" = {
                propagate(a, bquote(.(seed) * .(b)))
                propagate(b, bquote(.(seed) * .(a)))
            },
            "/" = {
                propagate(a, bquote(.(seed) / .(b)))
                propagate(b, bquote(-.(seed) * .(a) / .(b)^2))
            },
            log = propagate(a, bquote(.(seed) / .(a))),
            mean = {
                stopifnot(!reduced)
                scale <- if (weighted) quote(w / sum(w)) else quote(1 / n)
                visit(a, bquote(.(seed) * .(scale)), TRUE)
            },
            stop("Unknown primitive ", op)
        )
    }
    visit(expr)
    compile <- function(body_expr) {
        fn <- function(hi, lo, y, x, eps, w) NULL
        # Replace mean in both the value and the intermediate values
        # referenced by partials. Only sandbox definitions reach this code.
        replace_mean <- function(e) {
            if (!is.call(e)) return(e)
            if (identical(e[[1]], quote(mean))) return(call("weighted.mean", e[[2]], quote(w)))
            as.call(lapply(e, replace_mean))
        }
        if (weighted) body_expr <- replace_mean(body_expr)
        body(fn) <- body_expr
        environment(fn) <- globalenv()
        compiler::cmpfun(fn)
    }
    terms <- lapply(partial, function(d) bquote(rep_len(.(d), n)))
    result <- as.call(c(list(quote(list)), terms))
    list(value = compile(expr), gradient = compile(bquote({
        n <- length(hi)
        .(result)
    })))
}

definitions <- alist(
    prediction = y,
    difference = hi - lo,
    ratio = hi / lo,
    lift = (hi - lo) / lo,
    lnratio = log(hi / lo),
    dydx = (hi - lo) / eps,
    dyex = (hi - lo) / eps * x,
    eydx = (hi - lo) / eps / y,
    eyex = (hi - lo) / eps * (x / y)
)
averages <- lapply(definitions, function(e) call("mean", e))
averages$ratio <- quote(mean(hi) / mean(lo))
averages$lift <- quote(mean(hi - lo) / mean(lo))
averages$lnratio <- quote(log(mean(hi) / mean(lo)))
averages$mean_of_ratios <- quote(mean(hi / lo))
variants <- function(expressions, suffix = "", weighted = FALSE) {
    setNames(lapply(expressions, compile_algebra, weighted = weighted),
        paste0(names(expressions), suffix))
}
algebra <- c(variants(definitions), variants(averages, "avg"), variants(averages, "avgwts", TRUE))

set.seed(47)
inputs <- function(n) list(hi = runif(n, .4, .9), lo = runif(n, .2, .7),
    y = runif(n, .2, .8), x = runif(n, 1, 3), eps = .037, w = runif(n, .1, 2))
data <- inputs(7L)
data$w[1] <- 0
for (key in names(algebra)) {
    op <- algebra[[key]]
    value <- do.call(op$value, data)
    grad <- do.call(op$gradient, data)
    reference <- comparison_function_dict[[key]]
    if (startsWith(key, "prediction")) {
        expected <- switch(key, prediction = data$y, predictionavg = mean(data$y),
            predictionavgwts = weighted.mean(data$y, data$w))
        stopifnot(isTRUE(all.equal(value, expected)))
    } else if (is.null(reference)) {
        stopifnot(startsWith(key, "mean_of_ratios"))
        ratios <- data$hi / data$lo
        expected <- if (endsWith(key, "wts")) weighted.mean(ratios, data$w) else mean(ratios)
        stopifnot(isTRUE(all.equal(value, expected)))
    }
    if (!is.null(reference)) {
        expected <- do.call(reference, data[names(formals(reference))])
        stopifnot(isTRUE(all.equal(value, expected)))
        hand <- comparison_gradient_exact(key, data$hi, data$lo, data)
        if (!is.null(hand)) stopifnot(isTRUE(all.equal(grad[names(hand)], hand)))
    }
    for (side in names(grad)) {
        finite <- vapply(seq_along(data$hi), function(i) {
            up <- down <- data
            up[[side]][i] <- up[[side]][i] + 1e-6
            down[[side]][i] <- down[[side]][i] - 1e-6
            delta <- (do.call(op$value, up) - do.call(op$value, down)) / 2e-6
            if (length(delta) == 1L) delta else delta[i]
        }, numeric(1))
        stopifnot(max(abs(grad[[side]] - finite) / pmax(1, abs(finite))) < 1e-6)
    }
}
cat(length(algebra), "estimands passed value and derivative checks\n")

# Gradient only, precompiled and warmed. Production includes argument
# validation, whereas the prototype assumes valid vectors throughout.
bench <- function(key, n, iterations = if (n < 100) 20000L else 1000L) {
    d <- inputs(n)
    fn <- algebra[[key]]$gradient
    generated <- function() fn(d$hi, d$lo, d$y, d$x, d$eps, d$w)
    handwritten <- function() comparison_gradient_exact(key, d$hi, d$lo, d)
    elapsed <- function(f) {
        f()
        system.time(for (i in seq_len(iterations)) f())[["elapsed"]] * 1e6 / iterations
    }
    data.frame(key, n, generated_us = elapsed(generated), handwritten_us = elapsed(handwritten))
}
cat("Microseconds per gradient. Only the handwritten path includes validation.\n")
for (n in c(12L, 4096L)) {
    print(do.call(rbind, lapply(c("difference", "dydx", "ratioavgwts", "liftavgwts",
        "lnratioavg"), bench, n = n)), row.names = FALSE)
}
