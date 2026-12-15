wmean <- function(x, w) {
    stats::weighted.mean(x, w)
}

# These averages transform group means instead of averaging unit comparisons.
comparison_nonlinear_keys <- c("ratio", "lnratio", "lnor", "lift")

comparison_nonlinear_avg <- function(variables) {
    keys <- unlist(lapply(variables, function(v) v[["fun_key"]]), use.names = FALSE)
    nonlinear <- paste0(comparison_nonlinear_keys, "avg")
    length(keys) > 0 && all(keys %in% c(nonlinear, paste0(nonlinear, "wts")))
}

# Build the three variants once. Keep ordinary functions with explicit formals
# because the plan uses them to decide which predictions and arguments to supply.
comparison_family <- function(...) {
    unit <- list(...)
    average <- function(fun, key, weighted) {
        reduce <- function(expr) {
            if (weighted) call("wmean", expr, quote(w)) else call("mean", expr)
        }
        if (weighted) formals(fun) <- c(formals(fun), alist(w = ))
        if (key %in% comparison_nonlinear_keys) {
            # Ratio of means, not mean of ratios.
            inputs <- list(hi = reduce(quote(hi)), lo = reduce(quote(lo)))
            body(fun) <- do.call(substitute, list(body(fun), inputs))
        } else {
            body(fun) <- reduce(body(fun))
        }
        fun
    }
    variants <- function(weighted, suffix) {
        out <- Map(average, unit, names(unit), weighted)
        names(out) <- paste0(names(unit), suffix)
        out
    }
    c(unit, variants(FALSE, "avg"), variants(TRUE, "avgwts"))
}

comparison_function_dict <- c(
    comparison_family(difference = function(hi, lo) hi - lo),
    comparison_family(
        dydx = function(hi, lo, eps) (hi - lo) / eps,
        eyex = function(hi, lo, eps, y, x) (hi - lo) / eps * (x / y),
        eydx = function(hi, lo, eps, y, x) ((hi - lo) / eps) / y,
        dyex = function(hi, lo, eps, x) ((hi - lo) / eps) * x
    ),
    comparison_family(ratio = function(hi, lo) hi / lo),
    comparison_family(lnratio = function(hi, lo) log(hi / lo)),
    comparison_family(lnor = function(hi, lo) log((hi / (1 - hi)) / (lo / (1 - lo)))),
    # Preserve the order of operations for lift, including cancellation in hi - lo.
    list(
        lift = function(hi, lo) (hi - lo) / lo,
        liftavg = function(hi, lo) mean(hi - lo) / mean(lo),
        liftavgwts = function(hi, lo, w) wmean(hi - lo, w) / wmean(lo, w)
    ),
    comparison_family(expdydx = function(hi, lo, eps) (exp(hi) - exp(lo)) / eps)
)

# Draws are columns. Only the reduction changes for scalar comparisons.
comparison_draw_means <- lapply(
    comparison_function_dict[c("differenceavg", "ratioavg", "lnratioavg", "liftavg", "dydxavg")],
    function(fun) {
        body(fun) <- do.call(substitute, list(body(fun), list(mean = quote(colMeans))))
        fun
    }
)

# Exact derivatives of the built-in comparison functions.
#
# Every entry mirrors one closed-form definition in
# `comparison_function_dict` directly above, differentiated by hand with
# respect to the `hi` and `lo` prediction vectors. The two tables sit in one
# file so that a shorthand cannot be added or edited here without its
# derivative in view; R/inst/tinytest/test-comparison-registry.R asserts that
# they stay in step. Closed forms carry no step size, no structural
# assumption, and no verification burden: they are correct wherever they are
# finite, and where they are not finite the caller's finiteness check rejects
# the group and the estimand falls back to the numeric path.
#
# Only recorded built-ins are differentiated. A user-supplied comparison
# closure is arbitrary code, and no finite set of probe evaluations can prove
# structural facts about arbitrary code -- a function built to agree with the
# probes and disagree elsewhere defeats any such scheme. Unknown keys
# therefore return NULL and keep the whole estimand on the numeric
# whole-pipeline path.
#
# `eyex` and `eydx` never reach this table because their `y` formal marks
# their groups `uses_y`, which disqualifies the analytic path upstream.
comparison_gradient_exact <- function(fun_key, hi, lo, args) {
  n <- length(hi)

  # The derivative of an input is one for a row, or its normalized
  # weight when differentiating a mean.
  key <- sub("avg(wts)?$", "", fun_key)
  a <- 1
  if (key != fun_key) {
    if (endsWith(fun_key, "wts")) {
      w <- args[["w"]]
      if (
        !is.numeric(w) || length(w) != n || !all(is.finite(w)) || sum(w) == 0
      ) {
        return(NULL)
      }
      a <- w / sum(w)
    } else {
      a <- rep.int(1 / n, n)
    }

    # Ratios and odds transform the means. Slopes average the transformed
    # values, so their derivatives still use the original predictions.
    if (key %in% comparison_nonlinear_keys) {
      hi <- sum(a * hi)
      lo <- sum(a * lo)
    }
  }

  if (key %in% c("dydx", "dyex", "expdydx")) {
    eps <- args[["eps"]]
    if (
      !is.numeric(eps) || !length(eps) %in% c(1L, n) ||
        !all(is.finite(eps)) || any(eps == 0)
    ) {
      return(NULL)
    }
  }

  # Differences and linear slopes have opposite partial derivatives.
  opposite <- function(d) {
    if (key == fun_key) d <- rep_len(d, n)
    list(hi = d, lo = -d)
  }

  switch(fun_key,
    difference = ,
    differenceavg = ,
    differenceavgwts = opposite(a),
    dydx = ,
    dydxavg = ,
    dydxavgwts = opposite(a / eps),
    dyex = ,
    dyexavg = ,
    dyexavgwts = {
      x <- args[["x"]]
      if (!is.numeric(x) || !length(x) %in% c(1L, n)) {
        return(NULL)
      }
      opposite(a * x / eps)
    },
    # Lift is a ratio minus one and therefore has the same derivative.
    ratio = ,
    lift = ,
    ratioavg = ,
    ratioavgwts = ,
    liftavg = ,
    liftavgwts = list(hi = a / lo, lo = -a * hi / lo^2),
    lnratio = ,
    lnratioavg = ,
    lnratioavgwts = list(hi = a / hi, lo = -a / lo),
    lnor = ,
    lnoravg = ,
    lnoravgwts = list(hi = a / (hi * (1 - hi)), lo = -a / (lo * (1 - lo))),
    expdydx = ,
    expdydxavg = ,
    expdydxavgwts = list(hi = a * exp(hi) / eps, lo = -a * exp(lo) / eps),
    NULL
  )
}


# Comparison keys the derivative table above is not expected to handle: `eyex`
# and `eydx` and their averaged variants divide by the predicted outcome `y`,
# which marks their groups `uses_y` and disqualifies the analytic path
# upstream, so no closed form is recorded for them by design. Kept as data so
# the registry test can assert the exclusion rather than hardcode it twice.
comparison_gradient_excluded <- c(
    "eyex", "eydx",
    "eyexavg", "eydxavg",
    "eyexavgwts", "eydxavgwts"
)


comparison_label_dict <- local({
    labels <- list(
        difference = "%s - %s",
        dydx = "dY/dX",
        eyex = "eY/eX",
        eydx = "eY/dX",
        dyex = "dY/eX",
        ratio = "%s / %s",
        lnratio = "ln(%s / %s)",
        lnor = "ln(odds(%s) / odds(%s))",
        lift = "lift(%s, %s)",
        expdydx = "d exp(Y)/dX"
    )
    keys <- names(comparison_function_dict)
    out <- labels[sub("avg(wts)?$", "", keys)]
    names(out) <- keys
    out$ratioavg <- out$ratioavgwts <- "mean(%s) / mean(%s)"
    out$lnratioavg <- out$lnratioavgwts <- "ln(mean(%s) / mean(%s))"
    out
})

sanity_comparison <- function(comparison) {
    # wts versions are used internally but not available directly to users
    valid <- names(comparison_function_dict)
    valid <- valid[!grepl("wts$", valid)]
    checkmate::assert(
        checkmate::check_choice(comparison, choices = valid),
        checkmate::check_function(comparison)
    )
}


sanitize_transform <- function(x) {
    good <- c("exp", "ln")
    # issue #1115: sanitize_transform() wraps `transform` into a named list, so the assertion may fail when using `inferences()`
    if (isTRUE(checkmate::check_list(x, names = "named"))) {
        checkmate::assert(
            checkmate::check_choice(x[[1]], choices = good, null.ok = TRUE),
            checkmate::check_function(x[[1]])
        )
        x <- x[[1]]
    } else {
        checkmate::assert(
            checkmate::check_choice(x, choices = good, null.ok = TRUE),
            checkmate::check_function(x)
        )
    }

    if (is.null(x)) {
        return(x)
    }

    if (is.function(x)) {
        out <- list(x)
        names(out) <- deparse(substitute(x))
    } else if (x == "exp") {
        out <- list("exp" = exp)
    } else if (x == "ln") {
        out <- list("ln" = log)
    }

    return(out)
}
