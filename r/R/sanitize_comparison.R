wmean <- function(x, w) {
    stats::weighted.mean(x, w)
}

# Match weighted.mean.default: zero-weight rows contribute nothing, even
# when a prediction is missing or infinite. Each column holds one draw.
comparison_col_wmean <- function(x, w) {
    if (any(w == 0)) {
        x <- x[w != 0, , drop = FALSE]
        w <- w[w != 0]
    }
    colSums(x * w) / sum(w)
}

# Compile the same arithmetic for point estimates and draw matrices. A
# reduction either applies to each input or to the completed comparison.
comparison_spec <- function(fun, label, nonlinear = FALSE, avg_label = label,
                            inputs = alist(hi = hi, lo = lo), keep_layout = NULL) {
    compile <- function(reducer = NULL, weighted = FALSE) {
        reduce <- function(expr) {
            if (is.null(reducer)) return(expr)
            if (weighted) call(reducer, expr, quote(w)) else call(reducer, expr)
        }
        if (weighted) formals(fun) <- c(formals(fun), alist(w = ))
        if (nonlinear) {
            body(fun) <- do.call(substitute, list(body(fun), lapply(inputs, reduce)))
        } else {
            body(fun) <- reduce(body(fun))
        }
        fun
    }
    variant <- function(point = NULL, draw = NULL, weighted = FALSE) {
        unit <- is.null(point)
        fn <- compile(point, weighted)
        arguments <- names(formals(fn))
        entry <- list(
            fun = fn, arguments = arguments, label = if (unit) label else avg_label,
            reduction = if (unit) "unit" else if (nonlinear) "inputs" else "outputs"
        )
        if (unit) entry$nonlinear <- nonlinear else entry$keep_layout <- keep_layout
        if (all(arguments %in% c("hi", "lo", "eps", "x", "w"))) {
            entry$draw_args <- setdiff(arguments, c("hi", "lo"))
            matrix_fun <- compile(draw, weighted)
            formals(matrix_fun) <- alist(hi = , lo = , eps = , x = , w = )
            entry$draw_fun <- matrix_fun
        }
        entry
    }
    list(
        unit = variant(),
        avg = variant("mean", "colMeans"),
        avgwts = variant("wmean", "comparison_col_wmean", weighted = TRUE)
    )
}

# Keep the public shorthand order, including the block of four slopes.
comparison_family <- function(...) {
    specs <- list(...)
    variants <- function(variant, suffix = variant) {
        out <- Map(function(spec, key) {
            entry <- spec[[variant]]
            # Slopes of categorical variables are discrete differences.
            categorical <- if ("eps" %in% entry$arguments) "difference" else key
            entry$categorical <- paste0(categorical, suffix)
            entry$average <- paste0(key, "avg")
            entry$weighted <- paste0(key, "avgwts")
            entry
        }, specs, names(specs))
        names(out) <- paste0(names(specs), suffix)
        out
    }
    c(variants("unit", ""), variants("avg"), variants("avgwts"))
}

comparison_registry <- c(
    comparison_family(difference = comparison_spec(function(hi, lo) hi - lo, "%s - %s")),
    comparison_family(
        dydx = comparison_spec(function(hi, lo, eps) (hi - lo) / eps, "dY/dX"),
        eyex = comparison_spec(function(hi, lo, eps, y, x) (hi - lo) / eps * (x / y), "eY/eX"),
        eydx = comparison_spec(function(hi, lo, eps, y, x) ((hi - lo) / eps) / y, "eY/dX"),
        dyex = comparison_spec(function(hi, lo, eps, x) ((hi - lo) / eps) * x, "dY/eX")
    ),
    # Preserve the historical grouping and positional hypothesis order for
    # ratio averages whose intervention labels bypassed the second grouping.
    comparison_family(ratio = comparison_spec(
        function(hi, lo) hi / lo, "%s / %s",
        nonlinear = TRUE, avg_label = "mean(%s) / mean(%s)",
        keep_layout = function(v) !is.function(v) && !is.data.frame(v)
    )),
    comparison_family(lnratio = comparison_spec(
        function(hi, lo) log(hi / lo), "ln(%s / %s)",
        nonlinear = TRUE, avg_label = "ln(mean(%s) / mean(%s))",
        keep_layout = function(v) is.numeric(v) && length(v) == 1L
    )),
    comparison_family(lnor = comparison_spec(
        function(hi, lo) log((hi / (1 - hi)) / (lo / (1 - lo))),
        "ln(odds(%s) / odds(%s))", nonlinear = TRUE
    )),
    # Preserve subtraction before averaging for lift.
    comparison_family(lift = comparison_spec(
        function(hi, lo) hi / lo, "lift(%s, %s)", nonlinear = TRUE,
        inputs = alist(hi = (hi - lo), lo = lo)
    )),
    comparison_family(expdydx = comparison_spec(
        function(hi, lo, eps) (exp(hi) - exp(lo)) / eps, "d exp(Y)/dX"
    ))
)

comparison_function_dict <- lapply(comparison_registry, `[[`, "fun")
comparison_keys <- function(predicate) names(Filter(predicate, comparison_registry))

# Weighted variants are selected internally when weights are supplied.
comparison_public_keys <- comparison_keys(function(x) !"w" %in% x$arguments)
comparison_elasticity_keys <- comparison_keys(function(x) any(c("x", "y") %in% x$arguments))
comparison_gradient_excluded <- comparison_keys(function(x) "y" %in% x$arguments)

# One closed form per family. The chain rule supplies the normalized
# weights for either reduction, but only input reductions change the
# point at which the derivative is evaluated. Unknown comparisons and
# elasticities requiring a baseline prediction use numerical derivatives.
comparison_gradient_exact <- function(fun_key, hi, lo, args) {
  n <- length(hi)

  entry <- comparison_registry[[fun_key]]
  if (is.null(entry)) return(NULL)
  arguments <- entry$arguments
  unit <- entry$reduction == "unit"
  a <- 1
  if ("w" %in% arguments) {
    w <- args[["w"]]
    if (!is.numeric(w) || length(w) != n || !all(is.finite(w))) return(NULL)
    total <- sum(w)
    if (total == 0) return(NULL)
    a <- w / total
  } else if (!unit) {
    a <- rep.int(1 / n, n)
  }
  if (entry$reduction == "inputs") {
    hi <- sum(a * hi)
    lo <- sum(a * lo)
  }

  if ("eps" %in% arguments) {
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
    if (unit) d <- rep_len(d, n)
    list(hi = d, lo = -d)
  }

  switch(fun_key,
    difference = , differenceavg = , differenceavgwts = opposite(a),
    dydx = , dydxavg = , dydxavgwts = opposite(a / eps),
    dyex = , dyexavg = , dyexavgwts = {
      x <- args[["x"]]
      if (!is.numeric(x) || !length(x) %in% c(1L, n)) {
        return(NULL)
      }
      opposite(a * x / eps)
    },
    # Lift is a ratio minus one and therefore has the same derivative.
    ratio = , ratioavg = , ratioavgwts = ,
    lift = , liftavg = , liftavgwts = list(hi = a / lo, lo = -a * hi / lo^2),
    lnratio = , lnratioavg = , lnratioavgwts = list(hi = a / hi, lo = -a / lo),
    lnor = , lnoravg = , lnoravgwts = list(hi = a / (hi * (1 - hi)), lo = -a / (lo * (1 - lo))),
    expdydx = , expdydxavg = , expdydxavgwts = list(hi = a * exp(hi) / eps, lo = -a * exp(lo) / eps),
    NULL
  )
}


sanity_comparison <- function(comparison) {
    checkmate::assert(
        checkmate::check_choice(comparison, choices = comparison_public_keys),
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
