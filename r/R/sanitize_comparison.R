# Reduce the first dimension. Comparison draws share a weight vector,
# grouped draws share a matrix. Only final aggregation omits missing values.
weighted_columns <- function(x, w, na.rm = FALSE, total = NULL) {
    if (na.rm && anyNA(x)) {
        # Missing rows differ across draws. Mask one weight matrix at a
        # time instead of expanding it to the entire posterior array.
        if (length(dim(x)) == 3L) {
            out <- matrix(NA_real_, ncol(w), dim(x)[3L])
            for (i in seq_len(ncol(out))) {
                draw <- matrix(x[, , i], nrow = nrow(w))
                out[, i] <- weighted_columns(draw, w, na.rm = TRUE, total = total)
            }
            return(out)
        }
        if (is.null(dim(w))) w <- matrix(w, nrow(x), ncol(x))
        missing <- is.na(x)
        x[missing] <- 0
        w[missing] <- 0
        total <- NULL
    }
    # Zero weights exclude even missing and infinite observations.
    if (any(w == 0, na.rm = TRUE)) x[!is.na(w) & w == 0] <- 0
    if (is.null(total)) total <- if (is.null(dim(w))) sum(w) else colSums(w)
    colSums(x * as.vector(w)) / total
}

# Compile the same arithmetic for point estimates and draw matrices. A
# reduction either applies to each input or to the completed comparison.
comparison_spec <- function(fun, label, gradient = NULL, nonlinear = FALSE, avg_label = label,
                            inputs = alist(hi = hi, lo = lo), keep_layout = NULL,
                            domain = NULL) {
    compile <- function(reducer = NULL, weighted = FALSE) {
        reduce <- function(expr) {
            if (is.null(reducer)) return(expr)
            if (weighted) as.call(list(reducer, expr, quote(w))) else call(reducer, expr)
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
        entry$domain <- domain
        entry$gradient <- gradient
        if (all(arguments %in% c("hi", "lo", "y", "eps", "x", "w"))) {
            entry$draw_args <- setdiff(arguments, c("hi", "lo", "y"))
            matrix_fun <- compile(draw, weighted)
            formals(matrix_fun) <- alist(hi = , lo = , eps = , x = , w = , y = )
            entry$draw_fun <- matrix_fun
        }
        entry
    }
    list(
        unit = variant(),
        avg = variant("mean", "colMeans"),
        avgwts = variant(quote(stats::weighted.mean), quote(weighted_columns), weighted = TRUE)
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
            entry$unit <- key
            entry$average <- paste0(key, "avg")
            entry$weighted <- paste0(key, "avgwts")
            entry
        }, specs, names(specs))
        names(out) <- paste0(names(specs), suffix)
        out
    }
    c(variants("unit", ""), variants("avg"), variants("avgwts"))
}

# Gradients use the normalized weight a supplied by comparison_gradient_exact.
# Lift is a ratio minus one and has the same derivative.
ratio_domain <- function(hi, lo, ...) {
    if (any(lo == 0, na.rm = TRUE)) "a nonzero denominator"
}
elasticity_domain <- function(hi, lo, y, w) {
    if (!is.null(w)) y <- y[w != 0]
    if (any(y == 0, na.rm = TRUE)) "a nonzero reference prediction"
}
ratio_gradient <- quote(list(hi = a / lo, lo = -a * hi / lo^2))
comparison_registry <- c(
    comparison_family(difference = comparison_spec(
        function(hi, lo) hi - lo, "%s - %s", quote(opposite(a))
    )),
    comparison_family(
        dydx = comparison_spec(function(hi, lo, eps) (hi - lo) / eps, "dY/dX", quote(opposite(a / eps))),
        eyex = comparison_spec(function(hi, lo, eps, y, x) (hi - lo) / eps * (x / y), "eY/eX", domain = elasticity_domain),
        eydx = comparison_spec(function(hi, lo, eps, y, x) ((hi - lo) / eps) / y, "eY/dX", domain = elasticity_domain),
        dyex = comparison_spec(
            function(hi, lo, eps, x) ((hi - lo) / eps) * x, "dY/eX",
            quote(opposite(a * x / eps))
        )
    ),
    # Preserve the historical grouping and positional hypothesis order for
    # ratio averages whose intervention labels bypassed the second grouping.
    comparison_family(ratio = comparison_spec(
        function(hi, lo) hi / lo, "%s / %s", ratio_gradient,
        nonlinear = TRUE, domain = ratio_domain, avg_label = "mean(%s) / mean(%s)",
        keep_layout = function(v) !is.function(v) && !is.data.frame(v)
    )),
    comparison_family(lnratio = comparison_spec(
        function(hi, lo) log(hi / lo), "ln(%s / %s)",
        quote(list(hi = a / hi, lo = -a / lo)),
        nonlinear = TRUE, avg_label = "ln(mean(%s) / mean(%s))",
        domain = function(hi, lo, ...) {
            ratio <- hi / lo
            if (any(!is.finite(ratio) | ratio <= 0)) "a finite, strictly positive ratio"
        },
        keep_layout = function(v) is.numeric(v) && length(v) == 1L
    )),
    comparison_family(lnor = comparison_spec(
        function(hi, lo) log((hi / (1 - hi)) / (lo / (1 - lo))),
        "ln(odds(%s) / odds(%s))",
        quote(list(hi = a / (hi * (1 - hi)), lo = -a / (lo * (1 - lo)))),
        nonlinear = TRUE,
        domain = function(hi, lo, ...) {
            if (any(hi <= 0 | hi >= 1 | lo <= 0 | lo >= 1, na.rm = TRUE)) {
                "predicted probabilities strictly between 0 and 1"
            }
        }
    )),
    # Preserve subtraction before averaging for lift.
    comparison_family(lift = comparison_spec(
        function(hi, lo) hi / lo, "lift(%s, %s)", ratio_gradient, nonlinear = TRUE,
        domain = ratio_domain, inputs = alist(hi = (hi - lo), lo = lo)
    )),
    comparison_family(expdydx = comparison_spec(
        function(hi, lo, eps) (exp(hi) - exp(lo)) / eps, "d exp(Y)/dX",
        quote(list(hi = a * exp(hi) / eps, lo = -a * exp(lo) / eps))
    ))
)

comparison_function_dict <- lapply(comparison_registry, `[[`, "fun")
comparison_keys <- function(predicate) names(Filter(predicate, comparison_registry))

# Weighted variants are selected internally when weights are supplied.
comparison_public_keys <- comparison_keys(function(x) !"w" %in% x$arguments)
comparison_elasticity_keys <- comparison_keys(function(x) any(c("x", "y") %in% x$arguments))
comparison_gradient_excluded <- comparison_keys(function(x) is.null(x$gradient))

# One closed form per family. The chain rule supplies the normalized
# weights for either reduction, but only input reductions change the
# point at which the derivative is evaluated. Unknown comparisons and
# elasticities requiring a baseline prediction use numerical derivatives.
comparison_gradient_exact <- eval(bquote(function(fun_key, hi, lo, args) {
  n <- length(hi)

  entry <- comparison_registry[[fun_key]]
  if (is.null(entry$gradient)) return(NULL)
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
  if ("x" %in% arguments) {
    x <- args[["x"]]
    if (!is.numeric(x) || !length(x) %in% c(1L, n)) return(NULL)
  }

  # Differences and linear slopes have opposite partial derivatives.
  opposite <- function(d) {
    if (unit) d <- rep_len(d, n)
    list(hi = d, lo = -d)
  }

  # Build the switch once at package load. The hot path evaluates only the
  # selected expression, with no per-call parsing or evaluation environment.
  .(as.call(c(
      list(quote(switch), quote(fun_key)),
      lapply(comparison_registry[setdiff(names(comparison_registry), comparison_gradient_excluded)],
          `[[`, "gradient")
  )))
}))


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
