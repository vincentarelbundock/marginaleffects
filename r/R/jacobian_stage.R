# Stage-by-stage Jacobian composition.
#
# Every estimand marginaleffects computes is a pipeline:
#
#   beta -> eta = X beta -> predictions -> comparison -> aggregation -> hypothesis
#
# The Jacobian of the pipeline is the product of the stage Jacobians. The
# expensive link is the first one, because it is the only stage which touches
# the model and the full data. Every later stage is cheap arithmetic on numbers
# which have already been computed.
#
# Differentiating the whole composition at once forces one model evaluation per
# coefficient, and it also destroys accuracy: a stage which averages n
# predictions carries roundoff of order n * .Machine$double.eps, and dividing
# that by a coefficient-scaled finite-difference step amplifies it by many
# orders of magnitude (#1750).
#
# Composing instead lets an exact first-stage Jacobian survive a downstream
# hypothesis stage which happens to be opaque. Such a hypothesis may be
# differentiated numerically through its own arithmetic, never by re-running
# the model, and the resulting method is labeled accordingly. Arbitrary custom
# comparison functions are not probed: without an explicit trusted derivative
# they fall back to differentiating the full pipeline.


# `plan$need_y` is set conservatively: it is TRUE for every custom comparison
# function, because such a function might accept the observed outcome as an
# argument. Whether any of them actually does is recorded group by group.
plan_groups_use_y <- function(plan) {
    if (!isTRUE(plan$need_y)) {
        return(FALSE)
    }
    if (is.null(plan$groups) || length(plan$groups) == 0L) {
        return(TRUE)
    }
    any(vapply(plan$groups, function(g) isTRUE(g$uses_y), logical(1)))
}


# Central-difference step. Scaled to the value being perturbed so that the step
# is meaningful for both tiny and large estimates, and eps^(1/3) because that
# balances truncation against roundoff for a central difference.
stage_probe_step <- function(x) {
    pmax(abs(x), 1) * .Machine$double.eps^(1 / 3)
}


# Probing a hypothesis stage column by column costs one call per estimate and
# each call is itself linear in the number of estimates. That is trivial next
# to a model evaluation at ordinary sizes and quadratic at extreme ones, so
# very wide stages keep their previous path.
stage_probe_max_dim <- function() {
    getOption("marginaleffects_stage_probe_max_dim", default = 500L)
}


stage_probe_finite <- function(x) {
    is.numeric(x) && length(x) > 0L && all(is.finite(x))
}


#' Numeric Jacobian of a cheap hypothesis map, by central differences
#'
#' Differentiates `f` column by column. This is only used for downstream
#' hypothesis arithmetic. It is never used to infer that arbitrary comparison
#' code is analytic or structurally linear.
#'
#' @param f function taking a numeric vector and returning a numeric vector
#' @param x numeric vector, the point at which to differentiate
#' @param n_out expected length of `f(x)`, or NULL to infer
#' @return a `n_out x length(x)` matrix, or NULL when the probe is unusable
#' @keywords internal
#' @noRd
stage_jacobian_dense <- function(f, x, n_out = NULL) {
    if (!stage_probe_finite(x)) {
        return(NULL)
    }
    if (length(x) > stage_probe_max_dim()) {
        return(NULL)
    }
    base <- tryCatch(f(x), error = function(e) NULL)
    if (!stage_probe_finite(base)) {
        return(NULL)
    }
    if (is.null(n_out)) {
        n_out <- length(base)
    } else if (length(base) != n_out) {
        return(NULL)
    }

    step <- stage_probe_step(x)
    # central difference and a bound on its roundoff error, per output
    central <- function(j, h, exact_spacing = FALSE) {
        hi <- lo <- x
        hi[j] <- hi[j] + h
        lo[j] <- lo[j] - h
        # A collapsed perturbation is unusable. Once the step shrinks, divide
        # by the representable spacing; the default step keeps 2 * h, so
        # ordinary results are unchanged to the last bit.
        spacing <- hi[j] - lo[j]
        if (!is.finite(spacing) || spacing <= 0) {
            return(NULL)
        }
        if (!exact_spacing) {
            spacing <- 2 * h
        }
        fhi <- tryCatch(f(hi), error = function(e) NULL)
        flo <- tryCatch(f(lo), error = function(e) NULL)
        if (
            !stage_probe_finite(fhi) || !stage_probe_finite(flo) ||
                length(fhi) != n_out || length(flo) != n_out
        ) {
            return(NULL)
        }
        d <- (fhi - flo) / spacing
        round <- 20 * .Machine$double.eps * pmax(abs(fhi), abs(flo), abs(base)) / spacing
        if (!all(is.finite(d)) || !all(is.finite(round))) {
            return(NULL)
        }
        list(d = d, round = round)
    }
    # Issue #1803: the step has an absolute floor (see stage_probe_step()), so
    # with tiny estimates it can reach a pole of a nonlinear hypothesis (e.g.,
    # the denominator of a ratio) and return a finite but wrong derivative.
    # Compare with a ten times smaller step. A gap explained by roundoff (or
    # negligible) keeps the default-step result, so ordinary cases are
    # unchanged; a larger gap signals truncation error, and the step shrinks
    # until successive results agree, or the probe gives up.
    # Convergence is tracked per output: each keeps its first accepted value,
    # so one output that needs a smaller step does not push the others into
    # roundoff.
    agree <- function(a, b) {
        abs(a$d - b$d) <= 1e-6 * pmax(abs(a$d), abs(b$d)) + b$round
    }
    out <- matrix(NA_real_, nrow = n_out, ncol = length(x))
    for (j in seq_along(x)) {
        h <- step[j]
        cur <- central(j, h)
        if (is.null(cur)) {
            return(NULL)
        }
        done <- rep(FALSE, n_out)
        for (k in seq_len(16L)) {
            h <- h / 10
            small <- central(j, h, exact_spacing = TRUE)
            if (is.null(small)) {
                break
            }
            ok <- !done & agree(cur, small)
            out[ok, j] <- cur$d[ok]
            done <- done | ok
            if (all(done)) {
                break
            }
            cur <- small
        }
        if (!all(done)) {
            return(NULL)
        }
    }
    if (!all(is.finite(out))) {
        return(NULL)
    }
    out
}
