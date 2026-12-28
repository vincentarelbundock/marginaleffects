# Finiteness of a whole matrix, in one reduction rather than one comparison per
# element. Any NA, NaN, or Inf makes the total non-finite, and no combination of
# them cancels back to a finite value: +Inf and -Inf together give NaN. The one
# false verdict this can return is on a matrix whose finite entries overflow
# when summed, which rejects a matrix the elementwise scan would have accepted
# and so fails in the safe direction. Integers are left to the ordinary scan,
# because summing them overflows to NA with a warning.
matrix_all_finite <- function(x) {
  if (!is.double(x)) {
    return(all(is.finite(x)))
  }
  is.finite(sum(x))
}


# Predictions and inverse-link derivative for one cached model matrix.
#
# Reuses the plan's cached predictions and linear predictor when they are
# trustworthy -- the pipeline's predictions actually came through this matrix
# and the cached vectors have the right shape -- and recomputes from X and
# beta otherwise. The linear predictor is computed at most once, whether it
# is wanted for the inverse-link derivative, for the predictions, or both.
# `family` may be NULL on the link scale, where `d` is NULL as well.
jacobian_analytic_scale <- function(
  X,
  beta,
  cached_pred,
  cached_eta,
  model_matrix_used,
  response_scale,
  family
) {
  reuse <- isTRUE(model_matrix_used) &&
    identical(colnames(X), names(beta)) &&
    is.numeric(cached_pred) && length(cached_pred) == nrow(X)
  eta_reuse <- reuse &&
    is.numeric(cached_eta) && length(cached_eta) == nrow(X)
  eta <- NULL
  if (eta_reuse) {
    eta <- cached_eta
  } else if (isTRUE(response_scale) || !reuse) {
    eta <- drop(X %*% beta)
  }
  pred <- if (reuse) {
    cached_pred
  } else if (isTRUE(response_scale)) {
    family$linkinv(eta)
  } else {
    eta
  }
  d <- if (isTRUE(response_scale)) as.vector(family$mu.eta(eta)) else NULL
  list(pred = pred, d = d)
}


# Chain each family gradient through its inverse link before touching
# the model matrices. Both unit results and averages use these partials.
jacobian_group_partials <- function(g, scales) {
  idx <- g$idx
  grad <- comparison_gradient_exact(
    g$fun_key, scales$hi$pred[idx], scales$lo$pred[idx], g$args
  )
  if (is.null(grad)) return(NULL)
  for (key in names(grad)) {
    d <- scales[[key]]$d
    if (length(grad[[key]]) != length(idx)) return(NULL)
    if (!is.null(d)) grad[[key]] <- grad[[key]] * d[idx]
    if (!stage_probe_finite(grad[[key]])) return(NULL)
  }
  grad
}


# Group order may differ from the original prediction order. Both unit
# Jacobians and their weighted contractions use this same row mapping.
jacobian_unit_partials <- function(groups, n, scales) {
  source <- integer(n)
  partials <- list(hi = numeric(n), lo = numeric(n))
  for (g in groups) {
    grad <- jacobian_group_partials(g, scales)
    if (is.null(grad) || length(g$out_idx) != length(g$idx)) return(NULL)
    source[g$out_idx] <- g$idx
    partials$hi[g$out_idx] <- grad$hi
    partials$lo[g$out_idx] <- grad$lo
  }
  if (any(source == 0L)) return(NULL)
  list(source = source, partials = partials)
}


# Scalar operations contract each input directly with its partials.
# Unit operations keep one Jacobian row per observation.
jacobian_analytic_comparison_exact <- function(groups, n_comp, matrices, scales) {
  if (inherits(matrices$hi, "xtx_matrix") && inherits(matrices$lo, "xtx_matrix") &&
      length(groups) && all(vapply(groups, function(g) !isTRUE(g$scalar), logical(1)))) {
    unit <- jacobian_unit_partials(groups, n_comp, scales)
    if (is.null(unit)) return(NULL)
    rows <- unit$source
    if (!identical(rows, seq_len(n_comp)) || nrow(matrices$hi) != n_comp) {
      matrices <- lapply(matrices, function(X) X[rows, , drop = FALSE])
    }
    return(unit$partials$hi * matrices$hi + unit$partials$lo * matrices$lo)
  }
  # One scalar per group is a grouped weighted sum of rows. Contract every
  # group at once rather than subset both matrices group by group.
  scalar <- all(vapply(groups, function(g) isTRUE(g$scalar) && length(g$out_idx) == 1L, logical(1)))
  if (scalar && length(groups) > 1L && length(groups) == n_comp) {
    grads <- lapply(groups, jacobian_group_partials, scales = scales)
    if (any(vapply(grads, is.null, logical(1)))) return(NULL)
    idx <- lapply(groups, `[[`, "idx")
    rows <- unlist(idx, use.names = FALSE)
    cols <- rep.int(vapply(groups, function(g) as.integer(g$out_idx), integer(1)), lengths(idx))
    contract <- function(key) {
      vals <- unlist(lapply(grads, `[[`, key), use.names = FALSE)
      jacobian_analytic_aggregate_contract(matrices[[key]], list(n = n_comp), rows, cols, vals)
    }
    return(contract("hi") + contract("lo"))
  }
  out <- matrix(NA_real_, nrow = n_comp, ncol = ncol(matrices$hi))
  for (g in groups) {
    grad <- jacobian_group_partials(g, scales)
    if (is.null(grad)) return(NULL)
    idx <- g$idx
    if (isTRUE(g$scalar)) {
      if (length(g$out_idx) != 1L) return(NULL)
      value <- jacobian_analytic_weighted_columns(matrices$hi, idx, grad$hi) +
        jacobian_analytic_weighted_columns(matrices$lo, idx, grad$lo)
    } else {
      if (length(g$out_idx) != length(idx)) return(NULL)
      value <- as.matrix(matrices$hi[idx, , drop = FALSE]) * grad$hi +
        as.matrix(matrices$lo[idx, , drop = FALSE]) * grad$lo
    }
    out[g$out_idx, ] <- value
  }
  out
}


# The weights of a recorded aggregation, as the entries of a sparse matrix.
#
# An aggregation is a linear map, out = t(W) %*% M. Written densely W is
# n x agg$n and the product costs n * agg$n * p. But the plan records exactly
# one (source row, output row) pair per source row, so W has only n entries and
# the same product costs a single pass over M. Collecting the entries from
# every block at once also avoids aggregating group by group, which would
# subset M once per group and so copy the whole matrix across the loop --
# several times the cost of the arithmetic it feeds.
#
# Returns NULL when the recorded aggregation is not of the expected shape.
jacobian_analytic_aggregate_weights <- function(agg, n_rows) {
  if (is.null(agg) || length(agg$blocks) == 0L) {
    return(NULL)
  }
  n_entries <- sum(vapply(agg$blocks, function(b) length(b$idx), integer(1)))
  if (!is.finite(n_entries) || n_entries == 0L) {
    return(NULL)
  }

  rows <- integer(n_entries)
  cols <- integer(n_entries)
  vals <- numeric(n_entries)
  at <- 0L

  for (block in agg$blocks) {
    idx <- block$idx
    if (
      !is.matrix(idx) || nrow(idx) == 0L ||
        any(idx < 1L | idx > n_rows)
    ) {
      return(NULL)
    }
    if (length(block$cols) != ncol(idx)) {
      return(NULL)
    }

    if (isTRUE(agg$weighted)) {
      w <- block$w
      if (
        !is.numeric(w) || !identical(dim(w), dim(idx)) ||
          !all(is.finite(w))
      ) {
        return(NULL)
      }
      denominator <- block$total %||% colSums(w)
      if (!all(is.finite(denominator)) || any(denominator == 0)) {
        return(NULL)
      }
      # `idx` is column-major, so each group's entries are contiguous and the
      # per-group denominators line up by repetition.
      wts <- as.vector(w) / rep(denominator, each = nrow(idx))
    } else {
      wts <- rep.int(1 / nrow(idx), length(idx))
    }

    span <- at + seq_len(length(idx))
    rows[span] <- as.vector(idx)
    cols[span] <- rep(block$cols, each = nrow(idx))
    vals[span] <- wts
    at <- at + length(idx)
  }

  list(rows = rows, cols = cols, vals = vals)
}


# Contract a matrix by a recorded aggregation. A single output row -- an
# unstratified average, the common case -- is one weighted column sum, which
# crossprod() forms without building any matrix at all.
jacobian_analytic_aggregate_contract <- function(M, agg, rows, cols, vals) {
  if (identical(as.integer(agg$n), 1L)) {
    return(matrix(jacobian_analytic_weighted_columns(M, rows, vals), nrow = 1L))
  }
  # A single group per source row needs no sparse weight matrix. Rows
  # excluded by selection contribute zero. Keep explicit empty outputs.
  if (inherits(M, "xtx_matrix") && length(rows) && !anyDuplicated(rows)) {
    weights <- numeric(nrow(M))
    groups <- rep.int(1L, nrow(M))
    weights[rows] <- vals
    groups[rows] <- cols
    sums <- XtX::design_statistic(weights * M, "sum", by = groups)
    out <- matrix(0, agg$n, ncol(M), dimnames = list(NULL, colnames(M)))
    out[as.integer(rownames(sums)), ] <- sums
    return(out)
  }
  W <- Matrix::sparseMatrix(
    i = rows,
    j = cols,
    x = vals,
    dims = c(nrow(M), agg$n)
  )
  as.matrix(Matrix::crossprod(W, M))
}


# Compose the output selection with the same grouping used for replay.
# When groups preserve rows, contract directly against each model matrix.
# This avoids building an observation x coefficient Jacobian just to average it.
jacobian_analytic_operation <- function(plan, groups, matrices, scales) {
  agg <- plan$agg
  keep <- plan_output_index(plan)
  if (is.null(agg) || any(vapply(groups, function(g) {
    # Subtract close predictions before aggregation for finite differences.
    "eps" %in% names(g$args) || length(g$idx) != length(g$out_idx)
  }, logical(1)))) {
    if (length(groups)) {
      J <- jacobian_analytic_comparison_exact(groups, plan$n_comp, matrices, scales)
      if (is.null(J)) return(NULL)
    } else {
      J <- matrices[[1L]]
      d <- scales[[1L]]$d
      if (!is.null(d)) J <- J * d
    }
    # Linear hypotheses can contract a design directly. Other stages
    # still expect ordinary matrix indexing or nonlinear operations.
    nonlinear <- !is.null(plan$hyp) && !identical(plan$hyp$kind, "matrix")
    if (inherits(J, "xtx_matrix") && (!is.null(keep) || nonlinear)) {
      J <- as.matrix(J)
    }
    J <- plan_output_rows(plan, J)
    if (is.null(agg)) return(J)
    weights <- jacobian_analytic_aggregate_weights(agg, nrow(J))
    if (is.null(weights)) return(NULL)
    return(jacobian_analytic_aggregate_contract(J, agg, weights$rows, weights$cols, weights$vals))
  }

  n <- if (length(groups)) plan$n_comp else nrow(matrices[[1L]])
  weights <- jacobian_analytic_aggregate_weights(agg, if (is.null(keep)) n else length(keep))
  if (is.null(weights)) return(NULL)
  positions <- compose_rows(keep, weights$rows)
  if (length(groups)) {
    unit <- jacobian_unit_partials(groups, plan$n_comp, scales)
    if (is.null(unit)) return(NULL)
    partials <- unit$partials
    rows <- unit$source[positions]
    matrices <- matrices[names(partials)]
  } else {
    rows <- positions
    partials <- list(scales[[1L]]$d)
  }

  contributions <- Map(function(X, d) {
    vals <- if (is.null(d)) weights$vals else weights$vals * d[positions]
    if (!all(is.finite(vals))) return(NULL)
    jacobian_analytic_aggregate_contract(X, agg, rows, weights$cols, vals)
  }, matrices, partials)
  if (any(vapply(contributions, is.null, logical(1)))) return(NULL)
  Reduce(`+`, contributions)
}


jacobian_analytic_hypothesis <- function(J, hyp, estimate_pre = NULL) {
  if (is.null(hyp)) {
    return(J)
  }

  res <- hypothesis_stage_pullback(hyp, J, at = estimate_pre)
  if (is.null(res)) {
    return(NULL)
  }
  out <- res$jacobian
  # Only a probed stage costs the result its analytic provenance.
  if (!isTRUE(res$exact)) {
    attr(out, "marginaleffects_numeric_stage") <- TRUE
  }
  out
}


jacobian_analytic_weighted_columns <- function(X, idx, w) {
  if (identical(idx, seq_len(nrow(X)))) {
    return(drop(crossprod(w, X)))
  }
  drop(crossprod(w, X[idx, , drop = FALSE]))
}


#' How this model's predictions depend on its coefficients
#'
#' The whole model-specific half of the analytic Jacobian contract. A method
#' answers three questions and nothing else: is this exact class eligible,
#' does this prediction `type` live on the link scale or the response scale,
#' and -- on the response scale -- which family supplies `linkinv()` and
#' `mu.eta()`. Everything downstream of that (matrix alignment, comparison
#' gradients, aggregation, hypothesis pullback, replay validation) is
#' model-agnostic and belongs to `compute_analytic_plan_jacobian()`.
#'
#' The derivative of the predictions with respect to the coefficients is the
#' model matrix `X` on the link scale, and `X` scaled row-wise by
#' `family$mu.eta(eta)` on the response scale. A spec is exactly the
#' information needed to say which of the two applies.
#'
#' @param model A model object.
#' @param type The prediction type requested by the estimand.
#' @param ... Unused; present for method extension.
#' @return `NULL` when the model or the requested `type` is not eligible,
#'   otherwise a list with `response_scale` (a scalar logical) and `family`
#'   (a family object on the response scale, `NULL` on the link scale).
#' @keywords internal
#' @noRd
get_prediction_jacobian_spec <- function(model, type, ...) {
  UseMethod("get_prediction_jacobian_spec", model)
}


#' @noRd
#' @export
get_prediction_jacobian_spec.default <- function(model, type, ...) {
  NULL
}


# Shared bodies for the per-model get_prediction_jacobian_spec() methods. Each
# method gates on its exact class -- subclasses may override prediction
# behavior the eligibility whitelist knows nothing about -- and on the
# prediction types whose scale it can differentiate.
prediction_jacobian_spec_linear <- function(model, class_expected, type, types_ok) {
  if (
    !identical(class(model)[1], class_expected) ||
      !isTRUE(type %in% types_ok)
  ) {
    return(NULL)
  }
  list(response_scale = FALSE, family = NULL)
}


prediction_jacobian_spec_glm_family <- function(
  model,
  class_expected,
  type,
  response_type = "response",
  link_type = "link",
  family = NULL
) {
  if (
    !identical(class(model)[1], class_expected) ||
      !isTRUE(type %in% c(response_type, link_type))
  ) {
    return(NULL)
  }
  if (!identical(type, response_type)) {
    return(list(response_scale = FALSE, family = NULL))
  }
  if (is.null(family)) {
    family <- stats::family(model)
  }
  list(response_scale = TRUE, family = family)
}


#' Get an exact analytic Jacobian when supported
#' @param model A model object.
#' @param type The prediction type requested by the estimand.
#' @param ... Arguments passed on to the composer.
#' @return A numeric Jacobian matrix, or `NULL` when the model or estimand is
#'   not eligible for the analytic path.
#' @keywords internal
#' @noRd
get_jacobian_analytic <- function(model, type, ...) {
  UseMethod("get_jacobian_analytic", model)
}


# The entry point is model-agnostic: it asks the model how its predictions
# depend on its coefficients, and hands that answer to the composer. The
# generic is kept so that a model class which needs to bypass the spec
# contract entirely still can, but no method in this package does.
#' @noRd
#' @export
get_jacobian_analytic.default <- function(model, type, ...) {
  spec <- get_prediction_jacobian_spec(model, type = type)
  if (is.null(spec)) {
    return(NULL)
  }
  compute_analytic_plan_jacobian(spec = spec, model = model, ...)
}


# Model-agnostic composition of a prediction-derivative spec with an estimand
# plan. `spec` is whatever get_prediction_jacobian_spec() returned; nothing
# else here knows anything about the model class.
compute_analytic_plan_jacobian <- function(
  spec,
  model,
  plan,
  estimate
) {
  response_scale <- isTRUE(spec$response_scale)
  family <- if (response_scale) spec$family else NULL
  # NULL means that this estimand is not safely eligible. This is an expected
  # result which preserves the existing finite-difference path.
  tryCatch(
    {
      if (is.null(plan) || model_has_effective_offset(model)) {
        return(NULL)
      }

      if (isTRUE(response_scale)) {
        if (
          !is.list(family) || !is.function(family$linkinv) ||
            !is.function(family$mu.eta)
        ) {
          return(NULL)
        }
      }

      # Link-scale derivatives are X rows. Eligible response-scale models add
      # the inverse-link derivative below.
      beta <- get_coef(model)
      beta_names <- names(beta)
      if (
        !is.numeric(beta) || !all(is.finite(beta)) || is.null(beta_names) ||
          anyDuplicated(beta_names) > 0L
      ) {
        return(NULL)
      }

      align_matrix <- function(X) {
        if (
          !is_cached_design(X) || ncol(X) != length(beta) ||
            (is.matrix(X) && (!is.numeric(X) || !matrix_all_finite(X)))
        ) {
          return(NULL)
        }
        xnames <- colnames(X)
        if (
          is.null(xnames) || anyDuplicated(xnames) > 0L ||
            !setequal(xnames, beta_names)
        ) {
          return(NULL)
        }
        if (identical(xnames, beta_names)) {
          X
        } else {
          X[, beta_names, drop = FALSE]
        }
      }

      # Only retained operations matter. A custom function or a family
      # without a registered gradient takes the numerical replay path.
      groups <- comparison_groups(plan)
      for (g in groups) {
        if (is.null(g$fun_key) || is.null(comparison_registry[[g$fun_key]]$gradient)) {
          return(NULL)
        }
      }
      if (!length(groups) && anyNA(plan_output_rows(plan, plan$baseline[[1L]]))) return(NULL)
      grids <- plan_grids(plan)
      grids$or <- NULL

      matrices <- lapply(grids, function(grid) {
        align_matrix(attr(grid, "marginaleffects_model_matrix"))
      })
      if (any(vapply(matrices, is.null, logical(1))) ||
          length(matrices) != (if (length(groups)) 2L else 1L) ||
          (length(groups) && !identical(dim(matrices$hi), dim(matrices$lo)))) {
        return(NULL)
      }

      # Keep each inverse-link derivative as a vector until aggregation.
      # Earlier plans always stored eta and carried a separate reuse flag.
      reuse <- plan$model_matrix_used %||% !is.null(plan$eta)
      scales <- Map(function(X, key) {
        jacobian_analytic_scale(
          X, beta, plan$baseline[[key]], plan$eta[[key]],
          reuse, response_scale, family
        )
      }, matrices, names(matrices))
      values <- lapply(scales, `[[`, "pred")
      # Replay drops missing predictions, but sparse aggregation divides by
      # full group counts. Those conventions agree only without missing data.
      if (any(vapply(values, anyNA, logical(1)))) {
        return(NULL)
      }
      replay <- plan_apply_stages(plan, values)

      # This is a fail-closed correctness guard, not a debugging assertion. It
      # rejects stale matrices, offsets, prediction arguments, and future
      # semantic changes which are not captured by the static whitelist above.
      # The comparison is element-wise: a mean-relative check would let one
      # wrong row hide among many correct ones.
      if (!plan_replay_agrees(replay$post, estimate)) {
        return(NULL)
      }

      J <- jacobian_analytic_operation(plan, groups, matrices, scales)
      if (is.null(J)) return(NULL)
      J <- jacobian_analytic_hypothesis(J, plan$hyp, replay$pre)
      if (is.null(J)) {
        return(NULL)
      }

      if (nrow(J) != length(estimate)) {
        return(NULL)
      }
      # Final guard on the output. The inputs were already screened by
      # align_matrix(), so this is a backstop for non-finite values produced
      # by the composition itself (an inverse-link derivative overflowing, a
      # gradient at a pole). It is a backstop and not the sole guard because
      # IEEE propagation is a property of IEEE arithmetic, not of every BLAS
      # kernel: implementations which skip zero multiplicands can turn
      # 0 * Inf into 0 instead of NaN, so an Inf in a zero-weighted input row
      # is not guaranteed to surface here.
      if (inherits(J, "xtx_matrix")) {
        if (!identical(colnames(J), beta_names) || !isTRUE(XtX::design_finite(J))) return(NULL)
        return(J)
      }
      if (!matrix_all_finite(J)) {
        return(NULL)
      }
      # Cached model matrices may carry terms metadata such as `assign` and
      # `contrasts`. A Jacobian's contract includes only dimensions and names.
      numeric_stage <- isTRUE(attr(J, "marginaleffects_numeric_stage"))
      attributes(J) <- list(
        dim = dim(J),
        dimnames = list(NULL, beta_names)
      )
      if (numeric_stage) {
        attr(J, "marginaleffects_numeric_stage") <- TRUE
      }

      J
    },
    error = function(e) NULL
  )
}
