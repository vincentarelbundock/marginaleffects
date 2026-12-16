# For scalar contrasts the observation groups are invariant across
# interventions. Keep only their estimates and Jacobian rows between pairs.
# NULL requests the ordinary plan, including its numerical fallback.
run_aggregate_plan <- function(request, mfx) {
    plan <- request$plan
    setup <- plan$setup
    data <- mfx@newdata
    by <- request$by
    model <- mfx@model
    se <- is.matrix(mfx@vcov_model)
    if (plan$kind != "comparisons" || setup$custom || isTRUE(setup$cross) ||
        plan_needs_y(plan) || any(setup$reduction == "unit") ||
        request$unconditional || !is.null(request$hypothesis) ||
        settings_equal("marginaleffects_capture_simulation_replay", TRUE) ||
        length(request$dots) != length(intersect(names(request$dots), "internal_call")) ||
        !(isTRUE(by) || (is.character(by) && all(by %in% names(data)))) ||
        any(c("group", "type", "comparison_idx", "by", "term", "contrast") %in% names(data)) ||
        !nrow(data) || !setup$capabilities$matrix_cache ||
        !class(model)[1L] %in% c("lm", "glm", "svyglm", "negbin") ||
        model_has_effective_offset(model) || (se && !analytic_jacobian_enabled())) return(NULL)

    if (any(vapply(data, inherits, logical(1), what = "labelled")) ||
        any(vapply(setup$variables, function(v) isTRUE(v$shape %in% c("custom", "manual")), logical(1)))) return(NULL)

    # A formula such as I(x - mean(x)) can depend on the entire stacked
    # population. Only evaluate ordinary predictor columns independently.
    if (!all(vapply(as.list(attr(stats::terms(model), "variables"))[-1L], is.symbol, logical(1)))) return(NULL)
    spec <- get_prediction_jacobian_spec(model, type = request$type)
    beta <- get_coef(model)
    if (is.null(spec) || !is.numeric(beta) || !all(is.finite(beta)) ||
        is.null(names(beta)) || anyDuplicated(names(beta))) return(NULL)
    if (spec$response_scale && (!is.function(spec$family$linkinv) ||
        !is.function(spec$family$mu.eta))) return(NULL)
    mfx <- add_degrees_of_freedom(mfx, request$df, by, mfx@hypothesis,
        request$vcov, newdata = data)
    if (length(mfx@df) > 1L) return(NULL)

    reference <- clean_comparison_grid(data)
    groups <- if (isTRUE(by)) {
        list(rows = list(seq_len(nrow(data))), labels = NULL)
    } else {
        plan_group_rows(data, by)
    }
    if (all(lengths(groups$rows) == 1L)) return(NULL)
    context <- list(variables = setup$variables, newdata = data, elasticities = data)
    weights <- data[["marginaleffects_wts_internal"]]
    if (!is.null(weights) && any(!is.finite(weights) | weights <= 0)) return(NULL)

    # Interventions on a structured design replace one variable and share
    # the others, so the design is built and checked only once.
    base <- if (isTRUE(getOption("marginaleffects_xtx", FALSE)) && xtx_supported(model)) {
        try_xtx_design(model, as.data.frame(reference))
    }

    # The matrix and its predictions have the same lifetime. Reuse the
    # previous low side for successive contrasts against a common reference.
    operand <- function(column, value) {
        if (!length(value) %in% c(1L, nrow(reference))) return(NULL)
        X <- if (!is.null(base)) replace_xtx_variable(base, column, value)
        if (is.null(X)) {
            grid <- reference
            grid[[column]] <- rep_len(value, nrow(grid))
            grid <- clean_comparison_grid(grid, column)
            grid <- add_model_matrix_attribute(mfx, grid, cache = TRUE)
            X <- attr(grid, "marginaleffects_model_matrix")
            if (!is.matrix(X) || !matrix_all_finite(X)) return(NULL)
        }
        if (nrow(X) != nrow(data) || !identical(colnames(X), names(beta))) return(NULL)
        scale <- jacobian_analytic_scale(X, beta, NULL, NULL, FALSE,
            spec$response_scale, spec$family)
        if (!all(is.finite(scale$pred))) return(NULL)
        list(X = X, scale = scale)
    }

    values <- intervention_values(data, mfx@modeldata, setup$variables)
    pieces <- derivatives <- list()
    for (column in names(values)) {
        value <- values[[column]]
        if (anyDuplicated(value$lab)) return(NULL)
        previous <- NULL
        for (i in seq_len(nrow(value) %||% 1L)) {
            pair <- if (is.data.frame(value)) value[i] else value
            if (length(pair$lab) != 1L) return(NULL)
            if (!identical(previous, pair$lo)) lo <- operand(column, pair$lo)
            previous <- pair$lo
            hi <- operand(column, pair$hi)
            if (is.null(lo) || is.null(hi)) return(NULL)
            result <- aggregate_contrast(column, lo, hi, groups, weights, context, se)
            if (is.null(result)) return(NULL)
            k <- length(pieces) + 1L
            out <- data.table::data.table(term = column, contrast = pair$lab, estimate = result$estimate)
            if (!is.null(groups$labels)) out <- cbind(out, groups$labels)
            pieces[[k]] <- out
            if (se) derivatives[[k]] <- result$jacobian
        }
    }
    if (!length(pieces)) return(NULL)
    out <- rbindlist(pieces)
    keys <- resolve_by_columns(by, out, c("term", "contrast"), implicit_first = FALSE)
    # Without a final pooling step, rows keep the order in which the recorded
    # plan groups them: contrasts first. Positional hypotheses depend on it.
    keys <- if (isTRUE(setup$pool)) {
        resolve_by_rows(out, keys)$bycols
    } else {
        unique(c("term", "contrast", keys))
    }
    order <- plan_group_rows(out, keys)
    if (length(order$rows) != nrow(out)) return(NULL)
    idx <- unlist(order$rows, use.names = FALSE)
    cmp <- order$labels
    data.table::set(cmp, j = "estimate", value = out$estimate[idx])
    J <- NULL
    if (se) {
        J <- do.call(rbind, derivatives)[idx, , drop = FALSE]
        colnames(J) <- names(beta)
    }
    plan_std_error(list(cmp = cmp, plan = plan, jacobian = J), mfx,
        type = request$type, vcov = request$vcov, dots = request$dots)
}


# Use the same comparison and exact chain rule as a recorded plan. One
# scalar per group lets the matrices be discarded before the next pair.
aggregate_contrast <- function(column, lo, hi, groups, weights, context, se) {
    calls <- vector("list", length(groups$rows))
    estimates <- numeric(length(calls))
    for (j in seq_along(calls)) {
        idx <- groups$rows[[j]]
        call <- comparison_call(hi$scale$pred[idx], lo$scale$pred[idx],
            NULL, length(idx), column, weights[idx], idx, context)
        if (length(call$value) != 1L || !is.finite(call$value)) return(NULL)
        estimates[j] <- call$value
        call$idx <- idx
        call$scalar <- TRUE
        call$out_idx <- j
        calls[[j]] <- call
    }
    J <- NULL
    if (se) {
        J <- jacobian_analytic_comparison_exact(calls, length(calls),
            list(hi = hi$X, lo = lo$X), list(hi = hi$scale, lo = lo$scale))
        if (is.null(J) || !matrix_all_finite(J)) return(NULL)
    }
    list(estimate = estimates, jacobian = J)
}
