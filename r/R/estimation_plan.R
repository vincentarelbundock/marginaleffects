run_estimation_plan <- function(
    mfx, by, vcov, dots, kind, variables, type = mfx@type,
    cross = FALSE, numderiv = NULL) {
    spec <- compile_estimand(kind, variables, cross)
    paired <- identical(kind, "comparisons")
    if (paired) on.exit(settings_rm("marginaleffects_safefun_return1"), add = TRUE)
    evaluation <- spec$grid(mfx, spec, vcov)
    mfx <- evaluation$mfx
    built <- build_estimation_plan(mfx, type, spec, evaluation$grids, by, mfx@hypothesis,
        utils::modifyList(list(), dots))

    # Comparisons need the covariance before constructing their grids.
    # Predictions defer it until the model has produced the point estimates.
    if (!paired && !isFALSE(vcov) &&
        !inherits(vcov, "marginaleffects_vcov_unconditional")) {
        mfx@vcov_type <- get_vcov_label(vcov)
        mfx@vcov_model <- do_call(get_vcov, c(list(mfx@model, vcov = vcov, type = type), dots))
    }

    result <- plan_std_error(
        built = built,
        mfx = mfx,
        type = type,
        vcov = vcov,
        dots = dots,
        contrast_data = if (paired) evaluation$grids,
        numderiv = numderiv
    )
    result$source <- evaluation$source
    result$plan <- built$plan
    result
}


# Names are evaluator inputs. Values point to grids in predict_args, which
# can acquire cached model matrices after the plan is built.
plan_inputs <- function(kind, need_y) {
    if (identical(kind, "predictions")) return(c(pred = "newdata"))
    c(hi = "hi", lo = "lo", if (isTRUE(need_y)) c(or = "original"))
}


# Compile the operation before expanding any data. Each term's reduction
# describes where its mean occurs. A final grouping can still pool terms.
compile_estimand <- function(kind, variables, cross = FALSE) {
    if (identical(kind, "predictions")) {
        return(list(
            kind = kind, variables = variables, inputs = plan_inputs(kind, FALSE),
            grid = prediction_grids, record = record_prediction_rows,
            reduction = "unit", aggregate = TRUE, derivative = "identity",
            custom = FALSE
        ))
    }

    keys <- vapply(variables, function(v) v[["fun_key"]] %||% NA_character_, character(1))
    entries <- comparison_registry[keys]
    reduction <- vapply(entries, function(x) x$reduction %||% "custom", character(1))
    custom <- any(reduction == "custom")
    # Keep original predictions for all requested elasticities, even when
    # a categorical term resolves to a difference.
    need_y <- custom || any(vapply(variables, function(v) {
        isTRUE(v[["comparison"]] %in% comparison_elasticity_keys)
    }, logical(1)))
    # Some historical labels retain the first grouping and its row order.
    keep <- !(isTRUE(cross) && length(variables) > 1L) &&
        any(vapply(seq_along(entries), function(i) {
            rule <- entries[[i]]$keep_layout
            !is.null(rule) && rule(variables[[i]][["value"]])
        }, logical(1)))
    # Mixed terms can still use exact gradients if only eligible groups survive.
    numeric <- custom || all(keys %in% comparison_gradient_excluded)
    list(
        kind = kind, variables = variables, inputs = plan_inputs(kind, need_y),
        grid = comparison_grids, record = record_comparison_rows,
        reduction = reduction, aggregate = !keep,
        derivative = if (numeric) "numeric" else "contrast",
        custom = custom, cross = cross
    )
}


comparison_grids <- function(mfx, spec, vcov) {
    grids <- get_comparisons_data(mfx, spec$variables, spec$cross,
        inherits(vcov, "marginaleffects_vcov_unconditional"))
    list(mfx = mfx, source = grids$original, grids = grids)
}


build_estimation_plan <- function(mfx, type, spec, grids, by, hypothesis, dots) {
    # Keep model-specific arguments separate from the internal specification.
    model <- dots[["model_perturbed"]] %||% mfx@model
    verbose <- dots[["verbose"]] %||% TRUE
    dots[["model_perturbed"]] <- dots[["verbose"]] <- NULL
    need_y <- "or" %in% names(spec$inputs)
    if (need_y && isTRUE(checkmate::check_matrix(mfx@vcov_model))) {
        grids$original <- add_model_matrix_attribute_data(mfx, grids$original)
    }
    plan <- list(
        kind = spec$kind,
        inputs = spec$inputs,
        derivative = spec$derivative,
        predict_args = c(list(type = type, dots = dots), grids),
        need_y = need_y
    )

    frames <- predict_inputs(model, plan_grids(plan, initial = TRUE), type, dots,
        mfx = grids$mfx)
    # Capture diagnostics before padding, joins or grouping.
    plan$baseline <- lapply(frames, `[[`, "estimate")
    plan$n_pred <- length(plan$baseline[[1L]])
    plan$eta <- lapply(frames, attr, which = "marginaleffects_linear_predictor")
    used_matrix <- function(x) isTRUE(attr(x, "marginaleffects_model_matrix_used"))
    # Only the primary inputs participate in the analytic shortcut.
    primary <- frames[names(frames) != "or"]
    plan$model_matrix_used <- all(vapply(primary, used_matrix, logical(1)))

    rows <- spec$record(plan, frames, mfx, by, hypothesis, spec)
    plan <- rows$plan
    out <- rows$out
    if (rows$aggregate) {
        agg <- record_plan_aggregation(out, mfx@newdata, rows$by, verbose)
        out <- agg$out
        plan$agg <- agg$agg
    }
    original <- grids$original
    if (is.null(hypothesis) && length(rows$extra_cols)) {
        out <- restore_comparison_columns(out, original, rows$extra_cols, plan$need_y)
    }
    plan_complete(plan, out, rows$draws, hypothesis, rows$by,
        original %||% mfx@newdata, mfx, rows$aligned && !isTRUE(spec$custom))
}


# Retain the historical internal entry point for callers supplying paired grids.
comparison_plan_build <- function(mfx, type, variables, original, lo, hi,
    model_perturbed = NULL, by = NULL, hypothesis = NULL, cross = FALSE, ...) {
    on.exit(settings_rm("marginaleffects_safefun_return1"), add = TRUE)
    force(mfx)
    spec <- compile_estimand("comparisons", variables, cross)
    grids <- list(hi = hi, lo = lo, original = original)
    build_estimation_plan(mfx, type, spec, grids, by, hypothesis, list(model_perturbed = model_perturbed, ...))
}


# Initial predictions carry row labels, draws and model-specific attributes.
# Replay needs only estimates, with errors passed to the inference backend.
predict_inputs <- function(model, grids, type, dots, mfx = NULL, replay = FALSE) {
    if (!replay && !is.null(grids$lo) && inherits(model, c("brmsfit", "bart"))) {
        pair <- predict_joint_pair(model, grids$lo, grids$hi, type, dots)
        rest <- grids[setdiff(names(grids), c("lo", "hi"))]
        if (!length(rest)) return(pair)
        return(c(pair, predict_inputs(model, rest, type, dots)))
    }
    predict_fun <- if (replay) get_predict else get_predict_error
    args <- list(model = model, type = type, newdata = NULL)
    if (!is.null(mfx)) args$mfx <- mfx
    args <- c(args, dots)
    lapply(grids, function(grid) {
        args["newdata"] <- list(grid)
        out <- do_call(predict_fun, args)
        if (replay) out[["estimate"]] else out
    })
}


plan_grids <- function(plan, initial = FALSE) {
    # Serialized plans from earlier versions did not record the grid mapping.
    inputs <- plan$inputs %||% plan_inputs(plan$kind, plan$need_y)
    # Keep low-first sampling on the first pass and historical replay order.
    if (initial && "lo" %in% names(inputs)) inputs <- inputs[c("lo", setdiff(names(inputs), "lo"))]
    stats::setNames(plan$predict_args[inputs], names(inputs))
}


plan_predict <- function(.plan, model_perturbed, ...) {
    spec <- .plan$predict_args
    dots <- sanitize_plan_predict_args(spec$dots, list(...))
    predict_inputs(model_perturbed, plan_grids(.plan), spec$type, dots, mfx = spec$mfx, replay = TRUE)
}


plan_apply_stages <- function(plan, values) {
    est <- values$pred
    if (!is.null(est)) {
        stopifnot(plan_nrow(est) == plan$n_pred)
        if (!is.null(plan$keep)) est <- plan_rows(est, plan$keep)
    } else {
        est <- comparison_plan_apply_groups(plan, values$hi, values$lo, values$or)
    }

    # Differentiate the hypothesis at its input, after aggregation.
    if (!is.null(plan$agg)) est <- apply_plan_aggregation(plan$agg, est)
    pre <- est
    if (!is.null(plan$hyp)) est <- apply_plan_hypothesis(plan$hyp, est)
    list(pre = pre, post = est)
}
