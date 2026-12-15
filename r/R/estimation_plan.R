run_estimation_plan <- function(
    mfx, by, vcov, dots, type = mfx@type,
    contrast_data = NULL, cross = FALSE, numderiv = NULL) {
    if (!is.null(contrast_data)) on.exit(settings_rm("marginaleffects_safefun_return1"), add = TRUE)
    spec <- compile_estimand(mfx, contrast_data, cross)
    built <- build_estimation_plan(mfx, type, spec, by, mfx@hypothesis,
        utils::modifyList(list(), dots))

    # Comparisons need the covariance before constructing their grids.
    # Predictions defer it until the model has produced the point estimates.
    if (is.null(contrast_data) && !isFALSE(vcov) &&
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
        contrast_data = contrast_data,
        numderiv = numderiv
    )
    result$plan <- built$plan
    result
}


# Names are evaluator inputs. Values point to grids in predict_args, which
# can acquire cached model matrices after the plan is built.
plan_inputs <- function(kind, need_y) {
    if (identical(kind, "predictions")) return(c(pred = "newdata"))
    c(hi = "hi", lo = "lo", if (isTRUE(need_y)) c(or = "original"))
}


# An estimand specifies the model inputs, the operation on their rows and
# whether those rows still require a grouped mean. Keep the recorder local
# to construction. Replay only needs the resulting indices and operations.
compile_estimand <- function(mfx, contrast_data, cross, variables = mfx@variables) {
    if (is.null(contrast_data)) {
        return(list(
            kind = "predictions",
            grids = list(newdata = mfx@newdata, mfx = mfx),
            record = record_prediction_rows
        ))
    }

    # Keep original predictions for custom functions and elasticities, even
    # when a categorical term resolves to a difference.
    original <- contrast_data$original
    custom <- any(vapply(variables, function(v) is.function(v[["comparison"]]), logical(1)))
    need_y <- custom || any(vapply(variables, function(v) {
        isTRUE(v[["comparison"]] %in% comparison_elasticity_keys)
    }, logical(1)))
    if (need_y && isTRUE(checkmate::check_matrix(mfx@vcov_model))) {
        original <- add_model_matrix_attribute_data(mfx, original)
    }
    list(
        kind = "comparisons",
        grids = list(hi = contrast_data$hi, lo = contrast_data$lo, original = original),
        record = function(plan, frames, mfx, by, hypothesis) {
            record_comparison_rows(plan, frames, mfx, by, hypothesis, variables, cross)
        },
        need_y = need_y,
        custom = custom
    )
}


build_estimation_plan <- function(mfx, type, spec, by, hypothesis, dots) {
    # Keep model-specific arguments separate from the internal specification.
    model <- dots[["model_perturbed"]] %||% mfx@model
    verbose <- dots[["verbose"]] %||% TRUE
    dots[["model_perturbed"]] <- dots[["verbose"]] <- NULL
    plan <- list(
        kind = spec$kind,
        inputs = plan_inputs(spec$kind, spec$need_y),
        predict_args = c(list(type = type, dots = dots), spec$grids),
        need_y = spec$need_y
    )

    frames <- predict_inputs(model, plan_grids(plan, initial = TRUE), type, dots,
        mfx = spec$grids$mfx)
    # Capture diagnostics before padding, joins or grouping.
    plan$baseline <- lapply(frames, `[[`, "estimate")
    plan$n_pred <- length(plan$baseline[[1L]])
    plan$eta <- lapply(frames, attr, which = "marginaleffects_linear_predictor")
    used_matrix <- function(x) isTRUE(attr(x, "marginaleffects_model_matrix_used"))
    # Only the primary inputs participate in the analytic shortcut.
    primary <- frames[names(frames) != "or"]
    plan$model_matrix_used <- all(vapply(primary, used_matrix, logical(1)))

    rows <- spec$record(plan, frames, mfx, by, hypothesis)
    plan <- rows$plan
    out <- rows$out
    if (rows$aggregate) {
        agg <- record_plan_aggregation(out, mfx@newdata, rows$by, verbose)
        out <- agg$out
        plan$agg <- agg$agg
    }
    original <- spec$grids$original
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
    spec <- compile_estimand(mfx, list(hi = hi, lo = lo, original = original), cross, variables)
    build_estimation_plan(mfx, type, spec, by, hypothesis, list(model_perturbed = model_perturbed, ...))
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
