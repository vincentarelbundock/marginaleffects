# Both builders return a data frame of estimates and the plan for inference.
run_estimation_plan <- function(
    mfx, by, vcov, dots, type = mfx@type,
    contrast_data = NULL, cross = FALSE, numderiv = NULL) {
    args <- list(mfx = mfx, type = type, hypothesis = mfx@hypothesis, by = by)
    builder <- prediction_plan_build
    if (!is.null(contrast_data)) {
        builder <- comparison_plan_build
        args <- c(args, list(variables = mfx@variables, cross = cross), contrast_data)
    }
    built <- do_call(builder, utils::modifyList(args, dots))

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


# Capture raw values and model diagnostics before padding, joins or grouping.
estimation_plan <- function(kind, frames, predict_args, ...) {
    baseline <- lapply(frames, `[[`, "estimate")
    used_matrix <- function(x) isTRUE(attr(x, "marginaleffects_model_matrix_used"))
    plan <- list(
        kind = kind,
        n_pred = length(baseline[[1L]]),
        predict_args = predict_args,
        baseline = baseline,
        eta = lapply(frames, attr, which = "marginaleffects_linear_predictor"),
        model_matrix_used = all(vapply(frames, used_matrix, logical(1))),
        ...
    )
    plan$inputs <- plan_inputs(kind, plan$need_y)
    plan
}


# Initial predictions carry row labels, draws and model-specific attributes.
# Replay needs only estimates, with errors passed to the inference backend.
predict_inputs <- function(model, grids, type, dots, mfx = NULL, replay = FALSE) {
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


plan_predict <- function(.plan, model_perturbed, ...) {
    spec <- .plan$predict_args
    # Serialized plans from earlier versions did not record the grid mapping.
    inputs <- .plan$inputs %||% plan_inputs(.plan$kind, .plan$need_y)
    dots <- sanitize_plan_predict_args(spec$dots, list(...))
    grids <- stats::setNames(spec[inputs], names(inputs))
    predict_inputs(model_perturbed, grids, spec$type, dots, mfx = spec$mfx, replay = TRUE)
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
