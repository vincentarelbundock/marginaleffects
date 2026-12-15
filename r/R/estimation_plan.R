# Names are evaluator inputs. Values point to grids in predict_args, which
# can acquire cached model matrices after the plan is built.
plan_inputs <- function(kind, need_y) {
    if (identical(kind, "predictions")) return(c(pred = "newdata"))
    c(hi = "hi", lo = "lo", if (isTRUE(need_y)) c(or = "original"))
}


estimation_plan <- function(kind, n_pred, predict_args, baseline, eta, model_matrix_used, ...) {
    plan <- list(
        kind = kind,
        n_pred = n_pred,
        predict_args = predict_args,
        baseline = baseline,
        eta = eta,
        model_matrix_used = model_matrix_used,
        ...
    )
    plan$inputs <- plan_inputs(kind, plan$need_y)
    plan
}


plan_predict <- function(.plan, model_perturbed, ...) {
    spec <- .plan$predict_args
    # Serialized plans from earlier versions did not record the grid mapping.
    inputs <- .plan$inputs %||% plan_inputs(.plan$kind, .plan$need_y)
    dots <- sanitize_plan_predict_args(spec$dots, list(...))
    args <- c(list(model = model_perturbed, type = spec$type, newdata = NULL), dots)
    if (!is.null(spec$mfx)) args$mfx <- spec$mfx
    lapply(inputs, function(grid) {
        args$newdata <- spec[[grid]]
        do_call(get_predict, args)[["estimate"]]
    })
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
