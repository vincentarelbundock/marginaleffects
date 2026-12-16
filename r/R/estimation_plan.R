# Call reconstruction, newdata capture and imputation use the public frame.
# The two estimands share the remaining validation, execution and reporting.
estimate_request <- function(
    mfx, variables, type, vcov, conf_level, transform, hypothesis,
    equivalence, df, numderiv, ...) {
    capabilities <- model_capabilities(mfx@model)
    if (capabilities$imputed) return(process_imputation(mfx))
    by <- mfx@by
    unconditional <- inherits(vcov, "marginaleffects_vcov_unconditional")
    dots <- list(...)
    sanity_dots(model = mfx@model, ...)
    if (unconditional) vcov <- sanitize_unconditional_vcov_request(vcov, mfx)
    mfx@conf_level <- sanitize_conf_level(conf_level, ...)
    mfx <- add_numderiv(mfx, numderiv)
    mfx <- add_by(mfx, by)
    sanity_reserved(mfx)
    mfx@type <- sanitize_type(mfx@model, type, by, hypothesis, mfx@calling_function, capabilities)
    if (identical(mfx@type, "invlink(link)") && !is.null(hypothesis)) {
        mfx@type <- "response"
        warn_sprintf(
            'The `type="invlink"` argument is not available unless `hypothesis` is `NULL` or a single number. The value of the `type` argument was changed to "response" automatically. To suppress this warning, use `type="response"` explicitly in your function call.'
        )
    }
    transform <- sanitize_transform(transform)
    mfx <- add_variables(variables, mfx)
    link <- identical(mfx@type, "invlink(link)")
    type <- if (link) "link" else mfx@type
    if (!unconditional && !isFALSE(vcov)) {
        mfx@vcov_type <- get_vcov_label(vcov)
        mfx@vcov_model <- get_vcov(mfx@model, vcov = vcov, type = type, ...)
    }
    mfx <- add_hypothesis(mfx, hypothesis)
    dots[["modeldata"]] <- NULL

    # S4 owns the fitted model and inference state. The request describes
    # the computation and is never copied back into slots.
    plan <- compile_estimand(mfx@calling_function, mfx@variables, mfx@cross)
    plan$setup$capabilities <- capabilities
    request <- list(
        plan = plan,
        hypothesis = mfx@hypothesis, grid_vars = mfx@variable_names_datagrid,
        by = by, vcov = vcov, dots = dots, df = df,
        type = type, inverse_link = link, unconditional = unconditional
    )
    result <- run_estimation_plan(request, mfx)
    format_estimation_result(transform, equivalence, ...,
        .request = request, .result = result)
}


format_estimation_result <- function(
    transform, equivalence, ..., .request, .result,
    conf_int = TRUE, pre_transform = NULL, drop_group = layout$drop_group) {
    plan <- .request$plan
    layout <- plan$setup
    by <- .request$by
    mfx <- .result$mfx
    out <- .result$estimates
    finite_df <- .request$unconditional && unconditional_df_has_finite(mfx@df)
    report_df <- layout$report_df && (!.request$unconditional || finite_df) && is.numeric(mfx@df)
    if (report_df) {
        out[["df"]] <- if (nrow(out)) mfx@df else numeric()
        data.table::setcolorder(out, "df", after = "estimate")
    }
    # Never interpret a predictor named df as inference metadata (#1803).
    if (!report_df && !finite_df && "df" %in% names(out)) out[["df"]] <- NULL
    if (.request$inverse_link) {
        pre_transform <- tryCatch(insight::link_inverse(mfx@model), error = function(e) identity)
    }
    conf_int <- conf_int && (!isFALSE(.request$vcov) || layout$native_intervals) &&
        ("std.error" %in% names(out) || !is.null(mfx@draws))

    finalize_estimates(
        out = out, mfx = mfx, by = by, transform = transform,
        equivalence = equivalence, class_name = plan$kind, drop_group = drop_group,
        conf_int = conf_int, pre_transform = pre_transform, ..., .source = .result$display, .plan = .result$plan, .unconditional = .request$unconditional
    )
}


run_estimation_plan <- function(request, mfx) {
    plan <- request$plan
    if (isTRUE(getOption("marginaleffects_aggregate", TRUE))) {
        result <- run_aggregate_plan(request, mfx)
        if (!is.null(result)) return(result)
    }
    evaluation <- build_interventions(mfx, plan)
    mfx <- add_degrees_of_freedom(mfx, request$df, request$by, mfx@hypothesis,
        request$vcov, newdata = evaluation$reference)
    # Cache only inputs used for prediction. Metadata-only reference rows
    # need no design matrix.
    if ((request$unconditional || is.matrix(mfx@vcov_model)) &&
        plan$setup$capabilities$matrix_cache && !model_has_effective_offset(mfx@model)) {
        # Replay and unconditional inference have their own matrix consumers.
        structured <- isTRUE(getOption("marginaleffects_xtx", FALSE)) &&
            !request$unconditional &&
            !settings_equal("marginaleffects_capture_simulation_replay", TRUE) &&
            xtx_supported(mfx@model)
        for (key in intersect(names(evaluation$grids), plan$inputs)) {
            evaluation$grids[[key]] <- add_model_matrix_attribute(
                mfx, evaluation$grids[[key]], cache = TRUE, structured = structured)
        }
    }
    # Expose only real observations, retaining their cached design matrix.
    mfx@newdata <- evaluation$reference
    mm <- attr(evaluation$grids$newdata, "marginaleffects_model_matrix")
    if (!is.null(mm)) {
        if (!is.null(evaluation$rows)) mm <- mm[!is.na(evaluation$rows), , drop = FALSE]
        attr(mfx@newdata, "marginaleffects_model_matrix") <- mm
    }
    built <- build_estimation_plan(request, mfx@model, evaluation)
    if (length(mfx@df) > 1L && !is.null(built$display)) {
        mfx@df <- mfx@df[built$display]
    }
    result <- plan_std_error(built, mfx, vcov = request$vcov,
        dots = request$dots)
    result$display <- built$display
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
            kind = kind, inputs = plan_inputs(kind, FALSE),
            setup = list(variables = variables, substitutions = list(newdata = character()),
                drop_group = TRUE, report_df = TRUE, native_intervals = FALSE)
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
    list(
        kind = kind, inputs = plan_inputs(kind, need_y),
        setup = list(
            variables = variables,
            substitutions = list(lo = "lo", hi = "hi", original = character()),
            drop_group = FALSE, report_df = FALSE, native_intervals = TRUE,
            reduction = reduction, pool = !keep, draw_center = "option", custom = custom, cross = cross
        )
    )
}


build_estimation_plan <- function(request, model, evaluation) {
    newdata <- evaluation$reference
    grids <- evaluation$grids
    plan <- request$plan
    type <- request$type
    hypothesis <- request$hypothesis
    dots <- utils::modifyList(list(), request$dots)
    # Keep model-specific arguments separate from the internal specification.
    capabilities <- plan$setup$capabilities
    if (!is.null(dots[["model_perturbed"]])) {
        model <- dots[["model_perturbed"]]
        capabilities <- model_capabilities(model)
    }
    verbose <- dots[["verbose"]] %||% TRUE
    dots[["model_perturbed"]] <- dots[["verbose"]] <- NULL
    plan$predict_args <- c(list(type = type, dots = dots), grids)

    inputs <- plan_grids(plan, initial = TRUE)
    frames <- predict_inputs(model, inputs, type, dots, joint = capabilities$joint_prediction)
    # Capture diagnostics before padding, joins or grouping.
    plan$layout <- prediction_layout(frames[[1L]], inputs[[1L]])
    plan$baseline <- lapply(frames, `[[`, "estimate")
    plan$n_pred <- length(plan$baseline[[1L]])
    # Capture draws before alignment can remove attributes by reference.
    draws <- if (!is.null(attr(frames[[1L]], "posterior_draws"))) {
        lapply(frames, attr, which = "posterior_draws")
    }
    # Only primary inputs evaluated with the model matrix can supply
    # cached linear predictors for the analytic derivative.
    if (is.null(draws)) {
        primary <- frames[names(frames) != "or"]
        used_matrix <- function(x) isTRUE(attr(x, "marginaleffects_model_matrix_used"))
        if (all(vapply(primary, used_matrix, logical(1)))) {
            plan$eta <- lapply(primary, attr, which = "marginaleffects_linear_predictor")
        }
    }
    rows <- align_estimate_rows(plan, frames[[1L]], evaluation, request, draws)
    plan <- rows$plan
    out <- rows$out
    if (!is.null(draws)) {
        draws <- plan_evaluate(plan, draws)
        if (!is.null(plan$setup$draw_center)) {
            data.table::set(out, j = "estimate", value = plan_draws_center(draws, plan$setup$draw_center))
        }
    }
    if (rows$aggregate) {
        agg <- record_plan_aggregation(out, newdata, rows$by, verbose)
        out <- agg$out
        plan$agg <- agg$agg
    }
    unit <- is.null(plan$agg) && !rows$reduced
    if (unit && (isFALSE(request$by) || is.function(hypothesis))) {
        columns <- if (isTRUE(plan$setup$cross)) {
            intersect(names(grids$original), names(newdata))
        } else names(newdata)
        out <- restore_source_columns(out, newdata, rows$display, plan_needs_y(plan), columns)
    }
    # Replay starts at prediction, after intervention and alignment.
    aligned <- rows$aligned && !isTRUE(plan$setup$custom)
    plan$setup <- NULL
    result <- plan_complete(plan, out, draws, hypothesis, rows$by,
        grids$original %||% newdata, request$grid_vars, aligned)
    if (unit && isFALSE(request$by) && is.null(hypothesis)) {
        result$display <- rows$display %||% seq_len(nrow(out))
    }
    result
}


# Compose model output -> evaluation point -> reference observation once.
# NULL means identity. Padding has no reference observation.
align_estimate_rows <- function(plan, frame, evaluation, request, draws) {
    original <- plan$predict_args$original
    newdata <- evaluation$reference
    n <- nrow(original %||% plan$predict_args$newdata)
    rows <- plan$layout$rows
    valid <- if (is.null(rows)) {
        nrow(frame) == n
    } else {
        checkmate::check_integerish(rows, len = nrow(frame), tol = 0, lower = 1L,
            upper = n, any.missing = FALSE)
    }
    if (!isTRUE(valid)) stop_sprintf("Cannot uniquely align model predictions with intervention rows.")
    plan$source_rows <- compose_rows(evaluation$rows, rows)
    source <- plan$source_rows
    out <- data.table(frame)
    data.table::setattr(out, "marginaleffects_rows", NULL)
    data.table::setattr(out, "posterior_draws", NULL)
    if (anyNA(source)) {
        plan$keep <- which(!is.na(source))
        source <- source[plan$keep]
        out <- out[plan$keep]
    }

    # A custom adapter's positions are not public identifiers.
    if ("rowid" %in% names(out)) data.table::set(out, j = "rowid", value = NULL)
    if (inherits(request$hypothesis, "formula")) {
        grid_vars <- c(request$grid_vars, sanitize_hypothesis_formula(request$hypothesis)$group)
    } else {
        grid_vars <- NULL
    }
    if (!is.null(original)) {
        return(record_contrast_rows(out, plan, newdata, request$by, grid_vars, draws, rows))
    }

    cols <- row_metadata_columns(request$by, newdata, grid_vars)
    for (col in setdiff(intersect(cols, names(newdata)), names(out))) {
        data.table::set(out, j = col, value = compose_rows(newdata[[col]], source))
    }
    by <- resolve_by_columns(request$by, out, "group")
    aligned <- identical(plan_evaluate(plan, plan$baseline), out[["estimate"]])
    list(out = out, plan = plan, by = by, aggregate = TRUE, aligned = aligned,
        display = source, reduced = FALSE)
}


# Only unit-level results have one reference observation per output row.
restore_source_columns <- function(out, newdata, rows, need_y, columns) {
    cols <- setdiff(columns, names(out))
    if (!length(cols)) return(out)
    extra <- if (is.null(rows)) {
        as_data_table_select(newdata, cols)
    } else if (data.table::is.data.table(newdata)) {
        newdata[rows, ..cols]
    } else {
        newdata[rows, cols, drop = FALSE]
    }
    last <- intersect(c("predicted_lo", "predicted_hi", if (!need_y) "predicted"), names(out))
    first <- setdiff(names(out), last)
    if (!length(last)) return(cbind(out, extra))
    cbind(out[, ..first], extra, out[, ..last])
}


# Keep only the labels needed to verify positional replay.
prediction_layout <- function(frame, grid = frame) {
    rows <- prediction_rows(frame)
    if (identical(rows, seq_len(nrow(grid)))) rows <- NULL
    list(n = nrow(frame), rows = rows, group = frame[["group"]], source = .row_names_info(grid, 0L))
}


# Initial predictions carry row labels, draws and model-specific attributes.
# Replay needs only estimates, with errors passed to the inference backend.
predict_inputs <- function(model, grids, type, dots, replay = FALSE, joint = FALSE) {
    frames <- if (joint && !is.null(grids$lo)) {
        pair <- predict_joint_pair(model, grids$lo, grids$hi, type, dots)
        rest <- grids[setdiff(names(grids), c("lo", "hi"))]
        if (length(rest)) c(pair, predict_inputs(model, rest, type, dots)) else pair
    } else {
        predict_fun <- if (replay) get_predict else get_predict_error
        args <- c(list(model = model, type = type, newdata = NULL), dots)
        lapply(grids, function(grid) {
            args["newdata"] <- list(grid)
            do_call(predict_fun, args)
        })
    }

    # Equal lengths alone cannot detect a permutation of outcomes or rows.
    for (i in seq_along(frames)[-1L]) {
        if (!identical(prediction_layout(frames[[1L]], grids[[1L]]), prediction_layout(frames[[i]], grids[[i]]))) {
            stop_sprintf("Model predictions returned different rows or outcome groups across intervention grids.")
        }
    }
    frames
}


# Older plans recorded the original prediction as a separate flag.
plan_needs_y <- function(plan) {
    "or" %in% names(plan_input_names(plan))
}


plan_input_names <- function(plan) {
    # Serialized plans from earlier versions did not record the grid mapping.
    plan$inputs %||% plan_inputs(plan$kind, plan$need_y)
}


plan_grids <- function(plan, initial = FALSE) {
    inputs <- plan_input_names(plan)
    # Keep low-first sampling on the first pass and historical replay order.
    if (initial && "lo" %in% names(inputs)) inputs <- inputs[c("lo", setdiff(names(inputs), "lo"))]
    stats::setNames(plan$predict_args[inputs], names(inputs))
}


plan_predict <- function(.plan, model_perturbed, ...) {
    spec <- .plan$predict_args
    dots <- sanitize_plan_predict_args(spec$dots, list(...))
    inputs <- plan_grids(.plan)
    frames <- predict_inputs(model_perturbed, inputs, spec$type, dots, replay = TRUE)
    # All grids can change order together. Older saved plans lack labels.
    if (!is.null(.plan$layout) && !identical(.plan$layout, prediction_layout(frames[[1L]], inputs[[1L]]))) {
        stop_sprintf("Model predictions changed rows or outcome groups during replay.")
    }
    lapply(frames, `[[`, "estimate")
}


plan_evaluate <- function(plan, values) {
    x <- values[[1L]]
    stopifnot(plan_nrow(x) == plan$n_pred)
    groups <- comparison_groups(plan)
    # An empty operation sequence preserves the input, including draw columns.
    if (!length(groups)) return(plan_output_rows(plan, x))
    hi <- values$hi
    lo <- values$lo
    y <- values$or
    stopifnot(plan_nrow(hi) == plan$n_pred, plan_nrow(lo) == plan$n_pred)
    if (is.matrix(x)) {
        estimate <- matrix(NA_real_, plan$n_comp, ncol(x))
        for (g in groups) estimate[g$out_idx, ] <- comparison_plan_group_eval_draws(g, hi, lo, y)
    } else {
        estimate <- numeric(plan$n_comp)
        for (g in groups) estimate[g$out_idx] <- comparison_plan_group_eval(g, hi, lo, y)
    }
    plan_output_rows(plan, estimate)
}


plan_apply_stages <- function(plan, values) {
    est <- plan_evaluate(plan, values)
    # Differentiate the hypothesis at its input, after aggregation.
    if (!is.null(plan$agg)) est <- apply_plan_aggregation(plan$agg, est)
    pre <- est
    if (!is.null(plan$hyp)) est <- apply_plan_hypothesis(plan$hyp, est)
    list(pre = pre, post = est)
}
