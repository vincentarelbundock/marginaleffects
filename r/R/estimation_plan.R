# Call reconstruction, newdata capture and imputation use the public frame.
# The two estimands share the remaining validation, execution and reporting.
estimate_request <- function(
    mfx, variables, type, by, vcov, conf_level, transform, hypothesis,
    equivalence, df, numderiv, ..., .kind, .comparison = NULL, .cross = FALSE, .eps = NULL) {
    paired <- identical(.kind, "comparisons")
    unconditional <- inherits(vcov, "marginaleffects_vcov_unconditional")
    if (!paired && unconditional) vcov <- sanitize_unconditional_vcov_request(vcov, mfx)
    dots <- list(...)
    sanity_dots(model = mfx@model, ...)
    if (paired) {
        if (unconditional) vcov <- sanitize_unconditional_vcov_request(vcov, mfx)
        mfx@conf_level <- sanitize_conf_level(conf_level, ...)
    }
    mfx <- add_numderiv(mfx, numderiv)
    if (paired) {
        eps <- .eps
        checkmate::assert_number(eps, lower = 1e-10, null.ok = TRUE)
    }
    mfx <- add_by(mfx, by)
    sanity_reserved(mfx)

    cross <- FALSE
    if (paired) {
        cross <- sanitize_cross(.cross, variables, mfx@model)
        mfx@type <- sanitize_type(mfx@model, type, calling_function = mfx@calling_function)
        sanity_comparison(.comparison)
        transform <- sanitize_transform(transform)
        mfx <- add_variables(variables, mfx)

        # Comparisons need degrees of freedom and covariance before building
        # the two grids. Predictions use the unpadded grid returned below.
        mfx <- add_degrees_of_freedom(mfx, df, by, hypothesis, vcov)
        if (!unconditional) {
            mfx@vcov_type <- get_vcov_label(vcov)
            mfx@vcov_model <- get_vcov(mfx@model, vcov = vcov, type = mfx@type, ...)
        }
        mfx <- add_hypothesis(mfx, hypothesis)
        dots[["modeldata"]] <- NULL
        variables <- mfx@variables
    } else {
        mfx@type <- sanitize_type(mfx@model, type, by, hypothesis, mfx@calling_function)
        if (identical(mfx@type, "invlink(link)") && !is.null(hypothesis)) {
            mfx@type <- "response"
            warn_sprintf(
                'The `type="invlink"` argument is not available unless `hypothesis` is `NULL` or a single number. The value of the `type` argument was changed to "response" automatically. To suppress this warning, use `type="response"` explicitly in your function call.'
            )
        }
        mfx <- add_hypothesis(mfx, hypothesis)
        transform <- sanitize_transform(transform)
        mfx@conf_level <- sanitize_conf_level(conf_level, ...)
        if (!is.null(variables)) {
            mfx <- add_variables(variables, mfx)
            variables <- mfx@variables
        }
    }

    # Freeze normalized inputs before grid expansion. Keep the original
    # context for model adapters and the public object's metadata.
    link <- !paired && identical(mfx@type, "invlink(link)")
    request <- list(
        context = mfx, spec = compile_estimand(.kind, variables, cross),
        by = by, vcov = vcov, dots = dots, numderiv = if (paired) numderiv,
        type = if (link) "link" else mfx@type, inverse_link = link,
        unconditional = unconditional
    )
    result <- run_estimation_plan(request)
    format_estimation_result(df, transform, equivalence, ...,
        .request = request, .result = result)
}


format_estimation_result <- function(
    df, transform, equivalence, ..., .request, .result,
    conf_int = TRUE, pre_transform = NULL, drop_group = !paired) {
    kind <- .request$spec$kind
    paired <- identical(kind, "comparisons")
    unconditional <- .request$unconditional
    by <- .request$by
    vcov <- .request$vcov

    # Only reporting needs the fitted model and computed quantities together.
    mfx <- .request$context
    mfx@newdata <- .result$newdata
    mfx@variable_names_by <- .result$variable_names_by
    mfx@draws <- .result$draws
    mfx@vcov_model <- .result$vcov_model
    mfx@vcov_type <- .result$vcov_type
    mfx@jacobian <- .result$jacobian
    mfx@jacobian_method <- .result$jacobian_method
    out <- .result$estimates
    if (!paired) {
        mfx <- add_degrees_of_freedom(mfx, df, by, mfx@hypothesis, vcov, newdata = .result$source)
        if (unconditional && !unconditional_df_has_finite(mfx@df)) {
            if ("df" %in% names(out)) out$df <- NULL
        } else if (is.numeric(mfx@df)) {
            out$df <- mfx@df
        }
        out <- data.table::data.table(out)
        data.table::setDT(mfx@newdata)
    }

    # Contrasts restore metadata from the observed side of each intervention.
    # Predictions restore it from the evaluation grid using the row ID.
    out <- merge_original_data(out, if (paired) .result$source else mfx@newdata,
        by = by, deduplicate = paired, keys = .request$spec$keys)
    # A predictor named df must not supply degrees of freedom (#1803).
    if (paired) {
        if (!(unconditional && unconditional_df_has_finite(mfx@df)) && "df" %in% names(out)) {
            out[["df"]] <- NULL
        }
    } else {
        if (.request$inverse_link) {
            pre_transform <- tryCatch(insight::link_inverse(mfx@model), error = function(e) identity)
        }
        conf_int <- (!isFALSE(vcov) || unconditional) &&
            ("std.error" %in% names(out) || !is.null(mfx@draws))
    }

    finalize_estimates(
        out = out, mfx = mfx, by = by, transform = transform,
        equivalence = equivalence, class_name = kind, drop_group = drop_group,
        conf_int = conf_int, pre_transform = pre_transform, ..., .plan = .result$plan
    )
}


run_estimation_plan <- function(request) {
    spec <- request$spec
    mfx <- request$context
    type <- request$type
    vcov <- request$vcov
    dots <- request$dots
    paired <- identical(spec$kind, "comparisons")
    evaluation <- spec$grid(mfx, spec, vcov)
    if (!paired) mfx@newdata <- evaluation$grids$newdata
    built <- build_estimation_plan(request, mfx, evaluation$grids)

    # Comparisons need the covariance before constructing their grids.
    # Predictions defer it until the model has produced the point estimates.
    if (!paired && !isFALSE(vcov) && !request$unconditional) {
        mfx@vcov_type <- get_vcov_label(vcov)
        mfx@vcov_model <- do_call(get_vcov, c(list(mfx@model, vcov = vcov, type = type), dots))
    }

    result <- plan_std_error(
        built = built,
        mfx = mfx,
        vcov = vcov,
        dots = dots,
        numderiv = request$numderiv
    )
    result$newdata <- mfx@newdata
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
            grid = prediction_grids, record = record_prediction_rows, keys = "rowid",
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
        keys = c("rowid", "rowidcf", "term", "contrast", "by"),
        reduction = reduction, aggregate = !keep,
        derivative = if (numeric) "numeric" else "contrast",
        custom = custom, cross = cross
    )
}


comparison_grids <- function(mfx, spec, vcov) {
    grids <- get_comparisons_data(mfx, spec$variables, spec$cross,
        inherits(vcov, "marginaleffects_vcov_unconditional"))
    list(source = grids$original, grids = grids)
}


build_estimation_plan <- function(request, mfx, grids) {
    spec <- request$spec
    type <- request$type
    by <- request$by
    hypothesis <- mfx@hypothesis
    dots <- utils::modifyList(list(), request$dots)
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
        variables = spec$variables,
        inputs = spec$inputs,
        derivative = spec$derivative,
        predict_args = c(list(type = type, dots = dots), grids),
        need_y = need_y
    )

    # Extension methods can inspect the original prediction context on
    # both the first call and replay. Paired adapters take only their grids.
    if (!is.null(grids$newdata)) plan$predict_args$mfx <- mfx
    frames <- predict_inputs(model, plan_grids(plan, initial = TRUE), type, dots,
        mfx = plan$predict_args$mfx)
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


# Initial predictions carry row labels, draws and model-specific attributes.
# Replay needs only estimates, with errors passed to the inference backend.
predict_inputs <- function(model, grids, type, dots, mfx = NULL, replay = FALSE) {
    if (!replay && !is.null(grids$lo) && model_capabilities(model)$joint_prediction) {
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
        est <- plan_output_rows(plan, est)
    } else {
        est <- comparison_plan_apply_groups(plan, values$hi, values$lo, values$or)
    }

    # Differentiate the hypothesis at its input, after aggregation.
    if (!is.null(plan$agg)) est <- apply_plan_aggregation(plan$agg, est)
    pre <- est
    if (!is.null(plan$hyp)) est <- apply_plan_hypothesis(plan$hyp, est)
    list(pre = pre, post = est)
}
