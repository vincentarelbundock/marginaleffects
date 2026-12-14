stop_unconditional <- function(reason) {
    msg <- switch(
        reason,
        "hypotheses" = paste0(
            "`vcov = \"unconditional\"` is only available for predictions, ",
            "comparisons, and slopes computed by `marginaleffects`. Use ",
            "`avg_predictions()`, `avg_comparisons()`, or `avg_slopes()` with ",
            "`vcov = \"unconditional\"`, then call `hypotheses()` on the result ",
            "if needed."
        ),
        "inferences" = paste0(
            "`inferences()` is not available for objects computed with ",
            "`vcov = \"unconditional\"`. Use the unconditional standard errors ",
            "from the original `avg_*()` call, or refit the original call with ",
            "`vcov = FALSE` before applying `inferences()`."
        )
    )
    if (is.null(msg)) {
        stop_sprintf("Internal error: unknown unconditional stop reason: %s.", reason %||% "NULL")
    }
    stop_sprintf(msg)
}

sanitize_unconditional_vcov_request <- function(vcov, mfx) {
    if (!inherits(vcov, "marginaleffects_vcov_unconditional")) {
        stop_sprintf("Internal error: unconditional vcov sanitization requires a `vcovUnconditional()` object.")
    }

    calling_function <- tryCatch(mfx@calling_function, error = function(e) NULL)
    validate_unconditional_model_support(mfx@model, kind = calling_function)

    # The survey design already identifies the clusters, and its own variance
    # estimator is used; see get_unconditional_vcov_survey().
    if (inherits(mfx@model, "svyglm") && !is.null(vcov$cluster)) {
        msg <- paste0(
            "`cluster` cannot be supplied to `vcovUnconditional()` for `svyglm` models. ",
            "The standard errors already account for the clusters, strata, and other ",
            "features of the survey design used to fit the model."
        )
        stop_sprintf(msg)
    }

    # WeightIt fits store `cluster` in their call, and use it for their own
    # `vcov()`, but `estfun()` and `bread()` do not carry it. Ignoring it
    # would give standard errors which treat the rows as independent.
    if (inherits(mfx@model, c("glm_weightit", "multinom_weightit", "ordinal_weightit")) &&
        !is.null(mfx@model[["call"]][["cluster"]]) && is.null(vcov$cluster)) {
        msg <- paste0(
            "This model was fitted with `cluster = %s`, which `vcov = \"unconditional\"` ",
            "does not read from the model. Supply it explicitly, as in ",
            "`vcov = vcovUnconditional(cluster = %s)`."
        )
        cl <- paste(deparse(mfx@model[["call"]][["cluster"]]), collapse = " ")
        stop_sprintf(msg, cl, cl)
    }

    # The design-based variance targets averages over the population, so the
    # user must say which averaging weights to use. Any explicit `wts` is
    # accepted, but svytotal() applies the calibration adjustment to the whole
    # linearization, which is only valid for averages weighted by the survey
    # weights.
    if (inherits(mfx@model, "svyglm") && (is.null(mfx@wts) || isFALSE(mfx@wts))) {
        msg <- paste0(
            "`vcov = \"unconditional\"` with `svyglm` models requires the `wts` argument. ",
            "Use `wts = TRUE` or `wts = \"(weights)\"` to average with the survey weights. ",
            "Other weights are accepted, but on calibrated, post-stratified, or raked ",
            "designs the standard errors are only valid when `wts` are the survey weights."
        )
        stop_sprintf(msg)
    }

    modeldata <- data.table::as.data.table(mfx@modeldata)
    auxdata <- if (inherits(vcov$cluster, "formula")) {
        get_unconditional_auxdata(mfx, nrow(modeldata))
    }
    vcov_info <- sanitize_unconditional_vcov_arg(
        type = vcov$type,
        cluster = vcov$cluster,
        modeldata = modeldata,
        auxdata = auxdata
    )
    structure(
        list(vcov = vcov_info),
        class = "marginaleffects_vcov_unconditional"
    )
}


validate_unconditional_model_support <- function(model, kind) {
    # Deliberately inspect the primary class to reject unvalidated subclasses
    # such as `mlm`, even when they also inherit from a supported class.
    primary_class <- class(model)[1]

    # Hansen–Overgaard do not explicitly validate censored or survival models.
    # Their estimating systems can also contain nuisance parameters whose
    # influence is not represented by the current coefficient-only Jacobian.
    if (inherits(model, c("tobit", "survreg", "coxph"))) {
        msg <- paste0(
            "`vcov = \"unconditional\"` is not supported for censored or ",
            "survival models of class \"%s\". These models are outside the ",
            "currently validated conditional-mean setup and can require ",
            "additional nuisance-parameter influence functions. Use a ",
            "bootstrap method instead."
        )
        stop_sprintf(msg, primary_class)
    }

    # `glm_weightit` (and its `lm_weightit` alias, which shares the class),
    # `multinom_weightit`, and `ordinal_weightit` are included because
    # `WeightIt` supplies `estfun()` and `bread()` methods that already fold
    # the weight-estimation correction into the outcome-coefficient scores, so
    # `scores %*% bread` is a complete influence function in the convention
    # used by `get_unconditional_beta_dot()`. `nnet::multinom()` and
    # `MASS::polr()` are maximum-likelihood fits whose `sandwich` scores and
    # breads are named like their coefficients, cutpoints included for `polr`.
    # Multinomial and ordinal models return one block of predictions per
    # outcome level; `sanitize_unconditional_plan()` maps each block back to
    # the source rows. `coxph_weightit` is rejected by the survival guard above.
    weightit_classes <- c("glm_weightit", "multinom_weightit", "ordinal_weightit")
    categorical_classes <- c("multinom", "polr")
    supported <- c("lm", "glm", "svyglm", weightit_classes, categorical_classes)
    if (isTRUE(primary_class %in% categorical_classes)) {
        validate_unconditional_categorical_fit(model)
    }
    if (isTRUE(primary_class %in% supported)) {
        return(invisible(TRUE))
    }

    if (inherits(model, "fixest")) {
        has_fixed_effects <- !is.null(model[["fixef_vars"]])
        if (!has_fixed_effects) {
            return(invisible(TRUE))
        }
        if (identical(kind, "predictions")) {
            msg <- paste0(
                "`vcov = \"unconditional\"` is not supported for average ",
                "predictions from `fixest` models with fixed effects because ",
                "fixed-effect uncertainty is not represented."
            )
            stop_sprintf(msg)
        }
        if (!identical(model[["method_type"]], "feols")) {
            msg <- paste0(
                "`vcov = \"unconditional\"` is not supported for nonlinear ",
                "`fixest` models with fixed effects because fixed-effect ",
                "uncertainty is not represented."
            )
            stop_sprintf(msg)
        }
        return(invisible(TRUE))
    }

    reason <- paste0(
        "only explicitly validated model classes are supported. ",
        "Currently supported classes include `lm`, `glm`, `svyglm`, ",
        "`glm_weightit`, `multinom_weightit`, `ordinal_weightit`, `multinom`, ",
        "`polr`, and selected `fixest` models"
    )
    msg <- paste0(
        "`vcov = \"unconditional\"` is not currently supported for models ",
        "of class \"%s\": %s. Use a bootstrap method instead."
    )
    stop_sprintf(
        msg,
        class(model)[1],
        reason
    )
}


# `nnet::multinom()` and `MASS::polr()` are supported by class, but some
# options give a fit whose `sandwich` scores or bread do not describe the
# estimator which was fitted, so `scores %*% bread` is not its influence
# function. These options are rejected by name: checking that the scores sum
# to zero would miss a penalized estimate which coincides with the unpenalized
# one, and weights which are all equal.
validate_unconditional_categorical_fit <- function(model) {
    stop_fit <- function(what, why) {
        stop_sprintf(
            "`vcov = \"unconditional\"` does not support %s: %s",
            what,
            why
        )
    }

    if (identical(class(model)[1], "multinom")) {
        # A matrix response holds counts per level, and `lev` is empty.
        # `sandwich::estfun()` assumes one categorical outcome per row.
        if (length(model[["lev"]]) == 0L) {
            stop_fit(
                "`nnet::multinom()` models with a matrix response",
                "the scores assume one categorical outcome per row. Reshape the data to one row per observation, with case weights if needed."
            )
        }

        # The scores and the Hessian are those of the unpenalized likelihood.
        # `decay = TRUE` is stored as a logical, so compare its numeric value.
        decay <- model[["decay"]]
        if (!is.null(decay) && isTRUE(any(as.numeric(decay) != 0))) {
            stop_fit(
                "`nnet::multinom()` models fitted with a `decay` penalty",
                "the scores and Hessian behind the standard errors ignore the penalty. Use a bootstrap method instead."
            )
        }

        # `summ` sorts or collapses the observations before fitting, so the
        # residuals in the scores are not in the order of the model data. It
        # is only stored in the call, and a variable may have changed since
        # the fit, so anything but a literal 0 is treated as set.
        summ <- model[["call"]][["summ"]]
        if (!is.null(summ)) {
            if (!(is.numeric(summ) && length(summ) == 1L && isTRUE(summ == 0))) {
                stop_fit(
                    "`nnet::multinom()` models fitted with the `summ` argument",
                    "it sorts or collapses the observations, so the scores no longer match the rows of the data. Refit with `summ = 0`, the default."
                )
            }
        }

        # `predict.multinom()` drops the offset from the inputs when `newdata`
        # is supplied, so the predictions themselves are wrong.
        if (model_has_effective_offset(model)) {
            stop_fit(
                "`nnet::multinom()` models with an offset",
                "`predict.multinom()` ignores the offset when `newdata` is supplied."
            )
        }

        # `sandwich::estfun()` rebuilds the design with the default
        # contrasts, but labels its columns with the fitted coefficients, so
        # non-default contrasts give scores in the wrong basis.
        x_fit <- tryCatch(
            stats::model.matrix(
                stats::terms(model),
                stats::model.frame(model),
                contrasts.arg = model[["contrasts"]]
            ),
            error = function(e) NULL
        )
        x_sw <- tryCatch(stats::model.matrix(model), error = function(e) NULL)
        if (!is.null(x_fit) && !is.null(x_sw) &&
            !isTRUE(all.equal(unname(x_fit), unname(x_sw), check.attributes = FALSE))) {
            stop_fit(
                "`nnet::multinom()` models fitted with non-default `contrasts`",
                "the scores are computed with the default contrasts. Refit with the default contrasts."
            )
        }

        # With `na.exclude`, `residuals()` is padded with `NA` for the dropped
        # rows, and the scores no longer line up with the design.
        if (inherits(model[["na.action"]], "exclude")) {
            stop_fit(
                "`nnet::multinom()` models fitted with `na.action = na.exclude`",
                "the scores are misaligned with the rows used in the fit. Refit with `na.action = na.omit`."
            )
        }
    }

    if (identical(class(model)[1], "polr")) {
        # `sandwich::estfun.polr()` builds the link with `make.link()`, which
        # has no log-log link.
        if (identical(model[["method"]], "loglog")) {
            stop_fit(
                "`MASS::polr()` models with `method = \"loglog\"`",
                "`sandwich::estfun()` does not support this link. Use a bootstrap method instead."
            )
        }
        # `sandwich::estfun.polr()` reads the model frame.
        if (is.null(model[["model"]])) {
            stop_fit(
                "`MASS::polr()` models fitted with `model = FALSE`",
                "the scores need the stored model frame. Refit with `model = TRUE`, the default."
            )
        }
    }

    invisible(TRUE)
}


# Number of outcome levels of a multinomial or ordinal model: an upper bound on
# the number of blocks of predictions.
get_unconditional_n_levels <- function(model) {
    lev <- model[["lev"]]
    if (length(lev) > 0L) {
        return(length(lev))
    }
    y <- tryCatch(insight::get_response(model), error = function(e) NULL)
    if (is.null(y)) {
        return(0L)
    }
    length(unique(y[!is.na(y)]))
}


validate_unconditional_plan_target <- function(plan) {
    scalar_comparison <- identical(plan$kind, "comparisons") &&
        any(vapply(plan$groups, function(group) {
            isTRUE(group$scalar) && length(group$idx) > 1L
        }, logical(1)))

    if (!is.null(plan$agg) || scalar_comparison) {
        return(invisible(TRUE))
    }

    if (!is.null(plan$hyp)) {
        msg <- paste0(
            "`vcov = \"unconditional\"` does not support `hypothesis` ",
            "applied directly to unit-level effects. Use an `avg_*()` ",
            "function, a `by` argument, or a scalar comparison before ",
            "`hypothesis`."
        )
        stop_sprintf(msg)
    }

    msg <- paste0(
        "`vcov = \"unconditional\"` is only supported for averaged or ",
        "aggregated effects. Use an `avg_*()` function, a `by` argument, ",
        "or a scalar comparison."
    )
    stop_sprintf(msg)
}


validate_unconditional_fixest_plan <- function(model, plan) {
    if (
        !inherits(model, "fixest") ||
            is.null(model[["fixef_vars"]]) ||
            !identical(plan$kind, "comparisons")
    ) {
        return(invisible(TRUE))
    }

    # `fixest::estfun()` and `fixest::bread()` do not expose the individual
    # absorbed fixed-effect coefficients. For linear `feols` models this is
    # harmless when the estimand depends only on hi - lo: the same additive
    # fixed effect appears in both predictions and cancels exactly. dydx and
    # dyex are rescalings of that difference and inherit the same invariance.
    # Ratios, prediction-level elasticities, expdydx, and arbitrary functions
    # can depend on the prediction levels, so fixed-effect uncertainty need not
    # cancel and those comparisons are rejected conservatively.
    allowed <- c(
        "difference", "differenceavg", "differenceavgwts",
        "dydx", "dydxavg", "dydxavgwts",
        "dyex", "dyexavg", "dyexavgwts"
    )
    fun_keys <- vapply(plan$groups, function(group) {
        key <- group$fun_key
        if (length(key) != 1L || is.na(key)) NA_character_ else key
    }, character(1))
    invalid <- unique(fun_keys[is.na(fun_keys) | !fun_keys %in% allowed])
    if (length(invalid) > 0L) {
        labels <- ifelse(is.na(invalid), "custom function", sprintf("`%s`", invalid))
        stop_sprintf(
            paste0(
                "`vcov = \"unconditional\"` supports `feols` models with fixed effects only for ",
                "additive differences and `dydx` or `dyex` slopes, where the fixed effects cancel. ",
                "Unsupported comparison: %s. Use a supported comparison or a bootstrap method."
            ),
            toString(labels)
        )
    }

    # Use the parsed fixed-effect formula rather than `fixef_vars`: the latter
    # stores combined effects such as `id^time` as one string. `all.vars()` also
    # extracts the slope variable from varying-slope terms such as `id[x]`.
    fixef_formula <- tryCatch(model[["fml_all"]][["fixef"]], error = function(e) NULL)
    fixef_variables <- tryCatch(all.vars(fixef_formula), error = function(e) character())
    if (length(fixef_variables) == 0L) {
        stop_sprintf(
            paste0(
                "`vcov = \"unconditional\"` could not identify the fixed-effect variables in this ",
                "`feols` model, so it cannot verify that fixed effects cancel. Use a bootstrap method."
            )
        )
    }

    hi <- plan$predict_args$hi
    lo <- plan$predict_args$lo
    missing <- setdiff(fixef_variables, intersect(colnames(hi), colnames(lo)))
    if (length(missing) > 0L) {
        stop_sprintf(
            paste0(
                "`vcov = \"unconditional\"` could not verify these fixed-effect or varying-slope ",
                "variables in the counterfactual data: %s. Use a bootstrap method."
            ),
            toString(sprintf("`%s`", missing))
        )
    }

    # Exact equality is intentional. A varying-slope variable can change by a
    # very small finite-difference step, which a tolerance-based comparison
    # could incorrectly treat as unchanged.
    changed <- fixef_variables[vapply(
        fixef_variables,
        function(variable) !identical(hi[[variable]], lo[[variable]]),
        logical(1)
    )]
    if (length(changed) > 0L) {
        stop_sprintf(
            paste0(
                "`vcov = \"unconditional\"` cannot vary fixed-effect or varying-slope variables ",
                "because their uncertainty does not cancel: %s. Use a different focal variable or ",
                "a bootstrap method."
            ),
            toString(sprintf("`%s`", changed))
        )
    }

    invisible(TRUE)
}


sanitize_unconditional_plan <- function(
    plan,
    model,
    modeldata,
    n,
    n_estimates,
    allow_mismatch = character()) {
    if (identical(plan$kind, "predictions")) {
        source <- plan$predict_args$newdata
        n_pred <- plan$n_pred
    } else {
        source <- plan$predict_args$original
        n_pred <- length(plan$baseline_hi)
    }

    msg <- paste0(
        "`vcov = \"unconditional\"` requires each row of `newdata` to identify a ",
        "unique row of the original model data: use original model-data rows, ",
        "a subset of them, or a counterfactual grid built from them by ",
        "`datagrid(model = model, ...)` or by a `datagrid()` call in the ",
        "`newdata` argument (these carry their row IDs). Otherwise, rows are ",
        "matched by value: supply full rows (including the response) when units ",
        "share predictor values."
    )

    # `original` is NULL for `cross = TRUE` comparisons.
    if (!inherits(source, "data.frame")) {
        stop_sprintf(msg)
    }

    # Map every prediction row to the source row it was computed from. Models
    # with several outcome levels return one block of predictions per level,
    # each repeating the source rows in order; this is the layout `add_rowid()`
    # assumes, and it has been checked for the classes below. Any other model
    # must return one prediction per source row. Mapping before `keep` matters
    # because `keep` indexes prediction rows, not source rows.
    n_source <- nrow(source)
    block_classes <- c("multinom", "polr", "multinom_weightit", "ordinal_weightit")
    if (length(n_pred) != 1L || n_pred == n_source) {
        source_idx <- seq_len(n_source)
    } else if (
        isTRUE(class(model)[1] %in% block_classes) &&
            n_source > 0L &&
            n_pred %% n_source == 0L &&
            n_pred %/% n_source <= get_unconditional_n_levels(model)
    ) {
        source_idx <- rep(seq_len(n_source), times = n_pred %/% n_source)
    } else {
        stop_sprintf(
            paste0(
                "`vcov = \"unconditional\"` is not supported for models of class `%s` ",
                "with this `type`: the model returned %d predictions for %d rows of ",
                "`newdata`, and they cannot be mapped to rows of the model data. ",
                "Supported multi-outcome classes are `multinom`, `polr`, ",
                "`multinom_weightit`, and `ordinal_weightit`."
            ),
            class(model)[1],
            n_pred,
            n_source
        )
    }
    if (identical(plan$kind, "predictions") && !is.null(plan$keep)) {
        source_idx <- source_idx[plan$keep]
    }
    used <- unique(source_idx)

    rowid <- resolve_unconditional_rowid(
        source[used, , drop = FALSE],
        n,
        modeldata = modeldata,
        allow_mismatch = allow_mismatch,
        message = msg,
        model = model
    )
    rowid <- rowid[match(source_idx, used)]

    validate_unconditional_plan_target(plan)
    validate_unconditional_fixest_plan(model, plan)

    rowid
}


get_unconditional_allow_mismatch <- function(mfx, variables = NULL) {
    out <- character()

    if (isTRUE(checkmate::check_list(variables))) {
        for (v in variables) {
            if (isTRUE(checkmate::check_string(v$name))) {
                out <- c(out, v$name)
            }
        }
    }

    out <- c(out, tryCatch(mfx@variable_names_datagrid, error = function(e) character()))
    unique(stats::na.omit(out))
}


# Map evaluation rows to model-data rows; see modeldata_row_index(). Focal
# and grid variables may hold counterfactual values, so they are not used to
# match rows by value.
resolve_unconditional_rowid <- function(
    x,
    n,
    modeldata = NULL,
    allow_mismatch = character(),
    message = NULL,
    model = NULL) {
    if (is.null(message)) {
        message <- "`vcov = \"unconditional\"` currently requires evaluation rows to map to the original model data."
    }
    out <- modeldata_row_index(x, modeldata, overwritten = allow_mismatch, model = model)
    if (is.null(out) || any(out < 1L | out > n)) {
        stop_sprintf(message)
    }
    out
}


sanitize_unconditional_vcov_arg <- function(type, cluster, modeldata, auxdata) {
    type_choices <- c("HC0", "HC1")
    type_message <- paste0(
        "`type` must be one of ",
        paste(sprintf("\"%s\"", type_choices), collapse = ", "),
        "."
    )
    if (!isTRUE(checkmate::check_character(type, len = 1, any.missing = FALSE))) {
        stop_sprintf(type_message)
    }
    if (toupper(type) %in% c("HC2", "HC3", "HC4", "HC4M", "HC5")) {
        stop_sprintf(
            "`type = \"%s\"` is not available for unconditional inference because regression-leverage adjustments are not defined for the combined influence function. Use `type = \"HC0\"` or `type = \"HC1\"`.",
            type
        )
    }
    idx <- match(tolower(type), tolower(type_choices))
    if (is.na(idx)) {
        stop_sprintf(type_message)
    }
    type <- type_choices[idx]

    cluster_var <- NULL
    cluster_values <- NULL
    if (!is.null(cluster)) {
        cluster_message <- paste0(
            "`cluster` must be NULL or a one-sided formula with one bare variable name, ",
            "such as `~id`, for one-way clustered inference. Transformations and ",
            "multiple variables are not supported."
        )
        if (
            !isTRUE(checkmate::check_formula(cluster)) ||
                length(cluster) != 2L ||
                !is.symbol(cluster[[2L]])
        ) {
            stop_sprintf(cluster_message)
        }
        # Do not use `all.vars()` here: it would accept expressions such as
        # `~floor(id / 10)` and then silently extract the untransformed `id`.
        # Requiring a symbol makes the formula an unambiguous column reference.
        cluster_var <- as.character(cluster[[2L]])
        if (cluster_var %in% colnames(modeldata)) {
            cluster_values <- modeldata[[cluster_var]]
        } else if (cluster_var %in% colnames(auxdata)) {
            cluster_values <- auxdata[[cluster_var]]
        } else {
            stop_sprintf(
                "Cluster variable \"%s\" was not found in the model data.",
                cluster_var
            )
        }
        if (length(cluster_values) != nrow(modeldata)) {
            stop_sprintf(
                "Cluster variable \"%s\" has length %d, but the model data have %d rows.",
                cluster_var,
                length(cluster_values),
                nrow(modeldata)
            )
        }
        if (anyNA(cluster_values)) {
            stop_sprintf("Cluster variable \"%s\" contains missing values.", cluster_var)
        }
        if (length(unique(cluster_values)) < 2) {
            stop_sprintf("Cluster-robust unconditional variance requires at least two clusters.")
        }
    }

    list(type = type, cluster = cluster_values, cluster_var = cluster_var)
}


get_unconditional_auxdata <- function(mfx, n) {
    auxdata <- data.table::as.data.table(mfx@newdata)
    if ("rowid" %in% colnames(auxdata)) {
        auxdata <- auxdata[!duplicated(rowid)]
    } else if (nrow(auxdata) > n) {
        auxdata <- auxdata[seq_len(n)]
    }
    if (nrow(auxdata) != n) {
        auxdata <- data.table::as.data.table(mfx@modeldata)
    } else {
        # Issue #1803: `newdata` rows can come in any order, but auxiliary
        # columns (e.g., cluster labels) must follow the model-data rows.
        ids <- modeldata_row_index(
            auxdata,
            mfx@modeldata,
            overwritten = mfx@variable_names_datagrid,
            model = mfx@model)
        if (is.null(ids) || !setequal(ids, seq_len(n))) {
            stop_sprintf(paste0(
                "`vcovUnconditional(cluster = ~...)` could not align the rows of `newdata` ",
                "with the rows of the model data. Supply full rows of the model data."))
        }
        # a bare symbol in `i` is evaluated in the calling scope, so a user
        # column named `ids` cannot shadow it
        model_order <- order(ids)
        auxdata <- auxdata[model_order]
    }
    additional_data <- tryCatch(
        data.table::as.data.table(get_modeldata(mfx@model, additional_variables = TRUE)),
        error = function(e) NULL
    )
    if (!is.null(additional_data) && nrow(additional_data) == n) {
        additional_columns <- setdiff(colnames(additional_data), colnames(auxdata))
        if (length(additional_columns) > 0) {
            auxdata <- cbind(auxdata, additional_data[, additional_columns, with = FALSE])
        }
    }
    auxdata
}
