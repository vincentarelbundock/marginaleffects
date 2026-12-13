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

    # `glm_weightit` (and its `lm_weightit` alias, which shares the class) is
    # included because `WeightIt` supplies `estfun()` and `bread()` methods
    # that already fold the weight-estimation correction into the
    # outcome-coefficient scores, so `scores %*% bread` is a complete influence
    # function in the convention used by `get_unconditional_beta_dot()`. The
    # multi-equation siblings `multinom_weightit` and `ordinal_weightit` are
    # deliberately excluded: their grouped estimate tables index past the
    # length of the row IDs, which silently drops the empirical-distribution
    # term for every group after the first. `coxph_weightit` is rejected by the
    # survival guard above.
    if (isTRUE(primary_class %in% c("lm", "glm", "svyglm", "glm_weightit"))) {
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
        "`glm_weightit`, and selected `fixest` models"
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
    allow_mismatch = character(),
    trusted = character()) {

    source <- if (identical(plan$kind, "predictions")) {
        plan$predict_args$newdata
    } else {
        plan$predict_args$original
    }
    if (identical(plan$kind, "predictions") && !is.null(plan$keep)) {
        source <- source[plan$keep, , drop = FALSE]
    }

    msg <- paste0(
        "`vcov = \"unconditional\"` requires effects evaluated over ",
        "original model-data rows, a subset of original rows with valid ",
        "row IDs, or a full counterfactual grid that preserves `rowidcf`."
    )
    rowid <- resolve_unconditional_rowid(
        source,
        n,
        modeldata = modeldata,
        allow_mismatch = allow_mismatch,
        message = msg,
        trusted = trusted
    )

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

    datagrid_vars <- tryCatch(mfx@variable_names_datagrid, error = function(e) character())
    out <- unique(stats::na.omit(c(out, datagrid_vars)))
    # Issue #1803: focal variables only differ from the model data on
    # counterfactual grids (matched by `rowidcf`). Rows matched by `rowid`, or
    # by their values, must agree on them too.
    attr(out, "rowid_allow") <- unique(stats::na.omit(datagrid_vars))
    out
}


resolve_unconditional_rowid <- function(
    x,
    n,
    modeldata = NULL,
    allow_mismatch = character(),
    message = NULL,
    trusted = character()) {

    if (is.null(message)) {
        message <- "`vcov = \"unconditional\"` currently requires evaluation rows to map to the original model data."
    }
    out <- NULL

    ignored_cols <- c(
        "rowid",
        "rowidcf",
        "marginaleffects_wts_internal",
        "rowid_dedup"
    )
    rowid_allow <- attr(allow_mismatch, "rowid_allow")
    if (is.null(rowid_allow)) {
        rowid_allow <- allow_mismatch
    }
    # An untrusted counterfactual grid that lost the metadata naming its
    # overwritten columns (e.g., after selecting columns) cannot tell assigned
    # values from observed ones, so its rows cannot be matched reliably.
    if ("rowidcf" %in% colnames(x) && !"rowidcf" %in% trusted &&
        (length(rowid_allow) == 0 || "rowidcf_unknown" %in% trusted) &&
        !is.null(modeldata)) {
        stop_sprintf(message)
    }
    common <- common_rowid <- character()
    if (!is.null(modeldata)) {
        shared <- setdiff(intersect(colnames(x), colnames(modeldata)), ignored_cols)
        common <- setdiff(shared, allow_mismatch)
        common_rowid <- setdiff(shared, rowid_allow)
    }

    # in a counterfactual grid, `rowid` numbers the expanded rows, not the
    # original ones
    rowid_cols <- if ("rowidcf" %in% colnames(x)) "rowidcf" else intersect("rowid", colnames(x))
    # Exact equality: a relative tolerance treats distinct large values
    # (e.g., Unix timestamps seconds apart) as equal (issue #1803).
    matches_on <- function(candidate, keys) {
        all(vapply(keys, function(column) {
            same_unconditional_values(x[[column]], modeldata[[column]][candidate])
        }, logical(1)))
    }
    # Issue #1803: try the strongest evidence first. An empty key set matched
    # any ids vacuously, and a key set without the focal variables can match
    # generated ids 1:k by chance, so generated ids were accepted for rows
    # 23:32. Row ids must therefore agree on the focal variables too. When the
    # focal variables were overwritten (e.g., a counterfactual grid), rows are
    # matched by value on the other shared columns, and only if that match is
    # unique.
    # Row ids are trusted when they agree on every shared column except
    # datagrid variables (focal columns included). Counterfactual ids
    # (`rowidcf`) may instead disagree on focal columns, provided they agree
    # on the other columns and the focal values have counterfactual shape.
    # An empty key set validates nothing.
    try_rowid <- function() {
        for (rowid_col in rowid_cols) {
            candidate <- as.integer(x[[rowid_col]])
            if (anyNA(candidate) || !all(candidate %in% seq_len(n))) {
                next
            }
            if (identical(rowid_col, "rowidcf") &&
                length(allow_mismatch) == 0L &&
                !setequal(unique(candidate), seq_len(n))) {
                next
            }
            if (is.null(modeldata)) {
                return(candidate)
            }
            full <- setequal(unique(candidate), seq_len(n))
            # Generated ids (1:k) can agree with every shared column by
            # coincidence when units share predictor values, even with full
            # coverage of a reordered sample. They are used only when their
            # provenance is known, or when the shared columns cover every
            # model-data column (then any rows that tie are interchangeable);
            # otherwise rows are matched by value, uniquely, below.
            known <- rowid_col %in% trusted || if (identical(rowid_col, "rowid")) {
                complete(common_rowid, rowid_allow)
            } else {
                complete(common, allow_mismatch)
            }
            ok <- if (identical(rowid_col, "rowid")) {
                known && (length(common_rowid) == 0 || matches_on(candidate, common_rowid))
            } else {
                known && (
                    (length(common_rowid) > 0 && matches_on(candidate, common_rowid)) ||
                        (matches_on(candidate, common) &&
                            (length(common) > 0 || full) &&
                            focal_overwritten(candidate)))
            }
            if (ok) {
                return(candidate)
            }
        }
        NULL
    }
    # Focal columns may only differ from the matched model rows when the
    # source assigned counterfactual values, which gives every matched row
    # the same set of focal values (e.g., every level, or one reference
    # level). Synthetic or merely duplicated values (e.g., `x = 7:9`, or a
    # grid that repeats each original value) fail this check.
    focal <- setdiff(common_rowid, common)
    model_cols <- if (is.null(modeldata)) character() else setdiff(colnames(modeldata), ignored_cols)
    # Rows that agree on every model-data column are interchangeable. Rows
    # that agree on all but an overwritten column (e.g., a counterfactual
    # treatment) are not.
    complete <- function(keys, allowed = NULL) {
        length(keys) > 0 && all(model_cols %in% keys)
    }
    cf_shaped <- function(candidate, column) {
        sets <- lapply(split(x[[column]], candidate), function(v) sort(unique(as.character(v))))
        all(vapply(sets, identical, logical(1), sets[[1]]))
    }
    focal_overwritten <- function(candidate) {
        all(vapply(focal, function(column) {
            matches_on(candidate, column) || cf_shaped(candidate, column)
        }, logical(1)))
    }
    # In a counterfactual grid the focal values were assigned, not observed,
    # so they cannot be used to find the original rows.
    focal_assigned <- "rowidcf" %in% colnames(x) && length(focal) > 0 &&
        !anyNA(x[["rowidcf"]]) &&
        any(vapply(focal, function(column) {
            cf_shaped(x[["rowidcf"]], column)
        }, logical(1)))
    match_values <- function(keys, allowed) {
        if (is.null(modeldata)) {
            return(NULL)
        }
        match_unconditional_source_modeldata(
            x, modeldata, common = keys, complete = complete(keys),
            overwritten = as.character(allowed))
    }

    out <- try_rowid()
    if (is.null(out) && !focal_assigned) {
        out <- match_values(common_rowid, rowid_allow)
    }
    if (is.null(out)) {
        # last resort: a unique match on the non-focal columns, provided the
        # focal columns look counterfactual rather than synthetic
        out <- match_values(common, allow_mismatch)
        if (!is.null(out) && !focal_overwritten(out)) {
            out <- NULL
        }
    }

    if (is.null(out) || anyNA(out) || any(out < 1L) || any(out > n)) {
        stop_sprintf(message)
    }
    as.integer(out)
}


# Normalize a column for exact row matching: dates, date-times and durations
# by their underlying values in common units (their text form can hide
# differences, e.g., the hour repeated by daylight saving), other numbers as
# numbers, and everything else as text.
unconditional_key_values <- function(v) {
    if (inherits(v, "POSIXlt")) {
        v <- as.POSIXct(v)
    }
    if (inherits(v, "difftime")) {
        return(as.numeric(v, units = "secs"))
    }
    known <- is.null(oldClass(v)) || inherits(v, c("Date", "POSIXct", "factor"))
    if (known && !is.factor(v) && is.atomic(v) && typeof(v) %in% c("double", "integer", "logical")) {
        return(as.numeric(unclass(v)))
    }
    if (known) {
        return(as.character(v))
    }
    # Other classes (e.g., measurement units, 64-bit integers) compare as
    # text through their own methods, together with their attributes, so
    # that values in different units never match.
    attrs <- attributes(v)
    attrs <- attrs[setdiff(names(attrs), c("names", "dim", "dimnames"))]
    paste0(as.character(v), "\r", paste(deparse(attrs), collapse = ""))
}


same_unconditional_values <- function(a, b) {
    if (length(a) != length(b)) {
        return(FALSE)
    }
    a <- unconditional_key_values(a)
    b <- unconditional_key_values(b)
    if (!identical(typeof(a), typeof(b))) {
        a <- as.character(a)
        b <- as.character(b)
    }
    na <- is.na(a)
    identical(na, is.na(b)) && all(a[!na] == b[!na])
}


match_unconditional_source_modeldata <- function(source, modeldata, common, complete = FALSE, overwritten = character()) {
    source <- data.table::as.data.table(source)
    modeldata <- data.table::as.data.table(modeldata)
    if (length(common) == 0) {
        return(NULL)
    }

    normalize <- function(dt) {
        dt <- data.table::as.data.table(lapply(dt, unconditional_key_values))
        dt
    }
    model_keys <- normalize(modeldata[, common, with = FALSE])
    model_keys[, ".marginaleffects_unconditional_rowid" := seq_len(.N)]
    source_keys <- normalize(source[, common, with = FALSE])
    # a column stored as text on one side and as numbers on the other
    for (column in common) {
        if (!identical(typeof(model_keys[[column]]), typeof(source_keys[[column]]))) {
            data.table::set(model_keys, j = column, value = as.character(model_keys[[column]]))
            data.table::set(source_keys, j = column, value = as.character(source_keys[[column]]))
        }
    }
    if (isTRUE(complete)) {
        # Issue #1803: when the keys cover every model-data column, rows that
        # tie are exact duplicates, so any one-to-one assignment gives the
        # same influence. Assign the k-th copy to the k-th copy. Occurrences
        # are counted within rows that also agree on overwritten columns, so
        # that the stacked copies of a counterfactual grid map to the same
        # model row; other columns (e.g., weights) must not split duplicates.
        content <- unique(c(common, intersect(overwritten, colnames(source))))
        model_keys[, ".marginaleffects_occurrence" := data.table::rowidv(model_keys, cols = common)]
        source_content <- normalize(source[, content, with = FALSE])
        source_keys[, ".marginaleffects_occurrence" := data.table::rowidv(source_content, cols = content)]
        out <- model_keys[
            source_keys,
            on = c(common, ".marginaleffects_occurrence")][[".marginaleffects_unconditional_rowid"]]
        if (length(out) != nrow(source) || anyNA(out)) {
            return(NULL)
        }
        return(as.integer(out))
    }
    # Issue #1803: duplicates elsewhere in the model data do not matter; only
    # a requested row that matches several model rows is ambiguous.
    out <- model_keys[source_keys, on = common, allow.cartesian = TRUE][[".marginaleffects_unconditional_rowid"]]
    if (length(out) != nrow(source) || anyNA(out)) {
        return(NULL)
    }
    as.integer(out)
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
        datagrid_vars <- unique(stats::na.omit(mfx@variable_names_datagrid %||% character()))
        allow <- datagrid_vars
        attr(allow, "rowid_allow") <- datagrid_vars
        ids <- tryCatch(
            resolve_unconditional_rowid(
                auxdata,
                n = n,
                modeldata = data.table::as.data.table(mfx@modeldata),
                allow_mismatch = allow,
                trusted = tryCatch(mfx@id_provenance, error = function(e) character())),
            error = function(e) NULL)
        if (is.null(ids) || anyDuplicated(ids) || !setequal(ids, seq_len(n))) {
            stop_sprintf(paste0(
                "`vcovUnconditional(cluster = ~...)` could not align the rows of `newdata` ",
                "with the rows of the model data. Supply full rows of the model data, ",
                "or a valid `rowid` column."))
        }
        # a bare symbol in `i` is evaluated in the calling scope, so a user
        # column named `ids` cannot shadow the resolved ids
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
