# Aggregate path for averaged comparisons.
#
# The default path stacks one copy of `newdata` per contrast into a single
# pair of hi/lo data sets, predicts on the stack, records a replay plan over
# its rows, and then aggregates. For an averaged estimand the stack is an
# intermediate the answer never needs: each reported estimate is a function of
# the predictions of one contrast block, averaged within one `by` group.
#
# This path keeps the blocks apart. Each contrast block is `newdata` with one
# variable changed; its predictions, and on the delta-method path its model
# matrix, are computed once per distinct data set (the reference level of a
# factor, shared by every contrast against it, is evaluated once). The
# estimate of each (block, group) is the built-in comparison function applied
# to that group's predictions, and its Jacobian row is the exact gradient of
# that function folded into weighted column sums of the two model matrices,
# so no observation-level Jacobian is formed.
#
# The path is opt-in through `options(marginaleffects_aggregate = TRUE)`.
# `"check"` runs both paths and stops when they disagree; it is the parity
# harness. Any estimand outside the supported set returns a reason string and
# the caller uses the default path, so results never depend on the option.


aggregate_mode <- function() {
    mode <- getOption("marginaleffects_aggregate", default = FALSE)
    if (isTRUE(mode)) {
        return("on")
    }
    if (identical(mode, "check")) {
        return("check")
    }
    "off"
}


# Run an aggregate estimator with the xtx backend, and when xtx cannot build
# a side (a value it cannot replace, say), once more with the dense backend.
# A side whose xtx predictions do not reproduce the model's is different: the
# model's predict() is then not a function of each row and the training
# encoding alone (predict.svyglm() recomputes spline knots from the data it
# is given, say), so predictions on separate sides need not match those on
# the default path's stacked data, and the default path is used. `run` takes
# `allow_xtx`.
aggregate_with_retry <- function(run) {
    res <- run(TRUE)
    if (
        is.character(res) && startsWith(res, "xtx") &&
            !identical(res, "xtx prediction check") &&
            !identical(getOption("marginaleffects_aggregate_backend"), "xtx")
    ) {
        aggregate_log(sprintf("backend dense (%s)", res))
        res <- run(FALSE)
    }
    res
}


# Matrix columns (a poly() basis stored in the data, say): data.table splits
# them into one column each, and predictions then fail.
aggregate_has_matrix_columns <- function(newdata) {
    any(vapply(newdata, function(x) is.matrix(x) || is.data.frame(x), logical(1)))
}


# Rows on which predictions are checked: spread over `newdata`, at most 20,
# and at most half of the rows, so that predicting them alone is a different
# batch than predicting all rows.
aggregate_probe_rows <- function(n) {
    k <- max(1L, min(20L, n %/% 2L))
    unique(as.integer(round(seq(1, n, length.out = k))))
}


# Optional log of eligibility decisions, used by the parity harness to report
# coverage. `options(marginaleffects_aggregate_log = "<file>")`.
aggregate_log <- function(status) {
    path <- getOption("marginaleffects_aggregate_log", default = NULL)
    if (is.character(path) && length(path) == 1L) {
        cat(status, "\n", sep = "", file = path, append = TRUE)
    }
    invisible(NULL)
}


aggregate_reserved_by <- function(by) {
    any(grepl("^term$|^contrast|^group$|^estimate$|^marginaleffects", by))
}


# Split every contrasted variable into blocks: `newdata` with that variable
# set to its lo and hi values, plus the contrast label. The existing
# per-class builders supply the values and labels, so both paths agree on
# them by construction. Categorical shortcuts set one value for every row:
# their builder runs on a single row of `newdata` and each output row becomes
# one block. Everything else is already one block of `nrow(newdata)` rows.
aggregate_blocks <- function(mfx, variables, newdata, dots) {
    blocks <- list()
    n <- nrow(newdata)
    for (v in variables) {
        if (check_variable_class(mfx, v$name, "logical")) {
            fun <- get_comparisons_data_logical
        } else if (check_variable_class(mfx, v$name, "character")) {
            fun <- get_comparisons_data_character
        } else if (check_variable_class(mfx, v$name, "categorical")) {
            fun <- get_comparisons_data_factor
        } else if (
            check_variable_class(mfx, v$name, "numeric") ||
                check_variable_class(mfx, v$name, "integer")
        ) {
            fun <- get_comparisons_data_numeric
        } else {
            return(sprintf("variable class: %s", v$name))
        }

        categorical <- !identical(fun, get_comparisons_data_numeric) &&
            !identical(fun, get_comparisons_data_logical)
        rowwise <- isTRUE(checkmate::check_function(v$value)) ||
            isTRUE(checkmate::check_data_frame(v$value))
        one_row <- categorical && !rowwise

        modeldata <- mfx@modeldata
        if (is.null(modeldata) || nrow(modeldata) == 0) {
            modeldata <- newdata
        }
        args <- list(
            model = mfx@model,
            newdata = if (one_row) newdata[1L] else newdata,
            variable = v,
            cross = FALSE,
            first_cross = FALSE,
            modeldata = modeldata,
            mfx = mfx
        )
        args <- append(args, dots)
        tmp <- do_call(fun, args)
        lo <- comparisons_data_clean(tmp$lo)
        hi <- comparisons_data_clean(tmp$hi)

        if (one_row) {
            for (k in seq_len(nrow(lo))) {
                blocks[[length(blocks) + 1L]] <- list(
                    term = v$name,
                    contrast = tmp$lab[[k]],
                    variable = v,
                    lo = list(name = v$name, value = lo[[v$name]][k]),
                    hi = list(name = v$name, value = hi[[v$name]][k])
                )
            }
        } else {
            if (nrow(lo) != n || nrow(hi) != n) {
                return(sprintf("block size: %s", v$name))
            }
            labs <- unique(tmp$lab)
            if (length(labs) != 1L) {
                return(sprintf("block label: %s", v$name))
            }
            blocks[[length(blocks) + 1L]] <- list(
                term = v$name,
                contrast = labs,
                variable = v,
                lo = list(name = v$name, value = lo[[v$name]]),
                hi = list(name = v$name, value = hi[[v$name]])
            )
        }
    }
    blocks
}


# Key identifying the data set of one side of a block, so that identical data
# sets (the shared reference level) are evaluated once.
aggregate_side_key <- function(side) {
    vals <- aggregate_side_values(side)
    if (any(lengths(vals) != 1L)) {
        return(NULL)
    }
    parts <- vapply(vals, function(v) paste(class(v)[1], as.character(v), sep = "\r"), "")
    paste(c(side$name, parts), collapse = "\r")
}


# A side sets one variable (`name`, with `value` a single value or one per
# row) or several (`name` a vector, `value` a list of single values: one
# counterfactual combination of predictions). The values, as a list.
aggregate_side_values <- function(side) {
    if (length(side$name) == 1L) list(side$value) else as.list(side$value)
}


# `nd` with the variables of `side` set, recycling single values.
aggregate_side_set <- function(nd, side, rows = NULL) {
    vals <- aggregate_side_values(side)
    for (k in seq_along(side$name)) {
        v <- vals[[k]]
        if (length(v) == 1L) {
            v <- rep(v, nrow(nd))
        } else if (!is.null(rows)) {
            v <- v[rows]
        }
        data.table::set(nd, j = side$name[k], value = v)
    }
    nd
}


# Predictions, and on the delta-method path the aligned model matrix and
# inverse-link derivative, for `newdata` with one variable replaced.
aggregate_evaluate <- function(side, newdata, mfx, type, beta, spec, need_se, dots) {
    n <- nrow(newdata)
    nd <- aggregate_side_set(data.table::copy(newdata), side)
    nd <- comparisons_data_clean(nd)

    if (need_se) {
        nd <- add_model_matrix_attribute(mfx, nd)
    }

    args <- c(list(model = mfx@model, type = type, newdata = nd), dots)
    pred <- do_call(get_predict_error, args)
    if (!is.data.frame(pred) || nrow(pred) != n) {
        return("prediction rows")
    }
    if ("group" %in% colnames(pred)) {
        return("prediction groups")
    }
    if (!is.null(attr(pred, "posterior_draws"))) {
        return("posterior draws")
    }
    est <- pred[["estimate"]]
    if (!is.numeric(est) || anyNA(est)) {
        return("missing predictions")
    }
    # The predictions of a few rows alone must equal those of the same rows
    # among all others: otherwise predict() depends on the rows predicted
    # together (predict.svyglm() recomputes spline knots from them, say),
    # and predictions on separate sides need not match those on the default
    # path's stacked data.
    probe <- aggregate_probe_rows(n)
    nd_probe <- if (data.table::is.data.table(nd)) nd[probe] else nd[probe, , drop = FALSE]
    if (need_se) {
        nd_probe <- add_model_matrix_attribute(mfx, nd_probe)
    }
    args_probe <- c(list(model = mfx@model, type = type, newdata = nd_probe), dots)
    ref <- tryCatch(do_call(get_predict_error, args_probe), error = function(e) NULL)
    if (!is.data.frame(ref) || nrow(ref) != length(probe) ||
        !plan_replay_agrees(est[probe], ref[["estimate"]])) {
        return("prediction batch")
    }
    out <- list(pred = est, X = NULL, d = NULL)
    if (!need_se) {
        return(out)
    }

    X <- attr(nd, "marginaleffects_model_matrix")
    if (
        !isTRUE(checkmate::check_matrix(X, mode = "numeric")) ||
            nrow(X) != n || ncol(X) != length(beta) ||
            !setequal(colnames(X), names(beta)) ||
            !matrix_all_finite(X)
    ) {
        return("model matrix")
    }
    aligned <- identical(colnames(X), names(beta))
    if (!aligned) {
        X <- X[, names(beta), drop = FALSE]
    }

    # When the predictions were computed from this very matrix, their linear
    # predictor is reused, as jacobian_analytic_scale() does on the default
    # path. Otherwise it is recomputed and the predictions must agree with it:
    # the derivative is only valid if these are the predictions reported.
    eta <- attr(pred, "marginaleffects_linear_predictor")
    reuse <- aligned &&
        isTRUE(attr(pred, "marginaleffects_model_matrix_used")) &&
        is.numeric(eta) && length(eta) == n
    if (!reuse) {
        eta <- drop(X %*% beta)
    }
    if (isTRUE(spec$response_scale)) {
        d <- as.vector(spec$family$mu.eta(eta))
        if (!reuse && !plan_replay_agrees(spec$family$linkinv(eta), est)) {
            return("prediction replay")
        }
    } else {
        d <- NULL
        if (!reuse && !plan_replay_agrees(eta, est)) {
            return("prediction replay")
        }
    }
    out$X <- X
    out$d <- d
    out
}


# Optional xtx backend. xtx keeps a design in structured form: the variables
# of the model frame, not the n x p matrix. `design_replace()` sets one
# variable to new values while sharing the rest, and a variable set to one
# value in every row (a factor level, a numeric value) is folded into the
# products, so the design of a counterfactual data set costs almost nothing
# and no model matrix is ever formed. The products the aggregate path needs
# are the linear predictor (`D %*% beta`) and weighted column sums, plain or
# within the `by` groups (`crossprod(D, w)`, `design_group_sums()`).
#
# `options(marginaleffects_aggregate_backend = )`: "auto" (default: xtx when
# installed and the model is eligible), "xtx", or "dense".
aggregate_xtx_fun <- function(name) getExportedValue("xtx", name)


aggregate_xtx_available <- function() {
    requireNamespace("xtx", quietly = TRUE) &&
        "design_replace" %in% getNamespaceExports("xtx")
}


# Returns a backend list on success, or a reason string.
aggregate_xtx_setup <- function(mfx, newdata, beta, spec, type, dots) {
    backend <- getOption("marginaleffects_aggregate_backend", default = "auto")
    if (identical(backend, "dense")) {
        return("backend dense")
    }
    model <- mfx@model
    if (!aggregate_xtx_available()) {
        return("xtx not installed")
    }
    # Any class with an analytic Jacobian spec whose design xtx can build
    # (xtx::design_parts(): lm and glm and the classes that inherit from
    # them, ivreg, and others). Whether the design reproduces the model's own
    # predictions is checked on every side (aggregate_evaluate_xtx()), so a
    # class whose predict() does something else falls back to dense.
    if (is.null(spec) || is.null(beta)) {
        return("xtx jacobian spec")
    }
    parts <- tryCatch(aggregate_xtx_fun("design_parts")(model), error = function(e) NULL)
    if (!is.list(parts) || !inherits(parts$terms, "terms") || isTRUE(parts$drop_intercept)) {
        return("xtx design parts")
    }
    tt <- parts$terms
    vars <- as.list(attr(tt, "variables"))[-1L]
    pv <- attr(tt, "predvars")
    pv <- if (is.null(pv)) vars else as.list(pv)[-1L]
    if (length(pv) != length(vars)) {
        return("xtx predvars")
    }
    resp <- attr(tt, "response")
    if (isTRUE(resp > 0)) {
        vars <- vars[-resp]
        pv <- pv[-resp]
    }
    frame_names <- vapply(vars, function(x) paste(deparse(x, width.cutoff = 500L), collapse = " "), "")

    n <- nrow(newdata)
    probe <- aggregate_probe_rows(n)
    design_matrix <- aggregate_xtx_fun("design_matrix")
    D0 <- aggregate_xtx_training_design(model, newdata, frame_names, pv, environment(tt), probe)
    aggregate_log(if (is.null(D0)) "xtx design: newdata" else "xtx design: training frame")
    if (is.null(D0)) {
        D0 <- tryCatch(
            design_matrix(model, newdata = as.data.frame(newdata)),
            error = function(e) NULL
        )
    }
    if (is.null(D0) || nrow(D0) != nrow(newdata)) {
        return("xtx design")
    }
    if (!all(names(beta) %in% colnames(D0))) {
        return("xtx columns")
    }
    # Coefficients over the columns of the design: aliased columns, which the
    # fit drops, contribute nothing to the predictions.
    b_full <- stats::setNames(numeric(ncol(D0)), colnames(D0))
    b_full[names(beta)] <- beta
    dvars <- D0[["vars"]]
    if (!is.list(dvars) || !all(frame_names %in% names(dvars))) {
        return("xtx frame variables")
    }

    # `probe`: rows on which every side's predictions are checked against the
    # model's own predict method; they validate the mapping from data to the
    # frame variables (transformations, levels) at negligible cost.

    list(
        model = model,
        D0 = D0,
        b_full = b_full,
        beta_names = names(beta),
        frame_names = frame_names,
        predvars = pv,
        dvars = dvars,
        env = environment(tt),
        spec = spec,
        type = type,
        dots = dots,
        probe = probe
    )
}


# The design of the training rows, from the model frame the fit stores
# (xtx::design_matrix(fit)), when `newdata` holds those rows: transformations
# such as a spline basis are then not evaluated again. NULL otherwise. The
# rows must match the frame: every variable that the frame keeps as it is is
# compared exactly on all rows, and every transformed variable on the probe
# rows, to a relative 1e-12.
aggregate_xtx_training_design <- function(model, newdata, frame_names, predvars, env, probe) {
    if (!"output" %in% names(formals(aggregate_xtx_fun("design_matrix")))) {
        return(NULL)
    }
    frame <- if (is.list(model)) model[["model"]] else NULL
    if (!is.data.frame(frame) || nrow(frame) != nrow(newdata) ||
        !all(frame_names %in% names(frame))) {
        return(NULL)
    }
    same <- function(a, b, tolerance = 0) {
        if (is.factor(a) || is.character(a) || is.logical(a) ||
            is.factor(b) || is.character(b) || is.logical(b)) {
            return(identical(as.character(a), as.character(b)))
        }
        if (!is.numeric(a) || !is.numeric(b)) {
            return(FALSE)
        }
        a <- unclass(a)
        b <- unclass(b)
        attributes(a) <- attributes(b) <- NULL
        if (tolerance == 0) {
            return(identical(a, b))
        }
        length(a) == length(b) && all(is.finite(a)) && all(is.finite(b)) &&
            max(abs(a - b)) <= tolerance * max(1, abs(b))
    }
    probe_rows <- function(x) if (is.matrix(x)) x[probe, , drop = FALSE] else x[probe]
    for (i in seq_along(frame_names)) {
        nm <- frame_names[i]
        expr <- predvars[[i]]
        if (is.symbol(expr)) {
            col <- as.character(expr)
            if (!col %in% colnames(newdata) || !same(newdata[[col]], frame[[nm]])) {
                return(NULL)
            }
        } else {
            val <- tryCatch(eval(expr, newdata[probe], env), error = function(e) NULL)
            # (a transformation evaluated by predict() can differ from the one
            # the fit computed in the last bits: poly(), say)
            if (is.null(val) || !same(val, probe_rows(frame[[nm]]), tolerance = 1e-12)) {
                return(NULL)
            }
        }
    }
    tryCatch(aggregate_xtx_fun("design_matrix")(model), error = function(e) NULL)
}


# The values of the frame variables that depend on `side$name`, computed as
# model.frame() would from the predvars, for xtx's design_replace().
aggregate_xtx_values <- function(xb, side, nd_full) {
    out <- list()
    vals <- stats::setNames(aggregate_side_values(side), side$name)
    single <- all(lengths(vals) == 1L)
    for (i in seq_along(xb$predvars)) {
        expr <- xb$predvars[[i]]
        av <- all.vars(expr)
        if (!any(side$name %in% av)) {
            next
        }
        nm <- xb$frame_names[i]
        if (single && all(av %in% side$name)) {
            env <- vals[av]
        } else {
            env <- nd_full()
        }
        val <- tryCatch(eval(expr, env, xb$env), error = function(e) NULL)
        if (is.null(val)) {
            return(sprintf("xtx value: %s", nm))
        }
        old <- xb$dvars[[nm]]
        if (is.factor(old)) {
            val <- factor(as.character(val), levels = levels(old))
            class(val) <- class(old)
            if (anyNA(val)) {
                return(sprintf("xtx level: %s", nm))
            }
        } else if (is.numeric(val) || is.logical(val)) {
            if (is.matrix(val)) {
                storage.mode(val) <- "double"
            } else {
                val <- as.double(val)
            }
            if (!all(is.finite(val))) {
                return(sprintf("xtx value: %s", nm))
            }
        } else {
            return(sprintf("xtx value class: %s", nm))
        }
        out[[nm]] <- val
    }
    out
}


aggregate_evaluate_xtx <- function(side, newdata, xb, need_se) {
    n <- nrow(newdata)
    one_value <- all(lengths(aggregate_side_values(side)) == 1L)
    # `newdata` with the variables replaced, on some rows or all of them. The
    # full copy is only made when a frame variable needs it (a value per row,
    # or a transformation of several variables).
    side_data <- function(rows = NULL) {
        nd <- if (is.null(rows)) data.table::copy(newdata) else newdata[rows]
        comparisons_data_clean(aggregate_side_set(nd, side, rows))
    }
    full <- NULL
    nd_full <- function() {
        if (is.null(full)) {
            full <<- side_data()
        }
        full
    }
    nd_probe <- side_data(xb$probe)
    if (one_value && length(side$name) > 0) {
        cleaned <- lapply(side$name, function(nm) nd_probe[[nm]][1L])
        side$value <- if (length(side$name) == 1L) cleaned[[1L]] else cleaned
    }

    values <- aggregate_xtx_values(xb, side, nd_full)
    if (is.character(values)) {
        return(values)
    }
    D <- if (length(values) == 0) {
        xb$D0
    } else {
        tryCatch(aggregate_xtx_fun("design_replace")(xb$D0, values), error = function(e) NULL)
    }
    if (is.null(D)) {
        return("xtx replace")
    }
    eta <- drop(D %*% xb$b_full)
    if (length(eta) != n || anyNA(eta)) {
        return("xtx linear predictor")
    }
    if (isTRUE(xb$spec$response_scale)) {
        pred <- as.vector(xb$spec$family$linkinv(eta))
        d <- if (need_se) as.vector(xb$spec$family$mu.eta(eta)) else NULL
    } else {
        pred <- eta
        d <- NULL
    }
    if (!all(is.finite(pred))) {
        return("xtx missing predictions")
    }

    # The reported predictions must be the model's own.
    idx <- xb$probe
    args <- c(list(model = xb$model, type = xb$type, newdata = nd_probe), xb$dots)
    ref <- tryCatch(do_call(get_predict_error, args), error = function(e) NULL)
    if (!is.data.frame(ref) || nrow(ref) != length(idx) || "group" %in% colnames(ref) ||
        !plan_replay_agrees(pred[idx], ref[["estimate"]])) {
        return("xtx prediction check")
    }
    list(pred = pred, X = if (need_se) D else NULL, d = d)
}


# One side's contribution to the Jacobian rows of a block: the column sums of
# the model matrix weighted by `w`, overall (1 x p) or within each `by` group
# (G x p), over the coefficients `beta_names`.
aggregate_side_jacobian <- function(X, w, group_id, n_groups, G, beta_names) {
    if (inherits(X, "xtx_matrix")) {
        if (n_groups == 1L) {
            J <- t(crossprod(X, w))
        } else {
            codes <- structure(list(codes = group_id, G = n_groups), class = "xtx_codes")
            J <- aggregate_xtx_fun("design_group_sums")(X, list(codes), w = w)[[1L]]$S
        }
        colnames(J) <- colnames(X)
        return(J[, beta_names, drop = FALSE])
    }
    if (is.null(G)) {
        crossprod(w, X)
    } else {
        as.matrix(Matrix::crossprod(G * w, X))
    }
}


# What the delta method needs on the aggregate path: the coefficients and the
# inverse link of the predictions. A reason string when it cannot be used.
aggregate_se_setup <- function(mfx, type) {
    model <- mfx@model
    if (!isTRUE(checkmate::check_matrix(mfx@vcov_model))) {
        return(list(need_se = FALSE, beta = NULL, spec = NULL))
    }
    if (!is.null(settings_get("jacobian_function"))) {
        return("custom jacobian")
    }
    if (!isTRUE(getOption("marginaleffects_analytic_jacobian", default = TRUE))) {
        return("analytic jacobian disabled")
    }
    if (model_has_effective_offset(model)) {
        return("offset")
    }
    spec <- get_prediction_jacobian_spec(model, type = type)
    if (is.null(spec)) {
        return("jacobian spec")
    }
    if (
        isTRUE(spec$response_scale) &&
            (!is.list(spec$family) || !is.function(spec$family$linkinv) ||
                !is.function(spec$family$mu.eta))
    ) {
        return("family")
    }
    beta <- get_coef(model)
    if (
        !is.numeric(beta) || !all(is.finite(beta)) || is.null(names(beta)) ||
            anyDuplicated(names(beta)) > 0L
    ) {
        return("coefficients")
    }
    list(need_se = TRUE, beta = beta, spec = spec)
}


# Returns a list(cmp, mfx) on success, or a single string giving the reason
# the estimand is not eligible.
comparisons_aggregate <- function(
    mfx,
    variables,
    by,
    cross,
    hypothesis,
    unconditional,
    inferences_method,
    dots,
    allow_xtx = TRUE) {
    model <- mfx@model
    type <- mfx@type

    if (!identical(mfx@calling_function, "comparisons")) {
        return("calling function")
    }
    if (isTRUE(cross)) {
        return("cross")
    }
    if (!is.null(hypothesis)) {
        return("hypothesis")
    }
    if (isTRUE(unconditional)) {
        return("unconditional vcov")
    }
    if (!is.null(inferences_method)) {
        return("inferences")
    }
    if (settings_equal("marginaleffects_capture_simulation_replay", TRUE)) {
        return("simulation replay")
    }
    if (inherits(model, c("brmsfit", "bart", "stanreg", "mira", "amest"))) {
        return("model class")
    }
    if (isTRUE(by)) {
        by_cols <- character(0)
    } else if (
        isTRUE(checkmate::check_character(by, min.len = 1, any.missing = FALSE)) &&
            all(by %in% colnames(mfx@newdata)) &&
            !aggregate_reserved_by(by)
    ) {
        by_cols <- unique(by)
    } else {
        return("by")
    }
    if (length(variables) == 0) {
        return("no variables")
    }

    # Every comparison must be a built-in whose value depends on the hi and lo
    # predictions only (and on the weights and step size).
    for (v in variables) {
        key <- v$fun_key
        fun <- v[["function"]]
        if (
            !is.character(key) || length(key) != 1L || is.na(key) ||
                !key %in% names(comparison_function_dict) ||
                !grepl("avg", key, fixed = TRUE)
        ) {
            return(sprintf("comparison: %s", toString(key)))
        }
        if (any(c("x", "y", "newdata") %in% names(formals(fun)))) {
            return(sprintf("comparison: %s", key))
        }
    }

    if (aggregate_has_matrix_columns(mfx@newdata)) {
        return("matrix column")
    }
    newdata <- data.table::as.data.table(mfx@newdata)
    n <- nrow(newdata)
    if (n == 0) {
        return("empty newdata")
    }

    vcov_model <- mfx@vcov_model
    se_setup <- aggregate_se_setup(mfx, type)
    if (is.character(se_setup)) {
        return(se_setup)
    }
    need_se <- se_setup$need_se
    beta <- se_setup$beta
    spec <- se_setup$spec

    blocks <- aggregate_blocks(mfx, variables, newdata, dots)
    if (is.character(blocks)) {
        return(blocks)
    }
    # One estimate on one row: the default path does not aggregate it and
    # keeps its unit-level columns.
    if (n * length(blocks) <= 1L) {
        return("single row")
    }

    xb <- if (!need_se) {
        "xtx no vcov"
    } else if (!allow_xtx) {
        "xtx retry"
    } else {
        aggregate_xtx_setup(mfx, newdata, beta, spec, type, dots)
    }
    if (is.character(xb)) {
        if (identical(getOption("marginaleffects_aggregate_backend"), "xtx")) {
            return(xb)
        }
        aggregate_log(sprintf("backend dense (%s)", xb))
        xb <- NULL
    } else {
        aggregate_log("backend xtx")
    }

    weighted <- "marginaleffects_wts_internal" %in% colnames(newdata)
    w_all <- if (weighted) newdata[["marginaleffects_wts_internal"]] else NULL

    # Groups of rows: one per distinct combination of the `by` columns, in
    # order of first appearance.
    if (length(by_cols) == 0) {
        group_id <- rep.int(1L, n)
        group_values <- NULL
    } else {
        g <- newdata[, ..by_cols]
        g[, ".marginaleffects_group" := .GRP, by = by_cols]
        group_id <- g[[".marginaleffects_group"]]
        group_values <- unique(g, by = ".marginaleffects_group")[, ..by_cols]
    }
    n_groups <- max(group_id)
    rows_by_group <- if (n_groups == 1L) {
        list(seq_len(n))
    } else {
        split(seq_len(n), factor(group_id, levels = seq_len(n_groups)))
    }
    G <- NULL
    if (need_se && n_groups > 1L && is.null(xb)) {
        G <- Matrix::sparseMatrix(
            i = seq_len(n),
            j = group_id,
            x = 1,
            dims = c(n, n_groups)
        )
    }

    cache <- new.env(parent = emptyenv())
    evaluate <- function(side) {
        key <- aggregate_side_key(side)
        if (!is.null(key) && exists(key, envir = cache, inherits = FALSE)) {
            return(get(key, envir = cache, inherits = FALSE))
        }
        res <- if (is.null(xb)) {
            aggregate_evaluate(side, newdata, mfx, type, beta, spec, need_se, dots)
        } else {
            aggregate_evaluate_xtx(side, newdata, xb, need_se)
        }
        if (!is.null(key) && !is.character(res)) {
            assign(key, res, envir = cache)
        }
        res
    }

    # Mean form of the Jacobian. For the averaged comparisons the gradient with
    # respect to the predictions of one side is, within each group, a scalar
    # times the weights (1/n, or w/sum(w), times a function of the group's
    # means). The side's contribution is then that scalar times the weighted
    # column sums of its model matrix, sum(d * w * X), which depend on the side
    # only: they are computed once per side and reused by every block that
    # shares it (the reference level of a factor). Any other gradient takes
    # the general weighted sum.
    base <- w_all
    first_rows <- vapply(rows_by_group, function(r) r[1L], integer(1))
    side_sums <- new.env(parent = emptyenv())
    mean_form_keys <- c(
        "differenceavg", "differenceavgwts", "ratioavg", "ratioavgwts",
        "liftavg", "liftavgwts", "lnratioavg", "lnratioavgwts",
        "lnoravg", "lnoravgwts", "dydxavg", "dydxavgwts"
    )
    # comparison_gradient_exact() returns, for these keys, a scalar per group
    # times a = w / sum(w) (or 1 / n) within the group; for dydx only when the
    # step is a single number.
    mean_form <- function(v) {
        v$fun_key %in% mean_form_keys &&
            (!startsWith(v$fun_key, "dydx") || length(v$eps) == 1L)
    }
    side_jacobian <- function(side, ev, grad, scalar) {
        b_first <- if (is.null(base)) 1 else base[first_rows]
        cg <- grad[first_rows] / b_first
        if (scalar && all(is.finite(cg))) {
            key <- aggregate_side_key(side)
            S <- if (is.null(key)) NULL else side_sums[[key]]
            if (is.null(S)) {
                wv <- ev$d %||% rep(1, n)
                if (!is.null(base)) {
                    wv <- wv * base
                }
                S <- aggregate_side_jacobian(ev$X, wv, group_id, n_groups, G, names(beta))
                if (!is.null(key)) {
                    assign(key, S, envir = side_sums)
                }
            }
            return(cg * S)
        }
        w <- if (is.null(ev$d)) grad else grad * ev$d
        aggregate_side_jacobian(ev$X, w, group_id, n_groups, G, names(beta))
    }

    est_list <- vector("list", length(blocks))
    jac_list <- vector("list", length(blocks))
    wts_list <- vector("list", length(blocks))
    for (b in seq_along(blocks)) {
        block <- blocks[[b]]
        ev_hi <- evaluate(block$hi)
        if (is.character(ev_hi)) {
            return(ev_hi)
        }
        ev_lo <- evaluate(block$lo)
        if (is.character(ev_lo)) {
            return(ev_lo)
        }
        v <- block$variable
        fun <- v[["function"]]
        key <- v$fun_key
        fun_formals <- names(formals(fun))

        est <- numeric(n_groups)
        grad_hi <- if (need_se && n_groups > 1L) numeric(n) else NULL
        grad_lo <- if (need_se && n_groups > 1L) numeric(n) else NULL
        wsum <- numeric(n_groups)
        # With a single group, the full vectors are used as they are: indexing
        # them by 1:n would copy every one of them.
        single <- n_groups == 1L
        take <- function(x, idx) if (single) x else x[idx]
        for (j in seq_len(n_groups)) {
            idx <- rows_by_group[[j]]
            hi_j <- take(ev_hi$pred, idx)
            lo_j <- take(ev_lo$pred, idx)
            args <- list(eps = v$eps, w = if (weighted) take(w_all, idx) else NULL)
            args <- args[names(args) %in% fun_formals]
            call_args <- c(list(hi = hi_j, lo = lo_j), args)
            con <- tryCatch(do_call(fun, call_args), error = function(e) NULL)
            if (!is.numeric(con) || length(con) != 1L || is.na(con)) {
                return("comparison value")
            }
            est[j] <- con
            if (weighted) {
                wsum[j] <- sum(args[["w"]] %||% take(w_all, idx))
            }
            if (need_se) {
                grad <- comparison_gradient_exact(
                    fun_key = key,
                    hi = hi_j,
                    lo = lo_j,
                    args = args
                )
                if (
                    is.null(grad) ||
                        !stage_probe_finite(grad$hi) || !stage_probe_finite(grad$lo) ||
                        length(grad$hi) != length(idx) || length(grad$lo) != length(idx)
                ) {
                    return("comparison gradient")
                }
                if (single) {
                    grad_hi <- grad$hi
                    grad_lo <- grad$lo
                } else {
                    grad_hi[idx] <- grad$hi
                    grad_lo[idx] <- grad$lo
                }
            }
        }
        est_list[[b]] <- est
        wts_list[[b]] <- wsum

        if (need_se) {
            scalar <- mean_form(v)
            jac_list[[b]] <- side_jacobian(block$hi, ev_hi, grad_hi, scalar) +
                side_jacobian(block$lo, ev_lo, grad_lo, scalar)
        }
    }

    # One row per (block, group), in the shape the default path's comparison
    # stage produces, then ordered and labelled by the same code.
    # (rows of the group table replicated, not rbindlist(), which drops
    # classes such as "labelled" from factors)
    out <- data.table::data.table(
        term = rep(vapply(blocks, function(x) x$term, ""), each = n_groups),
        contrast = rep(unlist(lapply(blocks, function(x) x$contrast)), each = n_groups)
    )
    if (!is.null(group_values)) {
        out <- cbind(out, group_values[rep(seq_len(n_groups), times = length(blocks))])
    }
    out[, ".marginaleffects_agg_id" := seq_len(.N)]
    if (weighted) {
        out[, marginaleffects_wts_internal := unlist(wts_list, use.names = FALSE)]
    }
    estimate <- unlist(est_list, use.names = FALSE)

    by_s <- sanitize_by(
        mfx,
        by,
        out = out,
        implicit = c("term", "contrast"),
        implicit_first = FALSE,
        prune = FALSE
    )

    auto_mean_fun_sub <- any(grepl("^mean\\(", unique(out$contrast)))
    if (auto_mean_fun_sub) {
        # The default path skips the aggregation stage here and keeps the
        # order of its comparison groups.
        keys <- unique(c("term", "contrast", by_cols))
        out[, estimate := estimate]
        data.table::setorderv(out, keys)
        ord <- out[[".marginaleffects_agg_id"]]
        keep <- unique(c(keys, "estimate", intersect("marginaleffects_wts_internal", colnames(out))))
        out <- out[, ..keep]
    } else {
        out[, estimate := estimate]
        out[, "rowid" := .marginaleffects_agg_id]
        agg <- record_plan_aggregation(out, newdata = newdata, by = by_s, verbose = FALSE)
        if (is.null(agg$agg) && nrow(out) > 1) {
            return("aggregation")
        }
        ord <- if (is.null(agg$agg)) {
            1L
        } else {
            src <- integer(agg$agg$n)
            for (blk in agg$agg$blocks) {
                if (nrow(blk$idx) != 1L) {
                    return("aggregation shape")
                }
                src[blk$cols] <- blk$idx[1, ]
            }
            src
        }
        out <- agg$out
        drop <- intersect(c("rowid", ".marginaleffects_agg_id"), colnames(out))
        if (length(drop) > 0) {
            out[, (drop) := NULL]
        }
        if (!isTRUE(all.equal(out[["estimate"]], estimate[ord], tolerance = 0))) {
            return("aggregation order")
        }
    }

    if (need_se) {
        J <- do.call(rbind, jac_list)[ord, , drop = FALSE]
        return(aggregate_attach_se(out, mfx, J, beta, dots))
    }

    list(cmp = out, mfx = mfx)
}


# Standard errors from the Jacobian rows of the aggregated estimates.
aggregate_attach_se <- function(out, mfx, J, beta, dots) {
    if (!matrix_all_finite(J)) {
        return("jacobian")
    }
    attributes(J) <- list(dim = dim(J), dimnames = list(NULL, names(beta)))
    extra <- dots[setdiff(names(dots), c("", names(formals(get_delta_jacobian))))]
    se <- tryCatch(
        do_call(std_error_from_jacobian, c(list(J, mfx@vcov_model, mfx@model), extra)),
        error = function(e) NULL
    )
    if (is.null(se) || length(se$std.error) != nrow(out)) {
        return("std.error")
    }
    mfx@jacobian <- se$jacobian
    mfx@jacobian_method <- "analytic"
    out[["std.error"]] <- as.vector(se$std.error)
    list(cmp = out, mfx = mfx)
}


# Groups of the rows of `newdata` by the columns `by_cols`, numbered in order
# of first appearance.
aggregate_groups <- function(newdata, by_cols) {
    n <- nrow(newdata)
    if (length(by_cols) == 0) {
        return(list(id = rep.int(1L, n), values = NULL, n = 1L, rows = list(seq_len(n))))
    }
    g <- newdata[, ..by_cols]
    g[, ".marginaleffects_group" := .GRP, by = by_cols]
    id <- g[[".marginaleffects_group"]]
    values <- unique(g, by = ".marginaleffects_group")[, ..by_cols]
    n_groups <- max(id)
    list(
        id = id,
        values = values,
        n = n_groups,
        rows = split(seq_len(n), factor(id, levels = seq_len(n_groups)))
    )
}


# Aggregate path for averaged counterfactual predictions:
# avg_predictions(variables = ) and predictions(by = ). The default path
# replicates `newdata` once per combination of the counterfactual values and
# averages the predictions within `by` groups. Here each combination is one
# side (`newdata` with those variables set), evaluated once; its predictions
# and Jacobian are summed within the groups of the other `by` columns (the
# cells), and the cells go through the default path's aggregation stage,
# weighted by their sizes (or weights), which returns the same rows in the
# same order. Returns list(cmp, mfx), or a reason string.
predictions_aggregate <- function(
    mfx,
    variables,
    by,
    hypothesis,
    unconditional,
    inferences_method,
    vcov,
    type,
    df,
    dots,
    allow_xtx = TRUE) {
    model <- mfx@model
    if (!identical(mfx@calling_function, "predictions")) {
        return("calling function")
    }
    if (!is.null(hypothesis)) {
        return("hypothesis")
    }
    if (isTRUE(unconditional)) {
        return("unconditional vcov")
    }
    if (!is.null(inferences_method)) {
        return("inferences")
    }
    if (settings_equal("marginaleffects_capture_simulation_replay", TRUE)) {
        return("simulation replay")
    }
    if (inherits(model, c("brmsfit", "bart", "stanreg", "mira", "amest"))) {
        return("model class")
    }
    if (!(isTRUE(checkmate::check_number(df)) || identical(df, "residual"))) {
        return("df")
    }
    if (isTRUE(checkmate::check_choice(vcov, c("satterthwaite", "kenward-roger")))) {
        return("vcov df")
    }
    if (aggregate_has_matrix_columns(mfx@newdata)) {
        return("matrix column")
    }
    newdata <- data.table::as.data.table(mfx@newdata)
    n <- nrow(newdata)
    if (n == 0) {
        return("empty newdata")
    }

    # The counterfactual combinations, from the same values and the same grid
    # builder as the default path, on one row.
    var_names <- character(0)
    by_allowed <- colnames(newdata)
    sides <- list(list(name = character(0), value = list()))
    if (!is.null(variables)) {
        mfx_v <- tryCatch(add_variables(variables = variables, mfx = mfx), error = function(e) NULL)
        if (is.null(mfx_v)) {
            return("variables")
        }
        var_names <- vapply(mfx_v@variables, function(v) v$name, "")
        args <- list(
            model = model,
            newdata = newdata[1L],
            grid_type = "counterfactual",
            marginaleffects_internal = mfx_v
        )
        for (v in mfx_v@variables) {
            args[[v$name]] <- v$value
        }
        grid <- tryCatch(do.call("datagrid", args), error = function(e) NULL)
        if (!is.data.frame(grid) || nrow(grid) == 0 || !all(var_names %in% colnames(grid))) {
            return("counterfactual grid")
        }
        sides <- lapply(seq_len(nrow(grid)), function(k) {
            vals <- lapply(var_names, function(nm) grid[[nm]][k])
            list(name = var_names, value = if (length(vals) == 1L) vals[[1L]] else vals)
        })
        mfx <- mfx_v
        # the default path's grid keeps only some columns of `newdata`: `by`
        # may only name those
        by_allowed <- colnames(grid)
    }

    if (n * length(sides) <= 1L) {
        return("single row")
    }
    if (isTRUE(by)) {
        by_cols <- character(0)
    } else if (
        isTRUE(checkmate::check_character(by, min.len = 1, any.missing = FALSE)) &&
            all(by %in% intersect(by_allowed, c(colnames(newdata), var_names))) &&
            !aggregate_reserved_by(by)
    ) {
        by_cols <- unique(by)
    } else {
        return("by")
    }
    var_by <- intersect(by_cols, var_names)
    groups <- aggregate_groups(newdata, setdiff(by_cols, var_names))
    group_id <- groups$id
    n_groups <- groups$n

    weighted <- "marginaleffects_wts_internal" %in% colnames(newdata)
    w_all <- if (weighted) newdata[["marginaleffects_wts_internal"]] else NULL
    sum_groups <- function(x) {
        if (n_groups == 1L) sum(x) else as.vector(rowsum(x, group_id, reorder = TRUE))
    }
    cell_w <- if (weighted) sum_groups(w_all) else tabulate(group_id, n_groups)
    if (any(!is.finite(cell_w)) || any(cell_w == 0)) {
        return("cell weights")
    }

    if (!isFALSE(vcov)) {
        mfx@vcov_type <- get_vcov_label(vcov)
        mfx@vcov_model <- do_call(get_vcov, c(list(mfx@model, vcov = vcov, type = type), dots))
    }
    se_setup <- aggregate_se_setup(mfx, type)
    if (is.character(se_setup)) {
        return(se_setup)
    }
    need_se <- se_setup$need_se
    beta <- se_setup$beta
    spec <- se_setup$spec

    xb <- if (!need_se) {
        "xtx no vcov"
    } else if (!allow_xtx) {
        "xtx retry"
    } else {
        aggregate_xtx_setup(mfx, newdata, beta, spec, type, dots)
    }
    if (is.character(xb)) {
        if (identical(getOption("marginaleffects_aggregate_backend"), "xtx")) {
            return(xb)
        }
        aggregate_log(sprintf("backend dense (%s)", xb))
        xb <- NULL
    } else {
        aggregate_log("backend xtx")
    }
    G <- NULL
    if (need_se && n_groups > 1L && is.null(xb)) {
        G <- Matrix::sparseMatrix(i = seq_len(n), j = group_id, x = 1, dims = c(n, n_groups))
    }

    est_cells <- vector("list", length(sides))
    jac_cells <- vector("list", length(sides))
    for (k in seq_along(sides)) {
        side <- sides[[k]]
        ev <- if (is.null(xb)) {
            aggregate_evaluate(side, newdata, mfx, type, beta, spec, need_se, dots)
        } else {
            aggregate_evaluate_xtx(side, newdata, xb, need_se)
        }
        if (is.character(ev)) {
            return(ev)
        }
        est_cells[[k]] <- sum_groups(if (weighted) ev$pred * w_all else ev$pred) / cell_w
        if (need_se) {
            wv <- ev$d %||% rep(1, n)
            if (weighted) {
                wv <- wv * w_all
            }
            jac_cells[[k]] <- aggregate_side_jacobian(ev$X, wv, group_id, n_groups, G, names(beta)) / cell_w
        }
    }
    # One row per (side, group). Columns come from replicated rows of the
    # grid and of the group table, which keep their classes (rbindlist()
    # drops some, such as "labelled").
    side_idx <- rep(seq_along(sides), each = n_groups)
    cells <- data.table::data.table(.marginaleffects_side = side_idx)
    for (nm in var_by) {
        cells[[nm]] <- grid[[nm]][side_idx]
    }
    if (!is.null(groups$values)) {
        cells <- cbind(cells, groups$values[rep(seq_len(n_groups), times = length(sides))])
    }
    cells[, estimate := unlist(est_cells, use.names = FALSE)]
    cells[, marginaleffects_wts_internal := rep(cell_w, length(sides))]
    keep <- unique(c(by_cols, "estimate", "marginaleffects_wts_internal"))
    cells <- cells[, ..keep]

    by_s <- sanitize_by(mfx, by, out = cells, implicit = "group")
    agg <- record_plan_aggregation(
        cells,
        newdata = cells[, "marginaleffects_wts_internal"],
        by = by_s,
        verbose = FALSE
    )
    out <- agg$out
    if (is.null(agg$agg)) {
        if (nrow(cells) != 1L) {
            return("aggregation")
        }
        keep <- unique(c(by_cols, "estimate"))
        out <- cells[, ..keep]
    }

    if (need_se) {
        Jc <- do.call(rbind, jac_cells)
        J <- if (is.null(agg$agg)) {
            Jc
        } else {
            J <- matrix(0, nrow = agg$agg$n, ncol = ncol(Jc))
            for (blk in agg$agg$blocks) {
                for (j in seq_along(blk$cols)) {
                    ii <- blk$idx[, j]
                    ww <- blk$w[, j]
                    J[blk$cols[j], ] <- colSums(ww * Jc[ii, , drop = FALSE]) / sum(ww)
                }
            }
            J
        }
        return(aggregate_attach_se(out, mfx, J, beta, dots))
    }
    list(cmp = out, mfx = mfx)
}


# Parity check between the default and aggregate results. Stops with a
# description of the first difference.
aggregate_compare <- function(default, fast) {
    fail <- function(...) {
        stop_sprintf(paste0("marginaleffects_aggregate check failed: ", ...))
    }
    a <- as.data.frame(default)
    b <- as.data.frame(fast)
    if (!identical(colnames(a), colnames(b))) {
        fail(sprintf(
            "columns differ: [%s] vs [%s]",
            toString(colnames(a)),
            toString(colnames(b))
        ))
    }
    if (nrow(a) != nrow(b)) {
        fail(sprintf("row counts differ: %s vs %s", nrow(a), nrow(b)))
    }
    mfx_a <- attr(default, "marginaleffects")
    method_a <- tryCatch(mfx_a@jacobian_method, error = function(e) NULL)
    # A numeric default Jacobian carries finite-difference error; for slopes,
    # a difference of differences, it reaches 1e-3 in relative terms.
    se_tol <- if (identical(method_a, "analytic")) 1e-7 else 1e-2
    for (col in colnames(a)) {
        x <- a[[col]]
        y <- b[[col]]
        if (is.numeric(x) && is.numeric(y)) {
            tol <- if (col %in% c("std.error", "statistic", "p.value", "s.value", "conf.low", "conf.high")) se_tol else 1e-7
            ok <- isTRUE(all.equal(x, y, tolerance = tol, check.attributes = FALSE))
        } else {
            ok <- identical(as.character(x), as.character(y)) &&
                identical(class(x), class(y))
        }
        if (!ok) {
            fail(sprintf("column `%s` differs", col))
        }
    }
    invisible(TRUE)
}
