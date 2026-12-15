#' @include sanity_model.R
#' @rdname sanitize_model_specific
#' @export
sanitize_model_specific.sdmTMB <- function(model, vcov = TRUE, ...) {
    insight::check_if_installed("sdmTMB", minimum_version = "1.2.0")
    dots <- list(...)

    # Predictions are the fixed-effect linear predictor, optionally plus random
    # effects. `coef()` and `vcov()` describe only `b_j`, so models whose
    # predictions use other parameters are rejected. A multi-family model with a
    # delta family has a second linear predictor although `model$family$delta`
    # is `NULL`, so we count the linear predictors.
    if (isTRUE(model$family$delta) || length(model$formula) > 1 || length(model$parlist$b_j2) > 0) {
        stop_sprintf("`sdmTMB` models with two linear predictors (delta or hurdle families) are not supported. Fit each component as a separate model.")
    }
    if (isTRUE(model$smoothers$has_smooths)) {
        stop_sprintf("`sdmTMB` models with smoothers (`s()`) are not supported.")
    }
    if (!is.null(model$time_varying)) {
        stop_sprintf("`sdmTMB` models with `time_varying` coefficients are not supported.")
    }
    # The prediction reads the covariate from `nonlocal_data` and depends on
    # the kernel parameters, so even the point estimates of comparisons are wrong.
    if (!is.null(model$nonlocal_formula)) {
        stop_sprintf("`sdmTMB` models with a `nonlocal_formula` are not supported.")
    }

    # `insight::get_varcov()` ignores robust `vcov` choices for this class. The
    # bootstrap and simulation shorthands are handled by `inferences()`.
    if (is.null(vcov)) vcov <- TRUE
    inference_methods <- c("rsample", "boot", "fwb", "simulation")
    if (
        isTRUE(checkmate::check_formula(vcov)) ||
        (is.character(vcov) && !isTRUE(checkmate::check_choice(vcov, inference_methods)))
    ) {
        stop_sprintf('For this model type, `vcov` must be `TRUE`, `FALSE`, `NULL`, a matrix, a function, or one of "rsample", "boot", "fwb" and "simulation".')
    }
    # Standard errors from `coef()` and `vcov()`: the delta method and
    # simulation. The bootstrap refits the model instead.
    se_from_vcov <- !isFALSE(vcov) && !isTRUE(checkmate::check_choice(vcov, c("rsample", "boot", "fwb")))
    if (se_from_vcov) {
        sdmTMB_check_vcov_se(model)
    }

    # `NULL` cannot travel through `...` because `utils::modifyList()` drops it,
    # and `predict.sdmTMB()` includes the random effects for every value other
    # than `NA` or `~0`.
    for (arg in c("re_form", "re_form_iid")) {
        if (!arg %in% names(dots)) {
            next
        }
        if (is.null(dots[[arg]])) {
            stop_sprintf('`%s = NULL` is not supported. Use `%s = "all"` to include the random effects.', arg, arg)
        }
        if (!identical(dots[[arg]], "all") && !sdmTMB_re_excluded(dots[[arg]])) {
            stop_sprintf('`%s` must be `NA` or `~0` to exclude the random effects, or "all" to include them.', arg)
        }
    }
    re_all <- identical(dots[["re_form"]], "all") || identical(dots[["re_form_iid"]], "all")
    if (se_from_vcov && re_all) {
        msg <- 'For this model type, `marginaleffects` only takes into account the uncertainty in fixed-effect parameters. The random effects are held at their estimates, so standard errors are too small when `re_form = "all"` or `re_form_iid = "all"`. Call `options(marginaleffects_safe = FALSE)` to silence this warning.'
        warn_sprintf(msg)
    }

    # `get_predict()` takes the offset from `newdata`, because marginaleffects
    # adds and stacks rows, so a user-supplied vector cannot match them.
    if ("offset" %in% names(dots)) {
        stop_sprintf('The `offset` argument is not supported for `sdmTMB` models. Fit the model with `offset = "<column name>"`, and predictions use that column of `newdata`.')
    }
    # Warnings raised inside `get_predict()` are not shown, so we warn here.
    if (
        sdmTMB_has_offset(model) &&
        is.null(sdmTMB_offset_column(model)) &&
        !identical(dots[["calling_function"]], "hypotheses")
    ) {
        msg <- "This `sdmTMB` model was fitted with an offset vector, which cannot be matched to the rows of `newdata`. Predictions hold the offset at its mean in the fitted data. Fit the model with `offset = \"<column name>\"` to use the offset of each row."
        warn_once(msg, "marginaleffects_warning_sdmTMB_offset")
    }

    # `insight` reads the time column from the model call, which holds a symbol
    # when `time` was passed through a variable.
    if (
        is.character(model$time) &&
        length(model$time) == 1 &&
        !is.null(model$call$time) &&
        !is.character(model$call$time)
    ) {
        model$call$time <- model$time
    }

    # `get_predict()` refuses response-scale predictions of some families when
    # standard errors come from `vcov()`.
    attr(model, "marginaleffects_sdmTMB_se") <- se_from_vcov
    return(model)
}


# Refit on new rows. `update.sdmTMB()` reuses the fitted mesh, whose
# projection matrix belongs to the rows of the original data, so the mesh is
# rebuilt on the new rows from the same triangulation. With the random weights
# of `inferences(method = "fwb")`, `data` holds the rows of the fitted data,
# so the fitted mesh is kept.
refit_model.sdmTMB <- function(model, data, mfx, data_is_modeldata = FALSE, weights = NULL, ...) {
    if ("spde_barrier" %in% names(model$spde)) {
        stop_sprintf("Refitting `sdmTMB` models with a barrier mesh is not supported, because the rebuilt mesh would lose the barrier.")
    }
    if (!is.null(weights)) {
        return(refit_model_weights(model, data = data, weights = weights, call_model = sdmTMB_update_call(model)))
    }
    # Without spatial fields, sdmTMB uses a placeholder mesh and no coordinates.
    if (is.null(model$spde$mesh) || sdmTMB_no_spatial(model)) {
        call <- sdmTMB_update_call(model, data = data)
    } else {
        mesh <- sdmTMB::make_mesh(data, xy_cols = model$spde$xy_cols, mesh = model$spde$mesh)
        call <- sdmTMB_update_call(model, data = data, mesh = mesh)
    }
    # Model arguments such as the family can be local to the fitting function.
    env <- environment(model$formula[[1]]) %||% parent.frame()
    eval(call, envir = env)
}

sdmTMB_update_call <- function(model, ...) {
    call <- stats::update(model, ..., evaluate = FALSE)
    # A reused formula may carry an outer environment without the fitting
    # function's formula and family bindings.
    call[["formula"]] <- model$formula[[1]]
    call[["family"]] <- model$family
    call
}


# Models whose standard errors cannot come from `coef()` and `vcov()`. Called
# by the sanitizer and by `set_coef()`, because `inferences(method =
# "simulation")` re-evaluates the call with `vcov = FALSE`.
sdmTMB_check_vcov_se <- function(model) {
    families <- sdmTMB_families(model)
    if (any(grepl("_mix$", families))) {
        stop_sprintf(
            "Standard errors are unavailable for the `%s` family, because its predictions depend on mixture parameters that `vcov()` does not cover. Set `vcov = FALSE`.%s",
            families[grepl("_mix$", families)][1],
            sdmTMB_boot_hint(model)
        )
    }
    if (isTRUE(model$reml)) {
        stop_sprintf(
            "Standard errors are unavailable for `sdmTMB` models fitted with `reml = TRUE`, because `vcov()` has no fixed-effect block. Set `vcov = FALSE`, or refit with `reml = FALSE`.%s",
            sdmTMB_boot_hint(model)
        )
    }
    if (sum(colnames(model$sd_report$cov.fixed) == "b_j", na.rm = TRUE) != length(model$parlist$b_j)) {
        stop_sprintf(
            "Standard errors are unavailable because the `sdmTMB` covariance matrix does not cover all fixed-effect coefficients. This can happen when coefficients are profiled or mapped. Set `vcov = FALSE`.%s",
            sdmTMB_boot_hint(model)
        )
    }
    if (isTRUE(model$threshold_function > 0)) {
        stop_sprintf(
            "Standard errors are unavailable for `sdmTMB` models with `breakpt()` or `logistic()` terms, because `coef()` includes threshold parameters that `vcov()` omits. Set `vcov = FALSE`.%s",
            sdmTMB_boot_hint(model)
        )
    }
    if (isFALSE(model$pos_def_hessian)) {
        warn_once(
            "The Hessian of this `sdmTMB` model is not positive definite, so its `vcov()` is unreliable and the standard errors may be wrong. Check the model fit, for example with `sdmTMB::sanity()`.",
            "marginaleffects_warning_sdmTMB_pdhess"
        )
    }
    invisible(TRUE)
}


sdmTMB_no_spatial <- function(model) {
    isTRUE(as.logical(model$tmb_data$no_spatial))
}

sdmTMB_has_weights <- function(model) {
    !is.null(model$call$weights) || any(model$tmb_data$weights_i != 1)
}


# The bootstrap resamples rows as if they were independent, which breaks the
# spatial correlation that random fields model. It is only suggested for
# unweighted models without fields.
sdmTMB_boot_hint <- function(model) {
    if (sdmTMB_no_spatial(model) && !sdmTMB_has_weights(model)) {
        ' The bootstrap (`vcov = "boot"`) is also available.'
    } else {
        ""
    }
}


sanity_inferences_model.sdmTMB <- function(model, method, data_train = NULL, estimator = NULL, ...) {
    # `stats::weights()` returns `NULL` for sdmTMB, and `sdmTMB()` takes the
    # weights as a vector, which cannot follow resampled rows.
    if (is.null(estimator) && method %in% c("boot", "rsample", "fwb") && sdmTMB_has_weights(model)) {
        stop_sprintf('`inferences(method = "%s")` does not support `sdmTMB` models fitted with `weights`.', method)
    }
    resampling <- c("boot", "rsample", "fwb", "conformal_split", "conformal_cv+", "conformal_quantile", "conformal_full")
    if (method %in% resampling && !sdmTMB_no_spatial(model)) {
        warn_sprintf(
            '`inferences(method = "%s")` treats the rows of the data as independent, but this `sdmTMB` model has spatial or spatiotemporal random fields, which model the correlation between rows. Resampling rows breaks that correlation and can bias the refitted estimates, so the intervals may be wrong. Call `options(marginaleffects_safe = FALSE)` to silence this warning.',
            method
        )
    }
    invisible(TRUE)
}


sdmTMB_has_offset <- function(model) {
    length(model$offset) > 0 && any(model$offset != 0)
}


# The column name given as `offset = "<column name>"`, or `NULL`.
sdmTMB_offset_column <- function(model) {
    off <- model$call$offset
    if (is.name(off)) {
        # `offset = z` with `z <- "<column name>"`: accept it only if the
        # column holds the fitted offset.
        env <- tryCatch(environment(model$formula[[1]]), error = function(e) NULL)
        off <- tryCatch(eval(off, envir = env), error = function(e) NULL)
        if (!(is.character(off) && length(off) == 1 && off %in% colnames(model$data))) {
            return(NULL)
        }
        if (!isTRUE(all.equal(as.numeric(model$data[[off]]), as.numeric(model$offset), check.attributes = FALSE))) {
            return(NULL)
        }
    }
    if (is.character(off) && length(off) == 1 && off %in% colnames(model$data)) {
        return(off)
    }
    NULL
}


# Family names, also for multi-family models, which store a list of families.
sdmTMB_families <- function(model) {
    fam <- model$family
    if (!is.null(fam$family)) {
        fam <- list(fam)
    }
    unlist(lapply(fam, function(f) as.character(f$family)), use.names = FALSE)
}


# `TRUE` for the values with which `predict.sdmTMB()` excludes the random
# effects. `identical(x, ~0)` is always `FALSE`, because formulas carry their
# environment.
sdmTMB_re_excluded <- function(x) {
    if (inherits(x, "formula")) {
        return(identical(deparse(x), "~0"))
    }
    is.atomic(x) && length(x) == 1 && is.na(x)
}


# `predict.sdmTMB()` accepts only the fitted class of the time column. A grid
# can hold it as a factor, for example with `as.factor(year)` in the formula.
sdmTMB_time_class <- function(x, fitted) {
    if (is.factor(x) && !is.factor(fitted)) {
        x <- as.character(x)
    }
    if (is.character(x) && is.numeric(fitted)) {
        x <- suppressWarnings(as.numeric(x))
        # Fractional values stay numeric, so they fail the check of fitted times.
        if (is.integer(fitted) && all(is.na(x) | x == round(x))) {
            x <- as.integer(x)
        }
    }
    x
}


#' @include set_coef.R
#' @rdname set_coef
#' @export
set_coef.sdmTMB <- function(model, coefs, ...) {
    # Only the delta method and simulation call `set_coef()`.
    sdmTMB_check_vcov_se(model)
    attr(model, "marginaleffects_sdmTMB_se") <- TRUE
    # `predict()` reads the fixed effects (`b_j`) from the saved parameter list
    # and from the parameter vectors of the fit, and `coef()` reads them from
    # `sd_report`. Update all of them. Random effects stay at their estimates.
    if (!is.null(model$parlist$b_j)) {
        if (length(model$parlist$b_j) != length(coefs)) {
            stop_sprintf("Unable to align the coefficients of this `sdmTMB` model.")
        }
        model$parlist$b_j[] <- coefs
    }
    set_b_j <- function(par) {
        idx <- which(names(par) == "b_j")
        if (length(idx) == 0) {
            return(par)
        }
        if (length(idx) != length(coefs)) {
            stop_sprintf("Unable to align the coefficients of this `sdmTMB` model.")
        }
        par[idx] <- coefs
        return(par)
    }
    model$last.par.best <- set_b_j(model$last.par.best)
    model$model$par <- set_b_j(model$model$par)
    if (!is.null(model$sd_report$par.fixed)) {
        model$sd_report$par.fixed <- set_b_j(model$sd_report$par.fixed)
    }
    return(model)
}


#' @include get_predict.R
#' @rdname get_predict
#' @export
get_predict.sdmTMB <- function(
    model,
    newdata = get_modeldata(model),
    type = "response",
    mfx = NULL,
    newparams = NULL,
    ...,
    re_form = NA,
    re_form_iid = NA) {
    type <- sanitize_type(model, type, calling_function = "predictions")
    newdata <- as.data.frame(newdata)

    # The mean of these families depends on parameters outside `b_j`.
    families <- sdmTMB_families(model)
    response_only <- intersect(families, c("truncated_nbinom1", "truncated_nbinom2", "ordbeta"))
    if (type == "response" && length(response_only) > 0 && isTRUE(attr(model, "marginaleffects_sdmTMB_se"))) {
        stop_sprintf(
            'Standard errors on the response scale are unavailable for the `%s` family, because its mean depends on parameters that `vcov()` does not cover. Use `type = "link"` or `vcov = FALSE`.%s',
            response_only[1],
            sdmTMB_boot_hint(model)
        )
    }

    # `"all"` stands for `NULL` (include the random effects), which cannot
    # travel through `...`.
    if (identical(re_form, "all")) re_form <- NULL
    if (identical(re_form_iid, "all")) re_form_iid <- NULL
    # `predict.sdmTMB()` tests `identical(x, NA)`, so typed `NA` fail there.
    if (!is.null(re_form) && sdmTMB_re_excluded(re_form)) re_form <- NA
    if (!is.null(re_form_iid) && sdmTMB_re_excluded(re_form_iid)) re_form_iid <- NA
    fields <- is.null(re_form) || !sdmTMB_re_excluded(re_form)

    # `predict()` requires fitted values of the time column, even when the
    # random fields are excluded. A grid from `datagrid()` can hold an unobserved
    # time (such as the mean year) or no time at all. If time is not a predictor
    # in the formula, it has no effect on the fixed-effect prediction, so we use
    # a fitted time. Models without `time` use the internal column
    # `_sdmTMB_time`, which `predict()` adds itself.
    tm <- model$time
    if (is.character(tm) && length(tm) == 1 && tm != "_sdmTMB_time" && tm %in% colnames(model$data)) {
        fitted_times <- unique(model$data[[tm]])
        # `extra_time` values are valid times for `predict()`.
        valid_times <- unique(c(fitted_times, model$time_lu$time_from_data))
        if (tm %in% colnames(newdata)) {
            newdata[[tm]] <- sdmTMB_time_class(newdata[[tm]], model$data[[tm]])
        }
        if (!fields && !tm %in% all.vars(model$formula[[1]])) {
            if (!tm %in% colnames(newdata) || !all(newdata[[tm]] %in% fitted_times)) {
                newdata[[tm]] <- fitted_times[1]
            }
        } else if (!tm %in% colnames(newdata)) {
            stop_sprintf(
                "`predict.sdmTMB()` needs the time column `%s` in `newdata` when the random fields are included or when the time is a predictor.",
                tm
            )
        } else {
            if (!all(newdata[[tm]] %in% valid_times)) {
                stop_sprintf(
                    "`%s` is the time variable of this `sdmTMB` model, and `predict.sdmTMB()` only accepts the time values of the fitted data. Other values are needed for slopes, for numeric comparisons and for grids at the mean of `%s`. Exclude `%s` with the `variables` argument, supply `newdata` with fitted times, or fit the time as a factor.",
                    tm, tm, tm
                )
            }
        }
    }

    # `predict()` needs columns that are not predictors of the fixed effects,
    # which `datagrid()` leaves out. The coordinates are needed when the random
    # fields are included.
    xy <- model$spde$xy_cols
    if (fields && !sdmTMB_no_spatial(model) && length(xy) > 0 && !all(xy %in% colnames(newdata))) {
        stop_sprintf(
            '`re_form = "all"` includes the random fields, which need the coordinate columns %s in `newdata`.',
            toString(sprintf("`%s`", xy))
        )
    }
    # The dispersion formula and spatially varying coefficients do not enter
    # the fixed-effect prediction of the supported families, so any fitted
    # value fills a missing column. Spatially varying coefficients need the
    # actual values when the random fields are included.
    svc <- intersect(c(model$spatial_varying, all.vars(model$spatial_varying_formula)), colnames(model$data))
    if (fields && length(svc) > 0 && !all(svc %in% colnames(newdata))) {
        stop_sprintf(
            '`re_form = "all"` includes the spatially varying coefficients, which need the columns %s in `newdata`.',
            toString(sprintf("`%s`", svc))
        )
    }
    filler <- svc
    if (isTRUE(model$has_dispformula)) {
        filler <- c(filler, all.vars(model$dispformula))
    }
    for (v in setdiff(intersect(filler, colnames(model$data)), colnames(newdata))) {
        newdata[[v]] <- model$data[[v]][1]
    }

    # `predict()` uses an offset of 0 for `newdata` unless it receives one. We
    # use the offset column of `newdata` when the model was fitted with
    # `offset = "<column name>"`. Otherwise, the offset is held at its mean,
    # as `datagrid()` does for `offset()` terms in other models.
    offset <- NULL
    off <- sdmTMB_offset_column(model)
    if (!is.null(off) && off %in% colnames(newdata)) {
        offset <- newdata[[off]]
    } else if (sdmTMB_has_offset(model)) {
        offset <- rep(mean(model$offset), nrow(newdata))
    }

    pred <- function(nd) {
        stats::predict(
            model,
            newdata = nd,
            type = type,
            re_form = re_form,
            re_form_iid = re_form_iid,
            offset = if (is.null(offset)) NULL else c(offset, rep(0, nrow(nd) - length(offset))),
            ...
        )
    }
    Yhat <- tryCatch(pred(newdata), error = function(e) e)
    # `predict.sdmTMB()` evaluates the formula on `newdata` alone to look for
    # missing values, so `poly()` and `scale()` fail on a grid with one value.
    # The prediction itself uses the fitted transformation, so appending the
    # fitted rows and dropping their predictions gives the right values.
    if (inherits(Yhat, "error") && sdmTMB_transform_error(Yhat, model, newdata)) {
        pad <- model$data[, intersect(colnames(model$data), colnames(newdata)), drop = FALSE]
        nd <- data.table::rbindlist(list(newdata, pad), use.names = TRUE, fill = TRUE)
        nd <- as.data.frame(nd)
        Yhat <- tryCatch(pred(nd), error = function(e) Yhat)
        if (!inherits(Yhat, "error")) {
            Yhat <- Yhat[seq_len(nrow(newdata)), , drop = FALSE]
        }
    }
    if (inherits(Yhat, "error")) {
        stop(Yhat)
    }
    out <- data.table(estimate = as.vector(Yhat[["est"]]))
    out <- add_rowid(out, newdata)
    return(out)
}


sdmTMB_transform_error <- function(error, model, newdata) {
    msg <- conditionMessage(error)
    if (identical(msg, gettext("'degree' must be less than number of unique points", domain = "R-stats"))) {
        call <- conditionCall(error)
        return(is.call(call) && identical(rlang::call_name(call), "poly"))
    }
    if (!startsWith(msg, "Missing covariate values are not supported in prediction.")) {
        return(FALSE)
    }
    # A constant scale() input produces missing values even with complete data.
    formulas <- c(model$formula, list(model$spatial_varying_formula, model$time_varying, model$dispformula))
    has_scale <- any(vapply(formulas, function(f) "scale" %in% all.names(f), logical(1)))
    predictors <- intersect(names(newdata), unlist(lapply(formulas, all.vars)))
    has_scale && !anyNA(newdata[predictors])
}
