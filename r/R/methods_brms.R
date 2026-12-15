#' @include sanity_model.R
#' @rdname sanitize_model_specific
#' @export
sanitize_model_specific.brmsfit <- function(model, ...) {
    insight::check_if_installed("collapse", minimum_version = "1.9.0")
    # terms: brmsfit objects do not have terms immediately available
    te <- tryCatch(
        attr(stats::terms(stats::formula(model)$formula), "term.labels"),
        error = function(e) NULL
    )
    if (any(grepl("^factor\\(", te))) {
        stop(
            "The `factor()` function cannot be used in the model formula of a `brmsfit` model. Please convert your variable to a factor before fitting the model, or use the `mo()` function to specify monotonic variables (see the `brms` vignette on monotonic variables).",
            call. = FALSE
        )
    }
    return(model)
}


#' @rdname get_coef
#' @export
get_coef.brmsfit <- function(model, ...) {
    out <- insight::get_parameters(model)
    out <- collapse::dapply(out, MARGIN = 2, FUN = collapse::fmedian)
    return(out)
}


#' @include get_predict.R
#' @rdname get_predict
#' @export
get_predict.brmsfit <- function(
    model,
    newdata = get_modeldata(model),
    type = "response",
    ...) {
    checkmate::assert_choice(
        type,
        choices = c("response", "link", "prediction", "average")
    )

    dots <- list(...)
    # Issue #1803: `ndraws` makes brms sample random draws on every call, so
    # the separate calls behind one estimate (e.g., the baseline of an
    # elasticity) used unrelated draws. Resolve it to deterministic, evenly
    # spaced `draw_ids`, shared by every call.
    # (stanreg models share this method and do not take `ndraws`.) A request
    # above the number of draws is left to brms, which rejects it.
    if (
        inherits(model, "brmsfit") &&
            isTRUE(checkmate::check_count(dots[["ndraws"]], positive = TRUE)) &&
            is.null(dots[["draw_ids"]]) &&
            type != "average"
    ) {
        insight::check_if_installed("brms")
        total <- brms::ndraws(model)
        if (dots[["ndraws"]] < total) {
            dots[["draw_ids"]] <- even_draw_ids(total, dots[["ndraws"]])
            dots[["ndraws"]] <- NULL
        } else if (dots[["ndraws"]] == total) {
            dots[["ndraws"]] <- NULL
        }
    }

    if (type == "link") {
        insight::check_if_installed("rstantools")
        draws <- do.call(rstantools::posterior_linpred, c(list(model, newdata = newdata), dots))
    } else if (type == "response") {
        insight::check_if_installed("rstantools")
        draws <- do.call(rstantools::posterior_epred, c(list(model, newdata = newdata), dots))
    } else if (type == "prediction") {
        insight::check_if_installed("rstantools")
        draws <- do.call(rstantools::posterior_predict, c(list(model, newdata = newdata), dots))
    } else if (type == "average") {
        insight::check_if_installed("brms")
        # pp_average() deparses its arguments to name the models. do.call() would
        # inline the full objects, and exceed the maximum length of a name.
        draws <- do_call(brms::pp_average, c(list(model, newdata = newdata, summary = FALSE), dots))
    }

    # resp_subset sometimes causes dimension mismatch
    if (length(dim(draws)) == 2 && nrow(newdata) != ncol(draws)) {
        msg <- sprintf(
            "Dimension mismatch: There are %s parameters in the posterior draws but %s observations in `newdata` (or the original dataset).",
            ncol(draws),
            nrow(newdata)
        )
        subset_vars <- tryCatch(
            {
                bt <- brms::brmsterms(stats::formula(model))
                unlist(lapply(bt$terms, function(x) all.vars(x$adforms$subset)))
            },
            error = function(e) NULL
        )
        if (length(subset_vars) > 0) {
            msg <- sprintf(
                "%s This model uses `subset()` on the response(s) (%s), and `brms` returns predictions only for rows in the subset of the selected `resp`. Supply a `newdata` restricted to that subset. `brms` checks every response's subset variable, so the others must be TRUE in at least one row of `newdata`.",
                msg,
                toString(subset_vars)
            )
        }
        stop_sprintf(msg)
    }

    # 1d outcome
    if (length(dim(draws)) == 2) {
        # this vector is not used for anything,
        # but can be very long to compute on large datasets
        med <- rep(0, ncol(draws))
        # med <- collapse::dapply(draws, MARGIN = 2, FUN = collapse::fmedian)
        out <- data.table(
            group = main_marginaleffect_group(),
            estimate = med
        )

        # multi-dimensional outcome
    } else if (length(dim(draws)) == 3) {
        out <- apply(draws, c(2, 3), stats::median)
        levnames <- dimnames(draws)[[3]]
        if (is.null(levnames)) {
            cols <- tryCatch(levels(insight::get_response(m)),
                error = function(e) NULL)
            if (is.null(cols)) {
                colnames(out) <- seq_len(ncol(out))
            } else {
                colnames(out) <- cols
            }
        } else {
            colnames(out) <- levnames
        }
        out <- data.table(
            group = rep(colnames(out), each = nrow(out)),
            estimate = c(out)
        )
        out$group <- group_to_factor(out$group, model)
    } else {
        stop(
            "marginaleffects cannot extract posterior draws from this model. Please report this problem to the Bug tracker with a reporducible example: https://github.com/vincentarelbundock/marginaleffects/issues",
            call. = FALSE
        )
    }

    out <- add_rowid(out, newdata)

    # group for multi-valued outcome
    if (length(dim(draws)) == 3) {
        draws <- lapply(seq_len(dim(draws)[3]), function(i) draws[, , i])
        draws <- do.call("cbind", draws)
    }
    attr(out, "posterior_draws") <- t(draws)

    return(out)
}


#' @include get_group_names.R
#' @rdname get_group_names
#' @export
get_group_names.brmsfit <- function(model, ...) {
    if (!is.null(model$family) && "cumulative" %in% model$family) {
        out <- unique(insight::get_response(model))
    } else {
        out <- main_marginaleffect_group()
    }
    return(out)
}


#' @rdname get_vcov
#' @export
get_vcov.brmsfit <- function(model, vcov = NULL, ...) {
    if (!is.null(vcov) && !is.logical(vcov)) {
        warn_sprintf(
            "The `vcov` argument is not supported for models of this class."
        )
    }
    sanitize_vcov(model, vcov)
    return(NULL)
}


# At most `n` evenly spaced draw indices out of `total`. Deterministic, so
# that the calls predicting both sides of a contrast use the same draws.
even_draw_ids <- function(total, n) {
    unique(round(seq(1, total, length.out = n)))
}
