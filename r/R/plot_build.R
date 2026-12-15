# Capture calls in the public frame so inline grids can use the fitted model.
plot_prepare <- function(model, condition, by, newdata, wts, vcov, ...,
                         .kind, .scall, .variables = NULL) {
    if (inherits(model, c("mira", "amest"))) {
        stop_sprintf(
            "This function does not support multiple imputation. Call `%s()` or `avg_%s()` instead. These functions return easy to plot data frames.",
            .kind, .kind
        )
    }
    call <- construct_call(model, .kind, env = parent.frame())
    model <- sanitize_model(model, call = call, newdata = newdata, wts = wts, vcov = vcov, by = by, ...)
    mfx <- new_marginaleffects_internal(call = call, model = model)
    newdata <- sanitize_newdata_call(.scall, newdata, mfx = mfx, by = by)
    if (!isFALSE(wts) && is.null(by)) {
        stop_sprintf("The `wts` argument requires a `by` argument.")
    }
    contrast <- identical(.kind, "comparisons")
    checkmate::assert_character(by, null.ok = TRUE, max.len = if (contrast) 3 else 4,
        min.len = 1, names = "unnamed")
    if (is.null(condition) == is.null(by)) {
        stop_sprintf("One of the `condition` and `by` arguments must be supplied, but not both.")
    }
    if (contrast) {
        checkmate::assert(
            checkmate::check_character(.variables, names = "unnamed"),
            checkmate::check_list(.variables, names = "unique"),
            .var.name = "variables"
        )
    }

    # Learners without recoverable training data rely on the supplied frame.
    if (is.null(mfx@modeldata) || nrow(mfx@modeldata) == 0) mfx@modeldata <- newdata
    if (!is.null(condition)) {
        condition <- sanitize_condition(mfx, condition)
        newdata <- condition$newdata
    } else {
        newdata <- sanitize_newdata(mfx = mfx, newdata = newdata, by = by, wts = wts)
        if (is.null(mfx@modeldata)) mfx@modeldata <- newdata
    }
    list(mfx = mfx, newdata = newdata, by = by %||% FALSE, condition = condition)
}


plot_finish <- function(dat, setup, draw, rug, gray, label, dv = NULL, points = 0, transform = NULL) {
    axes <- names(setup$condition$condition) %||% setup$by
    # Unit-level output reserves df for inference. Plot the values from
    # the conditioning grid, including repeated rows for multiple outcomes.
    if ("df" %in% axes && !is.null(setup$condition)) {
        dat[["df"]] <- setup$newdata[["df"]][dat[["rowid"]]]
    }
    x <- axes[[1L]]
    color <- hush(axes[[2L]])
    facet1 <- hush(axes[[3L]])
    facet2 <- hush(axes[[4L]])
    x_values <- dat[[x]]
    dat <- plot_preprocess(dat, x, color, facet1, facet2, setup$condition, setup$mfx)
    attr(dat$estimate, "label") <- label
    if (isFALSE(draw)) return(as.data.frame(dat))

    insight::check_if_installed("ggplot2", minimum_version = "4.0.0")
    plot_build(dat, x, color, facet1, facet2, x_values = x_values, dv = dv, points = points,
        rug = rug, gray = gray, mfx = setup$mfx, transform = transform,
        type = if (!is.null(dv)) tryCatch(components(dat, "type"), error = function(e) NULL))
}


plot_preprocess <- function(
    dat,
    v_x,
    v_color = NULL,
    v_facet_1 = NULL,
    v_facet_2 = NULL,
    condition = NULL,
    mfx = NULL
) {
    for (v in names(condition$condition)) {
        fun <- function(x, lab) {
            # Issue #1803: label from the shortcut's own values, so tied
            # values (e.g., Q1 = Q2) get a combined label instead of shifting
            # the later labels onto the wrong values.
            vals <- condition$shortcut_values[[v]]
            if (is.numeric(vals) && length(vals) == length(lab)) {
                u <- sort(unique(vals))
                ulab <- vapply(u, function(z) paste(lab[vals == z], collapse = ", "), character(1))
                return(factor(ulab[match(x, u)], levels = ulab))
            }
            idx <- match(x, sort(unique(x)))
            factor(lab[idx], levels = lab)
        }
        if (identical(condition$condition[[v]], "threenum")) {
            dat[[v]] <- fun(dat[[v]], c("-SD", "Mean", "+SD"))
        } else if (identical(condition$condition[[v]], "fivenum")) {
            # Labels must be unique: `digits = 2` collapses close values
            # (e.g. 10.02 and 10.05) and `factor()` then fails.
            vals <- sort(unique(dat[[v]]))
            labs <- format(vals, digits = 2)
            digits <- 2
            while (anyDuplicated(labs) > 0 && digits < 15) {
                digits <- digits + 1
                labs <- format(vals, digits = digits)
            }
            labs <- make.unique(labs)
            dat[[v]] <- fun(dat[[v]], labs)
        } else if (identical(condition$condition[[v]], "minmax")) {
            dat[[v]] <- fun(dat[[v]], c("Min", "Max"))
        } else if (identical(condition$condition[[v]], "quartile")) {
            dat[[v]] <- fun(dat[[v]], c("Q1", "Q2", "Q3"))
        }
    }
    if (check_variable_class(mfx, v_x, "categorical")) {
        dat[[v_x]] <- factor(dat[[v_x]])
    }
    # colors, linetypes, and facets are categorical attributes
    for (v in intersect(c(v_color, v_facet_1, v_facet_2), names(dat))) {
        dat[[v]] <- factor(dat[[v]])
    }

    if (!is.null(mfx) && !is.null(mfx@modeldata)) {
        vars <- c(v_x, v_color, v_facet_1, v_facet_2)
        for (v in vars) {
            if (isTRUE(v %in% colnames(dat)) && isTRUE(v %in% colnames(mfx@modeldata))) {
                attr(dat[[v]], "label") <- attr(mfx@modeldata[[v]], "label")
            }
        }
    }
    return(dat)
}


plot_build <- function(
    dat,
    v_x,
    v_color = NULL,
    v_facet_1 = NULL,
    v_facet_2 = NULL,
    dv = NULL,
    points = 0,
    rug = FALSE,
    gray = FALSE,
    mfx = NULL,
    transform = NULL,
    type = NULL,
    x_values = dat[[v_x]]
) {
    checkmate::assert_flag(rug)
    checkmate::assert_flag(gray)

    is_discrete <- function(df, var, mfx = NULL) {
        if (is.null(var) || !isTRUE(var %in% colnames(df))) {
            return(FALSE)
        }
        out <- is.factor(df[[var]]) ||
            is.character(df[[var]]) ||
            is.logical(df[[var]])
        if (!is.null(mfx)) {
            out <- out || check_variable_class(mfx, var, "categorical")
        }
        return(out)
    }

    # create index before building ggplot to make sure it is available
    dat$marginaleffects_term_index <- get_unique_index(dat)
    multi_variables <- isTRUE(length(unique(dat$marginaleffects_term_index)) > 1)
    x_is_discrete <- is_discrete(dat, v_x, mfx)

    # The stored response may be a combined expression such as "cbind(s, f)",
    # which is not a column of `modeldata`. Plot the first raw response
    # variable instead, and skip points/rug when no column matches.
    dv_plot <- if (length(dv) > 0 && !is.na(dv[1]) && nzchar(dv[1])) dv[1] else NULL
    if (!is.null(dv_plot) && !dv_plot %in% colnames(mfx@modeldata)) {
        dv_raw <- hush(insight::find_response(mfx@model, combine = FALSE, component = "all", flatten = TRUE))
        dv_raw <- intersect(dv_raw, colnames(mfx@modeldata))
        dv_plot <- if (length(dv_raw) > 0) dv_raw[1] else NULL
    }
    if (is.null(dv_plot)) {
        points <- 0
    }

    # Issue #1803: observed points and the y-rug are shown only when they are
    # on the scale of the predictions. See plot_points_response().
    y_rug <- isTRUE(rug) && !is.null(dv_plot) &&
        !check_variable_class(mfx, dv, "categorical")
    if (points > 0 || y_rug) {
        dv_plot <- plot_points_response(mfx, dv_plot, transform, type)
        if (is.null(dv_plot)) {
            warn_sprintf(
                "The observed responses were omitted from the plot because they could not be shown on the scale of the predictions."
            )
            points <- 0
            y_rug <- FALSE
        }
    }

    p <- ggplot2::ggplot(data = dat)

    if (
        points > 0 &&
            !x_is_discrete &&
            !check_variable_class(mfx, dv, "categorical")
    ) {
        dat_points <- mfx@modeldata
        if (!is.null(dat_points)) {
            if (is_discrete(dat_points, v_x, mfx)) {
                dat_points[[v_x]] <- factor(dat_points[[v_x]])
            }
            if (is_discrete(dat_points, v_color, mfx)) {
                dat_points[[v_color]] <- factor(dat_points[[v_color]])
            }
        }
        if (is_discrete(dat_points, v_color, mfx)) {
            if (isTRUE(gray)) {
                p <- p +
                    ggplot2::geom_point(
                        data = dat_points,
                        alpha = points,
                        ggplot2::aes(
                            x = .data[[v_x]],
                            y = .data[[dv_plot]],
                            shape = .data[[v_color]]
                        )
                    )
            } else {
                p <- p +
                    ggplot2::geom_point(
                        data = dat_points,
                        alpha = points,
                        ggplot2::aes(
                            x = .data[[v_x]],
                            y = .data[[dv_plot]],
                            color = .data[[v_color]]
                        )
                    )
            }
        } else {
            p <- p +
                ggplot2::geom_point(
                    data = dat_points,
                    alpha = points,
                    ggplot2::aes(x = .data[[v_x]], y = .data[[dv_plot]])
                )
        }
    }

    if (isTRUE(rug)) {
        rug_data <- mfx@modeldata
        # Match observations to the unlabelled values before using the
        # displayed factor levels. A summary axis may omit observed values.
        if (is.factor(dat[[v_x]]) && is.numeric(rug_data[[v_x]])) {
            observed <- rug_data[[v_x]]
            idx <- match(observed, x_values)
            if (any(is.na(idx) & !is.na(observed))) {
                warn_sprintf("The x-axis rug was omitted because the displayed levels do not cover all observed values.")
                rug_data <- NULL
            } else {
                rug_data[[v_x]] <- dat[[v_x]][idx]
            }
        }
        if (!is.null(rug_data)) {
            p <- p + ggplot2::geom_rug(data = rug_data, ggplot2::aes(x = .data[[v_x]]))
        }
        if (isTRUE(y_rug)) {
            p <- p +
                ggplot2::geom_rug(data = mfx@modeldata, ggplot2::aes(y = .data[[dv_plot]]))
        }
    }

    # Resolve the axis names here, independent of the caller's local names.
    aes_args <- list(
        x = quote(.data[[v_x]]),
        y = quote(estimate)
    )

    if ("conf.low" %in% colnames(dat)) {
        aes_args$ymin <- quote(conf.low)
        aes_args$ymax <- quote(conf.high)
    }


    # discrete x-axis
    if (x_is_discrete) {
        if (!is.null(v_color)) {
            if (gray) {
                aes_args$shape <- quote(.data[[v_color]])
            } else {
                aes_args$color <- quote(.data[[v_color]])
            }
        }
        aes_obj <- do.call(ggplot2::aes, aes_args)
        if ("conf.low" %in% colnames(dat)) {
            p <- p +
                ggplot2::geom_pointrange(
                    mapping = aes_obj,
                    position = ggplot2::position_dodge(0.15)
                )
        } else {
            p <- p +
                ggplot2::geom_point(
                    mapping = aes_obj,
                    position = ggplot2::position_dodge(0.15)
                )
        }

        # continuous x-axis
    } else {
        aes_args_ribbon <- aes_args
        if (!is.null(v_color)) {
            if (gray) {
                aes_args$linetype <- quote(.data[[v_color]])
                aes_args_ribbon$linetype <- quote(.data[[v_color]])
            } else {
                aes_args$color <- quote(.data[[v_color]])
                aes_args_ribbon$fill <- quote(.data[[v_color]])
            }
        }
        aes_obj_ribbon <- do.call(ggplot2::aes, aes_args_ribbon)
        aes_args$ymin <- aes_args$ymax <- NULL
        aes_obj <- do.call(ggplot2::aes, aes_args)
        if ("conf.low" %in% colnames(dat)) {
            p <- p + ggplot2::geom_ribbon(aes_obj_ribbon, alpha = 0.1)
        }
        p <- p + ggplot2::geom_line(aes_obj)
    }

    # facets: 3rd and 4th variable and/or multiple effects
    ## If pass two facets then make facet grid
    if (!is.null(v_facet_1) && !is.null(v_facet_2)) {
        fo <- stats::as.formula(paste(
            v_facet_2,
            "~",
            ifelse(multi_variables, "marginaleffects_term_index +", ""),
            v_facet_1
        ))
        p <- p +
            ggplot2::facet_grid(fo, scales = "free", labeller = function(x) {
                lapply(
                    ggplot2::label_both(x),
                    gsub,
                    pattern = "marginaleffects_term_index: ",
                    replacement = ""
                )
            })
        ## if pass only 1 facet then facet_wrap
    } else if (!is.null(v_facet_1) && is.null(v_facet_2)) {
        fo <- stats::as.formula(paste(
            "~",
            ifelse(multi_variables, "marginaleffects_term_index +", ""),
            v_facet_1
        ))
        p <- p + ggplot2::facet_wrap(fo, scales = "free")
    } else if (multi_variables) {
        fo <- stats::as.formula("~ marginaleffects_term_index")
        p <- p + ggplot2::facet_wrap(fo, scales = "free")
    }

    return(p)
}


# Issue #1803: name of the observed response column when it is on the scale of
# the predictions, or NULL. The observed responses are omitted with a
# `transform`, with a `type` which is not on the response scale, and when the
# left-hand side of the model formula is not a plain variable (e.g., log(y) or
# cbind(s, f)). When the formula cannot be inspected (e.g., tidymodels),
# `dv_plot`, the response found by insight, is used.
plot_points_response <- function(mfx, dv_plot, transform = NULL, type = NULL) {
    response_types <- c(
        "response", "invlink(link)", "prediction", "expected", "mean",
        "conditional", "epred", "fitted", "numeric", "location"
    )
    if (!is.null(transform)) {
        return(NULL)
    }
    if (!is.null(type) && !type %in% response_types) {
        # the linear predictor is on the response scale with an identity link
        link <- tryCatch(insight::model_info(mfx@model, verbose = FALSE)$link_function, error = function(e) NULL)
        if (!type %in% c("link", "lp") || !identical(link, "identity")) {
            return(NULL)
        }
    }
    f <- tryCatch(stats::formula(mfx@model), error = function(e) NULL)
    # AER::tobit() fits a survreg() model with a Surv() response: the
    # left-hand side of the user's formula is in the call
    if (inherits(mfx@model, "tobit")) {
        f <- tryCatch(stats::as.formula(mfx@model$call$formula), error = function(e) NULL)
    }
    if (inherits(f, "mvbrmsformula")) {
        return(NULL)
    }
    if (inherits(f, "brmsformula")) {
        f <- f$formula
    }
    # one formula per parameter (e.g., mgcv location-scale families)
    if (is.list(f) && length(f) > 0) {
        f <- f[[1L]]
    }
    if (!inherits(f, "formula")) {
        return(dv_plot)
    }
    # length() of a `Formula` (e.g., plm) counts its parts, not its sides
    f <- unclass(f)
    if (length(f) != 3L) {
        return(dv_plot)
    }
    lhs <- f[[2L]]
    # brms addition terms: y | trials(n)
    if (is.call(lhs) && identical(lhs[[1L]], as.name("|"))) {
        lhs <- lhs[[2L]]
    }
    if (!is.name(lhs) || !as.character(lhs) %in% colnames(mfx@modeldata)) {
        return(NULL)
    }
    as.character(lhs)
}
