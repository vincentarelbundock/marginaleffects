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
    if (isTRUE(v_color %in% colnames(dat))) {
        dat[[v_color]] <- factor(dat[[v_color]])
    }
    if (isTRUE(v_facet_1 %in% colnames(dat))) {
        dat[[v_facet_1]] <- factor(dat[[v_facet_1]])
    }
    if (isTRUE(v_facet_2 %in% colnames(dat))) {
        dat[[v_facet_2]] <- factor(dat[[v_facet_2]])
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
    type = NULL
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

    # Issue #1803: observed points and the y-rug must be on the scale of the
    # predictions. See plot_points_response().
    dat_points <- mfx@modeldata
    y_rug <- isTRUE(rug) && !is.null(dv_plot) &&
        !check_variable_class(mfx, dv, "categorical")
    if ((points > 0 || y_rug) && !is.null(dat_points)) {
        resp <- plot_points_response(mfx, dat_points, dv_plot, transform, type)
        if (is.null(resp)) {
            warn_sprintf(
                "The observed responses were omitted from the plot because they could not be shown on the scale of the predictions."
            )
            points <- 0
            y_rug <- FALSE
        } else {
            dv_plot <- ".marginaleffects_points_response"
            dat_points[[dv_plot]] <- resp
        }
    }

    p <- ggplot2::ggplot(data = dat)

    if (
        points > 0 &&
            !x_is_discrete &&
            !check_variable_class(mfx, dv, "categorical")
    ) {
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
        p <- p + ggplot2::geom_rug(data = mfx@modeldata, ggplot2::aes(x = .data[[v_x]]))
        if (isTRUE(y_rug)) {
            p <- p +
                ggplot2::geom_rug(data = dat_points, ggplot2::aes(y = .data[[dv_plot]]))
        }
    }

    aes_args <- list(
        x = substitute(.data[[v_x]]),
        y = substitute(estimate)
    )

    if ("conf.low" %in% colnames(dat)) {
        aes_args$ymin <- substitute(conf.low)
        aes_args$ymax <- substitute(conf.high)
    }

    aes_args_ribbon <- aes_args
    aes_args_ribbon$fill <- aes_args$color
    aes_args_ribbon$color <- NULL

    # discrete x-axis
    if (x_is_discrete) {
        if (!is.null(v_color)) {
            if (gray) {
                aes_args$shape <- substitute(.data[[v_color]])
            } else {
                aes_args$color <- substitute(.data[[v_color]])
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
        if (!is.null(v_color)) {
            if (gray) {
                aes_args$linetype <- substitute(.data[[v_color]])
                aes_args_ribbon$linetype <- substitute(.data[[v_color]])
            } else {
                aes_args$color <- substitute(.data[[v_color]])
                aes_args_ribbon$fill <- substitute(.data[[v_color]])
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


# Issue #1803: the observed response on the scale of the predictions, or NULL
# when that scale cannot be matched:
# * a `transform` or a link-scale prediction with a non-identity link changes
#   the scale, so the observed values cannot be compared;
# * a transformed response such as log(mpg) uses the modeled response, taken
#   from the stored model frame when it is aligned (data-dependent transforms
#   like scale() must not be recomputed), otherwise by evaluating the formula;
# * a two-column binomial response cbind(s, f) uses the proportion s / (s + f).
plot_points_response <- function(mfx, dat_points, dv, transform = NULL, type = NULL) {
    if (!is.null(transform)) {
        return(NULL)
    }
    # prediction types on the scale of the (mean) response; auxiliary scales
    # such as zero-inflation probabilities or dispersion are not comparable
    mean_types <- c(
        "response", "invlink(link)", "link", "lp", "linear.predictor",
        "conditional", "prediction", "expected", "mean", "fitted", "epred",
        "average", "numeric"
    )
    if (!is.null(type) && !type %in% mean_types) {
        return(NULL)
    }
    if (isTRUE(grepl("link", type)) && !isTRUE(grepl("invlink", type))) {
        link <- tryCatch(stats::family(mfx@model)$link, error = function(e) NULL)
        if (!identical(link, "identity")) {
            return(NULL)
        }
    }
    n <- nrow(dat_points)
    f <- tryCatch(stats::formula(mfx@model), error = function(e) NULL)
    if (inherits(f, "brmsformula")) {
        f <- f$formula
    }
    lhs <- if (!is.null(f) && length(f) == 3L) f[[2L]] else NULL
    if (!is.call(lhs)) {
        return(dat_points[[dv]])
    }
    y <- NULL
    mf <- tryCatch(mfx@model[["model"]], error = function(e) NULL)
    # the stored model frame must match the rows of modeldata, in order
    if (is.data.frame(mf) && nrow(mf) == n && identical(row.names(mf), row.names(dat_points))) {
        y <- tryCatch(stats::model.response(mf), error = function(e) NULL)
    }
    if (is.null(y)) {
        y <- tryCatch(
            eval(lhs, as.data.frame(dat_points), environment(f)),
            error = function(e) NULL
        )
    }
    family <- tryCatch(stats::family(mfx@model)$family, error = function(e) NULL)
    binomial <- isTRUE(family %in% c("binomial", "quasibinomial"))
    if (binomial && is.matrix(y) && identical(lhs[[1L]], as.name("cbind")) && ncol(y) == 2L) {
        total <- y[, 1] + y[, 2]
        y <- ifelse(total > 0, y[, 1] / total, NA_real_)
    }
    if (is.matrix(y) && ncol(y) == 1L) {
        y <- drop(y)
    }
    if (!is.numeric(y) || is.matrix(y) || length(y) != n) {
        return(NULL)
    }
    as.vector(y)
}
