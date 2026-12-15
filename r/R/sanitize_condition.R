condition_shortcuts <- function(x, tr, name) {
    # Issue #1803: the shortcuts summarize a numeric distribution
    if (!is.numeric(x)) {
        stop_sprintf(
            'The "%s" shortcut requires a numeric variable, but `%s` is of class %s. Supply the values explicitly instead.',
            tr,
            name,
            toString(class(x))
        )
    }
    if (identical(tr, "threenum")) {
        m <- mean(x, na.rm = TRUE)
        s <- stats::sd(x, na.rm = TRUE)
        out <- c(m - s, m, m + s)
    } else if (identical(tr, "fivenum")) {
        out <- stats::fivenum(x, na.rm = TRUE)
    } else if (identical(tr, "minmax")) {
        out <- c(
            min(x, na.rm = TRUE),
            max(x, na.rm = TRUE)
        )
    } else if (identical(tr, "quartile")) {
        out <- stats::quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
    }
    return(out)
}


sanitize_condition <- function(mfx, condition) {
    dat <- mfx@modeldata
    # allow multiple conditions and/or effects
    checkmate::assert(
        checkmate::check_character(condition, min.len = 1, max.len = 4),
        checkmate::check_list(condition, min.len = 1, max.len = 4)
    )

    # c("a", "b") or list("a", "b") -> named list of NULLs
    flag1 <- isTRUE(checkmate::check_character(condition))
    flag2 <- isTRUE(checkmate::check_list(condition, names = "unnamed")) &&
        all(sapply(condition, function(x) isTRUE(checkmate::check_string(x))))
    if (flag1 || flag2) {
        condition <- stats::setNames(
            rep(list(NULL), length(condition)),
            unlist(condition)
        )
    }

    # validity of the list
    for (i in seq_along(condition)) {
        if (identical(names(condition)[i], "")) {
            if (!isTRUE(checkmate::check_character(condition[[i]], len = 1))) {
                msg <- "The `condition` argument must be a character vector or a named list."
                stop_sprintf(msg)
            } else {
                names(condition)[i] <- condition[[i]]
                tmp <- stats::setNames(list(NULL), names(condition)[i])
                condition <- utils::modifyList(condition, tmp, keep.null = TRUE)
            }
        }
    }

    if (!all(names(condition) %in% c(colnames(dat), "group"))) {
        msg <- sprintf(
            "Entries in the `condition` argument must be element of: %s",
            toString(colnames(dat))
        )
        stop_sprintf(msg)
    }

    # Only the x axis and color have distinct defaults. Keep the color
    # shortcut in condition so plot_preprocess() can label its levels.
    at_list <- list()
    shortcuts <- c("threenum", "fivenum", "minmax", "quartile")
    for (i in seq_along(condition)) {
        name <- names(condition)[[i]]
        x <- dat[[name]]
        value <- condition[[i]]
        if (is.null(value)) {
            if (i == 1L) {
                if (check_variable_class(mfx, name, "binary")) {
                    value <- 0:1
                } else if (is.numeric(x) && !check_variable_class(mfx, name, "categorical")) {
                    value <- seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 50)
                } else {
                    value <- factor(unique(x))
                }
            } else if (i == 2L && name %in% names(dat)) {
                value <- if (check_variable_class(mfx, name, "binary")) {
                    0:1
                } else if (is.numeric(x)) {
                    "fivenum"
                } else {
                    unique(x)
                }
                condition[[i]] <- value
            } else {
                value <- if (is.numeric(x)) stats::fivenum(x) else unique(x)
            }
        }
        if (isTRUE(checkmate::check_choice(condition[[i]], shortcuts))) {
            value <- condition_shortcuts(x, condition[[i]], name)
        }
        at_list[[name]] <- value
    }

    # Only condition columns enter the grid. Learners without formula
    # metadata need all columns of the supplied data.
    if (!inherits(mfx@model, c("Learner", "model_fit", "workflow"))) {
        at_list[["model"]] <- mfx@model
    }
    at_list[["newdata"]] <- dat

    # create data
    nd <- do.call("datagrid", at_list)

    list(
        newdata = nd,
        condition = condition,
        # Issue #1803: the shortcut values before de-duplication, so plot
        # labels can follow the original positions when values are tied.
        "shortcut_values" = at_list[intersect(names(condition), names(at_list))]
    )
}
