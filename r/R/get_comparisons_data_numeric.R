get_comparisons_data_numeric <- function(
    newdata,
    variable,
    modeldata,
    ...) {
    h <- variable[["eps"]]

    x <- newdata[[variable$name]]
    xmd <- modeldata[[variable$name]]

    make_label <- function(lab, val) {
        if (identical(lab, "custom")) {
            return(lab)
        }
        args <- append(list(lab), as.list(val))
        out <- tryCatch(
            do.call("sprintf", args),
            error = function(e) lab
        )
        return(out)
    }

    shape <- variable$shape
    if (shape == "manual") {
        tmp <- resolve_lo_hi(variable$value, variable$name)
        low <- tmp$lo
        high <- tmp$hi
        lab <- "manual"
    } else if (shape == "slope") {
        low <- x - h / 2
        high <- x + h / 2
        lab <- variable$label

        # contrast_label is designed for categorical predictors
        # numeric contrasts first
    } else if (shape == "increment") {
        direction <- getOption(
            "marginaleffects_contrast_direction",
            default = "forward"
        )
        if (isTRUE(direction == "center")) {
            low <- x - variable$value / 2
            high <- x + variable$value / 2
        } else if (isTRUE(direction == "backward")) {
            low <- x - variable$value
            high <- x
        } else {
            low <- x
            high <- x + variable$value
        }

        # wrap in parentheses, unless mean() because there are already parentheses
        # important to display ratios of x+1, etc.
        # label should not be `(mpg+1) - mpg` because that is misleading for centered contrast
        if (!isTRUE(grepl("mean", variable$label))) {
            lab <- sprintf("+%s", variable$value)
        } else {
            lab <- sprintf("mean(+%s)", variable$value)
        }
    } else if (shape == "pair") {
        variable$value <- sort(variable$value)
        low <- variable$value[1]
        high <- variable$value[2]
        lab <- make_label(variable$label, rev(variable$value))

        # character contrasts
    } else if (shape %in% c("sd", "2sd", "iqr", "minmax")) {
        bounds <- if (shape %in% c("sd", "2sd") && !is.numeric(xmd)) {
            c(NA_real_, NA_real_)
        } else {
            numeric_shortcut_values(shape, xmd)
        }
        low <- bounds[1]
        high <- bounds[2]
        lab <- switch(shape,
            sd = c("x + sd/2", "x - sd/2"),
            "2sd" = c("x + sd", "x - sd"),
            iqr = c("Q3", "Q1"),
            minmax = c("Max", "Min")
        )
        if (shape %in% c("sd", "2sd") && !isTRUE(grepl("mean", variable$label))) {
            lab <- sprintf("(%s)", lab)
        }
        lab <- make_label(variable$label, lab)
    } else if (shape == "custom") {
        tmp <- variable$value(x)
        if (!inherits(tmp, "data.frame") || nrow(tmp) != length(x)) {
            stop_sprintf(
                "The function supplied for `%s` in the `variables` argument must return a data frame with one row per observation and two columns (`lo`/`hi`).",
                variable$name
            )
        }
        tmp <- resolve_lo_hi(tmp, variable$name)
        low <- tmp$lo
        high <- tmp$hi
        lab <- "custom"
    }

    list(lo = low, hi = high, lab = lab)
}
