get_unique_index <- function(x, term_only = FALSE) {
    idx <- c("term", "contrast", grep("^contrast_", colnames(x), value = TRUE))
    idx <- intersect(unique(idx), colnames(x))
    if (length(idx) == 0) {
        return(NULL)
    }
    if (length(idx) == 1) {
        return(x[[idx]])
    }
    out <- x[, idx, drop = FALSE]
    for (i in ncol(out):2) {
        if (length(unique(out[[i]])) == 1) {
            out[[i]] <- NULL
        }
    }
    out <- do.call(paste, c(as.list(out), sep = ", "))
    return(out)
}


warn_once <- function(msg, id) {
    if (!isTRUE(getOption(id, default = TRUE)) || !isTRUE(getOption("marginaleffects_safe", default = TRUE))) {
        return(invisible())
    }
    msg <- paste(msg, "This warning appears once per session.")
    # warn_sprintf(msg, call. = FALSE)
    warning(msg, call. = FALSE)
    opts <- list(FALSE)
    names(opts) <- id
    options(opts)
}

main_marginaleffect_group <- function() {
    "main_marginaleffect"
}


drop_trivial_group <- function(x) {
    if ("group" %in% names(x) && all(x$group == main_marginaleffect_group())) {
        x$group <- NULL
    }
    return(x)
}


sanitize_inferences_method <- function(vcov) {
    methods <- c("rsample", "boot", "fwb", "simulation")
    if (isTRUE(checkmate::check_choice(vcov, methods))) {
        list(vcov = FALSE, method = vcov)
    } else {
        list(vcov = vcov, method = NULL)
    }
}


# Issue #1810: `f(model, vcov = "boot", R = 7)` is evaluated as
# `inferences(f(model, vcov = FALSE), method = "boot", R = 7)`. `R`,
# `conf_type`, and `data_train` are arguments of `inferences()`. Left in `...`,
# they would be sent to the prediction function in every replicate.
#
# Called at the top of `predictions()` and `comparisons()`. Returns `NULL` when
# `vcov` is not a shorthand. Multiple imputation models are left alone:
# `process_imputation()` evaluates the call again for each imputed dataset, and
# the shorthand is applied there.
inferences_shorthand <- function(vcov, model) {
    methods <- c("rsample", "boot", "fwb", "simulation")
    if (!isTRUE(checkmate::check_choice(vcov, methods)) || inherits(model, c("mira", "amest"))) {
        return(NULL)
    }

    # the call to `predictions()` or `comparisons()`, and the frame it came from
    env <- parent.frame(2L)
    call <- match.call(sys.function(sys.parent()), sys.call(sys.parent()), envir = env)

    nms <- intersect(names(call), c("R", "conf_type", "data_train"))
    args <- lapply(stats::setNames(nms, nms), function(n) eval(call[[n]], env))
    for (n in nms) {
        call[[n]] <- NULL
    }
    call[["vcov"]] <- FALSE
    out <- eval(call, env)
    out <- do.call(inferences, c(list(x = out, method = vcov), args))

    # `refit()` evaluates the stored call: keep the request to resample
    mfx <- attr(out, "marginaleffects")
    mfx@call[["vcov"]] <- vcov
    attr(out, "marginaleffects") <- mfx
    return(out)
}


finalize_estimates <- function(
    out,
    mfx,
    by,
    transform,
    equivalence,
    class_name,
    inferences_method = NULL,
    drop_group = FALSE,
    conf_int = TRUE,
    pre_transform = NULL,
    ...) {
    if (isTRUE(conf_int)) {
        out <- get_ci(out, mfx)
    }

    out <- sort_columns(out, mfx@newdata, by)
    out <- equivalence(out, equivalence = equivalence, df = mfx@df, draws = mfx@draws, ...)
    estimate_pre_transform <- out[["estimate"]]
    out <- backtransform(out, transform = pre_transform, draws = mfx@draws)
    mfx <- update_unconditional_vcov_transform(mfx, estimate_pre_transform, pre_transform)
    mfx <- update_jacobian_transform(mfx, estimate_pre_transform, pre_transform)
    # the second transform applies to draws already on the pre_transform scale
    if (!is.null(transform_function(pre_transform))) {
        mfx@draws <- attr(out, "posterior_draws")
    }

    estimate_pre_transform <- out[["estimate"]]
    out <- backtransform(out, transform = transform, draws = mfx@draws)
    mfx <- update_unconditional_vcov_transform(mfx, estimate_pre_transform, transform)
    mfx <- update_jacobian_transform(mfx, estimate_pre_transform, transform)

    new_draws <- attr(out, "posterior_draws")
    if (!is.null(new_draws)) {
        mfx@draws <- new_draws
    }

    out[["marginaleffects_wts_internal"]] <- NULL
    out <- drop_modeldata_rowid(out)
    data.table::setDF(out)
    class(out) <- c(class_name, class(out))

    if (inherits(mfx@model, "brmsfit")) {
        insight::check_if_installed("brms")
        mfx@draws_chains <- brms::nchains(mfx@model)
    }

    out <- add_attributes(out, mfx)
    out <- prune_attributes(out)

    if (isTRUE(drop_group)) {
        out <- drop_trivial_group(out)
    }
    out <- set_row_keys(out)

    if (!is.null(inferences_method)) {
        out <- inferences(out, method = inferences_method)
    }

    return(out)
}


# Cross join a list of data tables
# Source: https://github.com/Rdatatable/data.table/issues/1717#issuecomment-545758165
cjdt <- function(dtlist) {
    Reduce(
        function(DT1, DT2) cbind(DT1, DT2[rep(seq_len(.N), each = nrow(DT1))]),
        dtlist
    )
}


as_data_table_select <- function(x, cols) {
    if (data.table::is.data.table(x)) {
        x[, ..cols]
    } else {
        data.table::as.data.table(x[, cols, drop = FALSE])
    }
}


merge_original_data <- function(
    out,
    original,
    by = FALSE,
    keys = "rowid",
    payload = NULL,
    deduplicate = FALSE,
    unit_level_only = TRUE) {
    # Aggregated results do not map one-to-one to the original data.
    if (isTRUE(unit_level_only) && !isFALSE(by)) {
        return(out)
    }

    if (is.null(payload)) {
        payload <- setdiff(colnames(original), colnames(out))
    } else {
        payload <- setdiff(payload, colnames(out))
    }
    payload <- intersect(payload, colnames(original))
    if (length(payload) == 0) {
        return(out)
    }

    cols <- intersect(unique(c(keys, payload)), colnames(original))
    tmp <- as_data_table_select(original, cols)
    bycols <- intersect(colnames(tmp), colnames(out))
    if (!"rowid" %in% bycols || length(bycols) == 0) {
        return(out)
    }

    # Unit-level predictions usually preserve exact key order. Avoid a full
    # duplicate scan and join when the payload can be attached positionally.
    if (
        !isTRUE(deduplicate) &&
            nrow(out) == nrow(tmp) &&
            all(vapply(bycols, function(col) identical(out[[col]], tmp[[col]]), logical(1)))
    ) {
        return(cbind(out, tmp[, ..payload]))
    }

    if (isTRUE(deduplicate)) {
        idx <- duplicated(tmp, by = bycols)
        tmp <- tmp[!idx]
    } else if (anyDuplicated(tmp, by = bycols) > 0) {
        if ("rowid" %in% bycols && nrow(tmp) != nrow(out)) {
            tmp <- tmp[rowid %in% out[["rowid"]]]
        }
        outkeys <- as_data_table_select(out, bycols)
        tmpkeys <- tmp[, ..bycols]
        if (nrow(outkeys) == nrow(tmpkeys) &&
            isTRUE(all.equal(outkeys, tmpkeys, check.attributes = FALSE))) {
            return(cbind(out, tmp[, ..payload]))
        }
        return(out)
    }

    merge(out, tmp, all.x = TRUE, by = bycols, sort = FALSE)
}

# faster than all(x %in% 0:1)
is_binary <- function(x) {
    isTRUE(checkmate::check_integerish(
        x,
        null.ok = TRUE,
        upper = 1,
        lower = 0,
        any.missing = TRUE,
        all.missing = FALSE
    ))
}


sub_named_vector <- function(x, y) {
    # issue 1005
    xlab <- gsub("^`|`$", "", names(x))
    ylab <- gsub("^`|`$", "", names(y))

    idx <- match(ylab, xlab)
    if (length(stats::na.omit(idx)) > 0) {
        x[stats::na.omit(idx)] <- y[!is.na(idx)]
    } else if (length(y) == length(x)) {
        return(y)
    } else {
        stop(
            "set_coef() substitution error. Please report on Github with a reproducible example: https://github.com/vincentarelbundock/marginaleffects/issues",
            call. = FALSE
        )
    }

    return(x)
}


group_to_factor <- function(group, model) {
    dv <- try(insight::get_response(model), silent = TRUE)
    if (inherits(dv, "factor")) {
        if (length(unique(group)) == nlevels(dv)) {
            group <- factor(group, levels(dv))
        }
    }
    return(group)
}


...get <- function(x, ifnotfound = NULL) {
    eval(
        quote(
            if (!anyNA(.m1 <- match(.x, ...names())) && !is.null(.m2 <- ...elt(.m1))) {
                .m2
            } else {
                .ifnotfound
            }),
        pairlist(.x = x[1L], .ifnotfound = ifnotfound),
        parent.frame(1L)
    )
}


stop_deprecate <- function(old, new = NULL) {
    if (is.null(new)) {
        msg <- sprintf("The `%s` argument is not supported.", old)
    } else {
        msg <- sprintf("The `%s` argument is not supported. Please use `%s` instead.", old, new)
    }
    stop(msg, call. = FALSE)
}


stop_sprintf <- function(msg, ...) {
    dots <- list(...)
    if (length(dots) > 0) {
        msg <- sprintf(msg, ...)
    }
    stop(msg, call. = FALSE)
}


warn_sprintf <- function(msg, ...) {
    if (!isTRUE(getOption("marginaleffects_safe", default = TRUE))) {
        return(invisible())
    }
    dots <- list(...)
    if (length(dots) > 0) {
        msg <- sprintf(msg, ...)
    }
    warning(msg, call. = FALSE)
}


# Like do.call() but avoids inlining argument values into the call expression.
# When do.call(fn, list(huge_model, huge_data)) errors, R stores the entire
# inlined data in sys.calls(), and IDEs (RStudio/Positron) try to deparse it,
# causing multi-minute hangs. This builds a call with symbol references instead.
# See: https://github.com/vincentarelbundock/marginaleffects/issues/1663
do_call <- function(what, args) {
    call_env <- new.env(parent = parent.frame())
    call_env[[".what"]] <- what
    arg_names <- names(args) %||% rep("", length(args))
    call_list <- vector("list", length(args) + 1L)
    call_list[[1L]] <- as.symbol(".what")
    for (i in seq_along(args)) {
        sym_name <- sprintf(".arg%d", i)
        call_env[[sym_name]] <- args[[i]]
        call_list[[i + 1L]] <- as.symbol(sym_name)
    }
    names(call_list) <- c("", arg_names)
    eval(as.call(call_list), call_env)
}


# Columns that identify what each row estimates. Combining estimates by
# position (pooling imputations, bootstrap draws) is valid only if these are
# identical across fits. Numeric grid values are excluded on purpose: means or
# quantiles legitimately change across resamples. A grid which holds every
# observed value of a variable holds its levels, and these are kept.
estimate_row_keys <- function(x) {
    mfx <- attr(x, "marginaleffects", exact = TRUE)
    by <- positions <- NULL
    if (!is.null(mfx)) {
        # a numeric grid variable (e.g., `variables = list(x = "threenum")`)
        # holds positions on the grid, not groups of observations
        grid <- mfx@variable_names_datagrid
        if (identical(mfx@calling_function, "predictions")) {
            grid <- c(grid, names(mfx@variables))
        }
        by <- mfx@variable_names_by
        position <- vapply(
            by,
            function(v) {
                v %in% grid && is.numeric(x[[v]]) && !setequal(x[[v]], stats::na.omit(mfx@modeldata[[v]]))
            },
            logical(1)
        )
        positions <- by[position]
        by <- by[!position]
    }
    cols <- c(
        "rowid", "rowidcf", "term", "contrast", "group", "hypothesis",
        grep("^contrast_", colnames(x), value = TRUE),
        by
    )
    values <- function(cols) {
        lapply(as.data.frame(x)[intersect(unique(cols), colnames(x))], as.character)
    }
    # `grid` holds the positions: see same_row_keys()
    list(nrow = nrow(x), keys = values(cols), grid = values(positions))
}


# Two fits estimate the same rows when they hold as many rows and the same
# keys. A numeric grid variable can be a key in one fit only (e.g., a fixed
# grid, and a resample which lacks one of its values): the other fit must then
# hold the same values.
same_row_keys <- function(a, b) {
    keys <- function(x, other) {
        cols <- setdiff(intersect(names(x$grid), names(other$keys)), names(x$keys))
        c(x$keys, x$grid[cols])
    }
    keys_a <- keys(a, b)
    keys_b <- keys(b, a)
    identical(a$nrow, b$nrow) &&
        setequal(names(keys_a), names(keys_b)) &&
        identical(keys_a[names(keys_b)], keys_b)
}


# Issue #1803: boot::boot() silently recycles a shorter statistic vector, and
# other bootstrap paths align draws by position. Stop when a resample returns
# different estimands (e.g., a `by` group absent from the resample).
check_bootstrap_rows <- function(result, expected) {
    if (!same_row_keys(estimate_row_keys(result), expected)) {
        stop_sprintf(paste(
            "A bootstrap resample returned different estimates or a different",
            "row order from the original data. This can happen when a group is",
            "absent from a resample. Ensure that every resample returns the same",
            "estimands in the same order, or use another inference method."
        ))
    }
    result
}
