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


finalize_estimates <- function(
    out,
    mfx,
    by,
    transform,
    equivalence,
    class_name,
    drop_group = FALSE,
    conf_int = TRUE,
    pre_transform = NULL,
    ...,
    .source = NULL, .plan = NULL, .unconditional = FALSE) {
    rowid_name <- NULL
    transforms <- list(pre_transform, transform)
    mfx <- simulation_replay_store(
        mfx,
        .plan,
        transforms = transforms,
        enabled = settings_equal("marginaleffects_capture_simulation_replay", TRUE)
    )

    if (isTRUE(conf_int)) {
        out <- get_ci(out, mfx)
    }

    # Only the public result needs a generated observation identifier.
    if (!is.null(.source)) {
        if ("rowid" %in% names(out)) {
            rowid_name <- utils::tail(make.unique(c(names(out), "rowid_predictor")), 1L)
            data.table::setnames(out, "rowid", rowid_name)
        }
        out[["rowid"]] <- .source
    }
    # Preserve the prediction grid's column order even when the stored
    # reference data omit the model's factor padding.
    out <- sort_columns(out, .plan$predict_args$newdata %||% mfx@newdata, by)
    out <- equivalence(out, equivalence = equivalence, df = mfx@df, draws = mfx@draws, ...)

    # Only the inverse link is known to act elementwise. Each transform
    # consumes the estimates and posterior draws from the previous scale.
    draws <- mfx@draws
    for (i in seq_along(transforms)) {
        step <- transform_function(transforms[[i]])
        if (is.null(step)) next
        before <- out[["estimate"]]
        out <- backtransform(out, transform = step, draws = draws)
        if (.unconditional) mfx <- update_unconditional_vcov_transform(mfx, before, step, elementwise = i == 1L)
        if (!is.null(mfx@jacobian)) {
            # Defer ordinary Jacobians until requested. Unconditional
            # covariance is already on the new scale, but still needs validation.
            record <- list(estimate = before, value = out[["estimate"]], transform = step,
                elementwise = i == 1L, applied = .unconditional)
            mfx@jacobian_transform <- c(mfx@jacobian_transform, list(record))
        }
        draws <- attr(out, "posterior_draws")
    }
    # Models can attach draws directly even when no transformation runs.
    mfx@draws <- attr(out, "posterior_draws") %||% draws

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
    out <- set_row_keys(out, .source)
    attr(out, "marginaleffects_rowid_name") <- rowid_name

    return(out)
}


# Each named output replaces columns in the same reference data. An empty
# substitution keeps the reference unchanged. Scenario values vary slowly:
# each scenario applies to all observations in their original order.
intervention_grid <- function(reference, substitutions = list(newdata = character()), values = list()) {
    rows <- NULL
    scenarios <- nrow(values)
    if (!is.null(scenarios)) {
        index <- rep(seq_len(scenarios), each = nrow(reference))
        values <- values[index]
        # A full set of appended columns can recycle the background in
        # cbind without allocating another expanded copy of the reference.
        if (length(substitutions) == 1L && identical(substitutions$newdata, names(values))) {
            return(list(grids = list(newdata = cbind(reference, values))))
        }
        if (scenarios != 1L) {
            rows <- rep.int(seq_len(nrow(reference)), scenarios)
            reference <- reference[rows]
        }
    }
    grids <- lapply(substitutions, function(columns) {
        out <- reference
        for (name in names(columns)) out[[name]] <- values[[columns[[name]]]]
        out
    })
    list(grids = grids, rows = rows)
}


scenario_grid <- function(reference, values) {
    intervention_grid(reference, list(newdata = names(values)), values)$grids$newdata
}


as_data_table_select <- function(x, cols) {
    if (data.table::is.data.table(x)) {
        x[, ..cols]
    } else {
        data.table::as.data.table(x[, cols, drop = FALSE])
    }
}


# Carry only the source columns required before grouping and hypotheses.
row_metadata_columns <- function(by, source, grid_vars = NULL) {
    groups <- if (is.character(by)) by else if (is.data.frame(by)) {
        setdiff(intersect(names(source), names(by)), "by")
    }
    unique(c("rowidcf", "marginaleffects_wts_internal", groups, grid_vars))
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


group_to_factor <- function(group, model, n = length(group)) {
    dv <- try(insight::get_response(model), silent = TRUE)
    if (inherits(dv, "factor")) {
        if (is.null(group) && n == nlevels(dv)) group <- levels(dv)
        if (setequal(group, levels(dv))) group <- factor(group, levels(dv))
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


# Across fits, observed levels and fixed grid values identify rows by value.
# Numeric summaries identify rows by their positions before sorting or
# collapsing ties. Keep their displayed values too for within-fit checks.
estimate_row_keys <- function(x) {
    mfx <- attr(x, "marginaleffects", exact = TRUE)
    by <- summaries <- NULL
    if (!is.null(mfx)) {
        by <- mfx@variable_names_by
        summaries <- attr(mfx@newdata, "marginaleffects_grid_summaries", exact = TRUE)
    }
    grid <- intersect(intersect(by, names(summaries)), names(x))
    positions <- list()
    for (v in grid) positions[[v]] <- summary_row_positions(x, v, summaries[[v]])
    cols <- c(
        "rowidcf", "term", "contrast", "group", "hypothesis",
        grep("^contrast_", colnames(x), value = TRUE),
        setdiff(by, grid)
    )
    values <- function(cols) {
        lapply(as.data.frame(x)[intersect(unique(cols), colnames(x))], as.character)
    }
    list(nrow = nrow(x), keys = values(cols), grid = values(grid),
        positions = positions, source = result_rows(x))
}


summary_row_positions <- function(x, variable, values) {
    groups <- attr(values, "groups")
    if (is.null(groups)) {
        return(list(ties = match(values, values), index = match(x[[variable]], values)))
    }
    by <- names(groups[[1L]])
    if (!all(by %in% names(x))) {
        # Pooling over groups can combine summary positions across strata.
        return(summary_row_positions(x, variable, unlist(values, use.names = FALSE)))
    }
    labels <- data.table::rbindlist(groups)
    observed <- as.data.frame(x)[by]
    rows <- labels[observed, on = by, which = TRUE]
    index <- integer(nrow(x))
    indices <- split(seq_along(rows), rows)
    for (i in names(indices)) {
        idx <- indices[[i]]
        index[idx] <- match(x[[variable]][idx], values[[as.integer(i)]])
    }
    list(ties = lapply(values, function(v) match(v, v)), index = index)
}


same_row_keys <- function(a, b) {
    identical(a$nrow, b$nrow) && identical(a$source, b$source) &&
        setequal(names(a$keys), names(b$keys)) &&
        identical(a$keys[names(b$keys)], b$keys) &&
        setequal(names(a$positions), names(b$positions)) &&
        identical(a$positions[names(b$positions)], b$positions)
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
