#' (EXPERIMENTAL) Bootstrap, Conformal, and Simulation-Based Inference
#'
#' @description
#' Warning: This function is experimental. It may be renamed, the user interface may change, or the functionality may migrate to arguments in other `marginaleffects` functions.
#'
#' Apply this function to a `marginaleffects` object to change the inferential method used to compute uncertainty estimates.
#'
#' @param x Object produced by one of the core `marginaleffects` functions, or a data frame suitable for the function supplied to the `estimator` argument.
#' @param method String
#' + "delta": delta method standard errors
#' + "boot" package
#' + "fwb": fractional weighted bootstrap
#' + "rsample" package
#' + "simulation" from a multivariate normal distribution (Krinsky & Robb, 1986)
#' + "conformal_split": prediction intervals using split conformal prediction (see Angelopoulos & Bates, 2022)
#' + "conformal_cv+": prediction intervals using CV+ conformal prediction (see Barber et al., 2021). Each of the `R` fold models predicts the test points, so intervals need not be symmetric around `estimate`. For classification with `conformal_score = "softmax"`, prediction sets follow Romano, Sesia & Candès (2020).
#' + "conformal_full": prediction intervals using full conformal prediction (see Lei et al., 2018). **Warning**: This method is computationally expensive and typically much slower than split or CV+ methods.
#' + "conformal_quantile": prediction intervals using full conformal prediction (see Romano et al., 2020).
#' @param R Number of resamples, simulations, or cross-validation folds. For `method = "conformal_cv+"`, `R` is the number of folds, between 2 and 25, with a default of 10.
#' @param conf_type String: type of bootstrap interval to construct.
#' + `boot`: "perc", "norm", "basic", or "bca"
#' + `fwb`: "perc", "norm", "wald", "basic", "bc", or "bca"
#' + `rsample`: "perc" or "bca"
#' + `simulation`: "perc" or "wald"
#' @param data_train Data frame used to train/fit the model. If `NULL`, `marginaleffects` tries to extract the data from the original model object. Test data are inferred directly from the `newdata` supplied to the originating `marginaleffects` call (e.g., `predictions()`).
#' @param data_test Data frame make out of sample prediction. Only used for conformal inference. If `NULL`, the data frame supplied to `newdata` in the original `marginaleffects` call is used.
#' @param data_calib Data frame used for calibration in split conformal prediction.
#' @param conformal_score String. Warning: The `type` argument in `predictions()` must generate predictions which are on the same scale as the outcome variable. Typically, this means that `type` must be "response" or "probs".
#'   + "residual_abs" or "residual_sq" for regression tasks (numeric outcome)
#'   + "softmax" for classification tasks (when `predictions()` returns a `group` columns, such as multinomial or ordinal logit models.
#' @param estimator Function that accepts a data frame, fits a model, applies a `marginaleffects` function, and returns the object. Only supported with `method = "rsample"` or `method = "boot"`. When `method = "rsample"`, the output must include a "term" column. This is not always the case for `predictions()`, in which case users may have to create the column manually. Every resample must return the same estimands in the same order as the original data (e.g., every `by` group must be present in every resample); otherwise `inferences()` stops with an error.
#' @param ...
#' + If `method = "boot"`, additional arguments are passed to `boot::boot()`.
#' + If `method = "fwb"`, additional arguments are passed to `fwb::fwb()`.
#' + If `method = "rsample"`, additional arguments are passed to `rsample::bootstraps()`, unless the user supplies a `group` argument, in which case all arguments are passed to `rsample::group_bootstraps()`.
#' + If `method = "conformal_full"`, additional arguments control the optimization process:
#'   - `var_multiplier`: multiplier for initial search bounds (default: 10)
#'   - `max_iter`: maximum iterations for root finding (default: 100)
#'   - `tolerance`: tolerance for root finding convergence (default: `.Machine$double.eps^0.25`)
#' + If `method = "conformal_quantile"`, additional arguments are passed to `quantregForest::quantregForest()` for fitting the quantile regression forest (e.g., `ntree`, `mtry`, `nodesize`, `nthreads`).
#' + Additional arguments are ignored for other conformal methods (`conformal_split`, `conformal_cv+`).
#' @details
#' When `method = "simulation"`, we conduct simulation-based inference following the method discussed in Krinsky & Robb (1986):
#' 1. Draw `R` sets of simulated coefficients from a multivariate normal distribution with mean equal to the original model's estimated coefficients and variance equal to the model's variance-covariance matrix (classical, "HC3", or other).
#' 2. Use the `R` sets of coefficients to compute `R` sets of estimands: predictions, comparisons, slopes, or hypotheses.
#' 3. Take quantiles of the resulting distribution of estimands to obtain a confidence interval (when `conf_type = "perc"`) and the standard deviation of simulated estimates to estimate the standard error (which is used for a Z-test and Wald confidence intervals when `conf_type = "wald"`).
#'
#' When `method = "fwb"`, drawn weights are supplied to the model fitting function's `weights` argument; if the model doesn't accept non-integer weights, this method should not be used. If weights were included in the original model fit, they are extracted by [weights()] and multiplied by the drawn weights. When `newdata` holds rows of the data used to fit the model (the model data itself in any order, a subset of its rows, or a counterfactual grid), each row also gets its drawn weight when estimates are averaged: the drawn weights are supplied to the `wts` argument of the estimation function (e.g., `comparisons()`), multiplied by the user's `wts` if any. The model weights enter that averaging only when the user requests them with `wts`, as in the point estimate. When `newdata` holds other rows (e.g., a `datagrid()` of representative values), the model is refit with the drawn weights, but the averaging over `newdata` uses the user's `wts` only, and is treated as fixed. Model weights and `wts` are treated as fixed and known: they are not re-estimated in each bootstrap draw. When the weights were themselves estimated from the data (e.g., propensity score or matching weights), the intervals do not account for that estimation step.
#'
#' Warning: custom model classes are not supported by `inferences()` because they are not guaranteed to come with an appropriate `update()` method.
#'
#' @section References:
#'
#' Krinsky, I., and A. L. Robb. 1986. "On Approximating the Statistical Properties of Elasticities." Review of Economics and Statistics 68 (4): 715–9.
#'
#' King, Gary, Michael Tomz, and Jason Wittenberg. "Making the most of statistical analyses: Improving interpretation and presentation." American journal of political science (2000): 347-361
#'
#' Dowd, Bryan E., William H. Greene, and Edward C. Norton. "Computation of standard errors." Health services research 49.2 (2014): 731-750.
#'
#' Barber, Rina Foygel, Emmanuel J. Candès, Aaditya Ramdas, and Ryan J. Tibshirani. 2021. "Predictive Inference with the Jackknife+." Annals of Statistics 49 (1): 486–507. https://doi.org/10.1214/20-AOS1965.
#'
#' Romano, Yaniv, Matteo Sesia, and Emmanuel J. Candès. 2020. "Classification with Valid and Adaptive Coverage." Advances in Neural Information Processing Systems 33.
#'
#' Angelopoulos, Anastasios N., and Stephen Bates. 2022. "A Gentle Introduction to Conformal Prediction and Distribution-Free Uncertainty Quantification." arXiv. https://doi.org/10.48550/arXiv.2107.07511.
#'
#' Lei, Jing, Max G'Sell, Alessandro Rinaldo, Ryan J. Tibshirani, and Larry Wasserman. 2018. "Distribution-Free Predictive Inference for Regression." Journal of the American Statistical Association 113 (523): 1094–1111.
#'
#' Romano, Yaniv, Evan Patterson, and Emmanuel Candes. 2020. "Conformalized quantile regression." Advances in neural information processing systems 32.
#'
#' @template parallel
#' @return
#' A `marginaleffects` object with simulation or bootstrap resamples and objects attached.
#' @examples
#' \dontrun{
#' library(magrittr)
#' set.seed(1024)
#' mod <- lm(Sepal.Length ~ Sepal.Width * Species, data = iris)
#'
#' # bootstrap
#' avg_predictions(mod, by = "Species") %>%
#'     inferences(method = "boot")
#'
#' avg_predictions(mod, by = "Species") %>%
#'     inferences(method = "rsample")
#'
#' # Fractional (bayesian) bootstrap
#' avg_slopes(mod, by = "Species") %>%
#'     inferences(method = "fwb") %>%
#'     get_draws("rvar") %>%
#'     data.frame()
#'
#' # Simulation-based inference
#' slopes(mod) %>%
#'     inferences(method = "simulation") %>%
#'     head()
#'
#' # Two-step estimation procedure: Propensity score + G-Computation
#' lalonde <- get_dataset("lalonde")
#' estimator <- function(data) {
#'     # Step 1: Estimate propensity scores
#'     fit1 <- glm(treat ~ age + educ + race, family = binomial, data = data)
#'     ps <- predict(fit1, type = "response")
#'     # Step 2: Fit weighted outcome model
#'     m <- lm(re78 ~ treat * (re75 + age + educ + race),
#'         data = data, weight = ps
#'     )
#'     # Step 3: Compute average treatment effect by G-computation
#'     avg_comparisons(m, variables = "treat", wts = ps, vcov = FALSE)
#' }
#' inferences(lalonde, method = "rsample", estimator = estimator)
#' }
#' @export
inferences <- function(
    x,
    method,
    R = 1000,
    conf_type = "perc",
    data_train = NULL,
    data_test = NULL,
    data_calib = NULL,
    conformal_score = "residual_abs",
    estimator = NULL,
    ...) {
    dots <- list(...)

    # keep these alternative arguments forever because they are in the book
    if ("conformal_calibration" %in% names(dots)) {
        data_calib = dots[["conformal_calibration"]]
    }
    if ("conformal_train" %in% names(dots)) {
        data_train = dots[["conformal_train"]]
    }
    if ("conformal_test" %in% names(dots)) {
        data_test = dots[["conformal_test"]]
    }

    mfx <- attr(x, "marginaleffects")

    # dummy mfx for `estimator` and no marginaleffects object
    if (!inherits(mfx, "marginaleffects_internal")) {
        mfx <- new_marginaleffects_internal(NULL, call("predictions"))
        if (isTRUE(checkmate::check_data_frame(x))) {
            mfx@modeldata <- x
            mfx@modeldata_available <- TRUE
        } else {
            mfx@modeldata_available <- FALSE
        }
    }

    # supported classes
    supported_classes <- c("predictions", "comparisons", "slopes", "hypotheses")
    conf_level_mfx <- mfx
    if (is.null(estimator)) {
        has_supported_class <- any(vapply(
            supported_classes,
            function(cls) inherits(x, cls),
            logical(1)
        ))
        if (!has_supported_class) {
            msg <- "The `x` argument must be a `marginaleffects` object when supplying a function to the `estimator` argument."
            stop_sprintf(msg)
        }
    } else {
        x <- sanitize_estimator(x = x, estimator = estimator, method = method)
        conf_level_mfx <- attr(x, "marginaleffects")
    }

    # inherit conf_level from the original object
    conf_level <- conf_level_mfx@conf_level
    if (missing(R) && identical(method, "conformal_cv+")) {
        R <- 10
    }
    checkmate::assert_integerish(R, lower = 2)
    checkmate::assert_choice(
        method,
        choices = c(
            "delta",
            "boot",
            "fwb",
            "rsample",
            "simulation",
            "conformal_split",
            "conformal_cv+",
            "conformal_quantile",
            "conformal_full"
        )
    )

    # the bootstrap resamples the fitted rows, unless the user supplies data
    modeldata_rows <- FALSE
    if (is.null(data_train)) {
        if (!isTRUE(mfx@modeldata_available)) {
            checkmate::assert_data_frame(data_train, null.ok = FALSE)
        } else {
            data_train <- drop_modeldata_rowid(mfx@modeldata)
            modeldata_rows <- TRUE
        }
    }

    if (is.null(data_test)) {
        checkmate::assert_data_frame(mfx@newdata)
        data_test <- drop_modeldata_rowid(inferences_unpad(mfx@newdata))
    }

    # model-specific checks: `sanity_inferences_model()` methods
    sanity_inferences_model(mfx@model, method = method, data_train = data_train, estimator = estimator)

    # Issue #1501: `newdata` should only use the pre-evaluated `newdata` instead of bootstrapping datagrid()
    mfx <- attr(x, "marginaleffects")
    call_mfx <- mfx@call
    if (isTRUE(grepl("^Unconditional", mfx@vcov_type))) {
        stop_unconditional("inferences")
    }

    # Update call with pre-evaluated newdata if available
    if (!is.null(call_mfx)) {
        nd <- mfx@newdata
        if (method != "delta") {
            nd <- inferences_unpad(nd)
        }
        # avoid error on two arguments matching `newdata`
        if (inherits(nd, "data.frame") && !"newdata" %in% ...names()) {
            call_mfx[["newdata"]] <- nd
        }

        # Update mfx object if available
        if (!is.null(mfx) && inherits(nd, "data.frame")) {
            mfx@newdata <- nd
            mfx@call <- call_mfx
            attr(x, "marginaleffects") <- mfx
        }
    }

    # default standard errors are Delta anyway
    if (method == "delta") {
        return(x)
    } else if (method == "boot") {
        out <- inferences_boot(x,
            R = R,
            conf_level = conf_level,
            conf_type = conf_type,
            estimator = estimator,
            data_train = data_train,
            mfx = mfx,
            modeldata_rows = modeldata_rows,
            ...)
    } else if (method == "fwb") {
        out <- inferences_fwb(x,
            R = R,
            conf_level = conf_level,
            conf_type = conf_type,
            mfx = mfx,
            ...)
    } else if (method == "rsample") {
        out <- inferences_rsample(x,
            R = R,
            conf_level = conf_level,
            conf_type = conf_type,
            estimator = estimator,
            data_train = data_train,
            mfx = mfx,
            modeldata_rows = modeldata_rows,
            ...)
    } else if (method == "simulation") {
        out <- inferences_simulation(x,
            R = R,
            conf_level = conf_level,
            conf_type = conf_type,
            mfx = mfx,
            ...)
    } else if (isTRUE(grepl("conformal", method))) {
        sanity_inferences_conformal(
            mfx = mfx,
            score = conformal_score,
            method = method,
            data_calib = data_calib,
            R = R
        )

        conformal_fun <- switch(method,
            "conformal_split" = conformal_split,
            "conformal_cv+" = conformal_cv_plus,
            "conformal_quantile" = conformal_quantile,
            "conformal_full" = conformal_full,
            NULL
        )

        out <- conformal_fun(
            x,
            R = R,
            conf_level = conf_level,
            data_test = data_test,
            data_calib = data_calib,
            data_train = data_train,
            score = conformal_score,
            mfx = mfx,
            ...
        )
    }

    return(out)
}


# Replay averages and test predictions over the requested rows only.
# The estimation call will add any factor-level padding it needs again.
inferences_unpad <- function(newdata) {
    if (is.data.frame(newdata) && is.numeric(newdata[["rowid"]])) {
        padding <- which(newdata[["rowid"]] <= 0)
        if (length(padding) > 0L) {
            newdata <- newdata[-padding, , drop = FALSE]
            attr(newdata, "marginaleffects_model_matrix") <- NULL
        }
    }
    return(newdata)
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
