#' Define class unions
#' @keywords internal
#' @noRd
setClassUnion("matrixOrNULL", c("matrix", "NULL"))

#' @keywords internal
#' @noRd
setClassUnion("numericOrNULL", c("numeric", "NULL"))

#' @keywords internal
#' @noRd
setClassUnion("characterOrNULL", c("character", "NULL"))

#' @keywords internal
#' @noRd
setClassUnion("logicalOrNULL", c("logical", "NULL"))

#' Internal S4 class for marginaleffects
#'
#' This S4 class is used internally to hold common arguments passed between
#' functions to simplify the function signatures and reduce redundant argument passing.
#'
#' @slot by Aggregation/grouping specification
#' @slot call The original function call
#' @slot calling_function The name of the calling function (comparisons, predictions, hypotheses)
#' @slot comparison Comparison function specification
#' @slot cross Boolean flag for cross-contrasts
#' @slot df The degrees of freedom
#' @slot eps Epsilon value for numerical derivatives
#' @slot inference_unavailable NULL, or a message explaining why the stored
#'   jacobian, covariance and draws cannot be used for downstream inference
#'   (e.g., estimates pooled across imputations)
#' @slot jacobian The jacobian matrix or NULL
#' @slot jacobian_method String naming the differentiation path which produced
#'   the jacobian: "analytic", "analytic+numeric_stage", "numeric", "custom",
#'   or NULL
#' @slot jacobian_transform NULL, or a list of the transforms applied to the
#'   estimates but not yet to `jacobian`. See `resolve_jacobian_transform()`
#' @slot model The fitted model object
#' @slot modeldata The model data frame
#' @slot newdata The new data frame for predictions
#' @slot row_keys NULL, or the `estimate_row_keys()` fingerprint of the result
#'   rows at creation, used to detect results subset or reordered afterwards
#' @slot type The sanitized type from sanitize_type()
#' @slot vcov_model The variance-covariance matrix
#' @slot wts The weights specification
#' @keywords internal
setClass(
    "marginaleffects_internal",
    slots = c(
        by = "ANY",
        call = "ANY",
        call_model = "ANY",
        calling_function = "character",
        comparison = "ANY",
        conf_level = "numeric",
        cross = "logicalOrNULL",
        df = "ANY",
        draws = "matrixOrNULL",
        draws_chains = "numeric",
        eps = "numericOrNULL",
        hypothesis = "ANY",
        hypothesis_null = "ANY",
        hypothesis_direction = "ANY",
        inferences = "ANY",
        inference_unavailable = "characterOrNULL",
        row_keys = "ANY",
        jacobian = "matrixOrNULL",
        jacobian_method = "characterOrNULL",
        jacobian_transform = "ANY",
        model = "ANY",
        modeldata = "ANY", # TODO: lmerTest returns nfnGroupedData
        modeldata_available = "logical",
        newdata = "ANY", # Changed from "data.frame" to handle mira deferred processing
        numderiv = "list",
        type = "characterOrNULL",
        variables = "list",
        variable_class = "characterOrNULL",
        variable_names_datagrid = "characterOrNULL",
        variable_names_predictors = "characterOrNULL",
        variable_names_response = "characterOrNULL",
        variable_names_by = "characterOrNULL",
        variable_names_by_hypothesis = "characterOrNULL",
        variable_names_wts = "characterOrNULL",
        vcov_model = "ANY",
        vcov_type = "characterOrNULL",
        wts = "ANY"
    )
)

#' Constructor for marginaleffects_internal class
#'
#' @param model The fitted model object (required)
#' @param call The original function call (required)
#' @param vcov_model The variance-covariance matrix
#' @param df The degrees of freedom
#' @param wts The weights specification
#' @param type The sanitized type from sanitize_type()
#' @return An object of class marginaleffects_internal
#' @keywords internal
new_marginaleffects_internal <- function(
    model,
    call,
    by = FALSE,
    comparison = NULL,
    conf_level = 0.95,
    cross = FALSE,
    df = NULL,
    draws = NULL,
    draws_chains = 0,
    eps = NULL,
    hypothesis = NULL,
    hypothesis_null = NULL,
    hypothesis_direction = NULL,
    jacobian = NULL,
    jacobian_method = NULL,
    modeldata = NULL,
    numderiv = list("fdforward"),
    type = NULL,
    variables = list(),
    variable_names_by = character(),
    variable_names_by_hypothesis = character(),
    vcov_model = NULL,
    vcov_type = NULL,
    wts = NULL) {
    # For mice objects, modeldata handling is deferred to process_imputation()
    if (is.null(modeldata)) {
        if (inherits(model, c("mira", "amest"))) {
            modeldata <- data.frame() # placeholder - actual processing happens in process_imputation()
        } else {
            modeldata <- get_modeldata(model, additional_variables = TRUE)
        }
    }

    variable_names_response <- hush(insight::find_response(model,
        combine = TRUE, component = "all", flatten = TRUE))

    if (is.null(variable_names_response)) {
        variable_names_response <- character(0)
    }

    variable_names_wts <- hush(insight::find_weights(model))

    variable_names_predictors <- hush(insight::find_predictors(model, flatten = TRUE, verbose = FALSE))
    if (inherits(model, "lavaan")) {
        variable_names_response <- lavaan::lavNames(model, "ov.y")
        variable_names_predictors <- lavaan::lavNames(model, "ov.x")
    }

    # Ordinary lm/glm fits have no random effects. Reuse the names above
    # for a single response. A cbind response needs its separate variables.
    known <- NULL
    if ((identical(class(model), "lm") || identical(class(model), c("glm", "lm"))) &&
        is.symbol(model$terms[[2L]])) {
        known <- c(variable_names_response, variable_names_predictors)
    }
    variable_class <- detect_variable_class(modeldata, model, known)
    modeldata <- add_modeldata_rowid(modeldata)

    # Extract calling function from call
    calling_function <- extract_calling_function(call)

    call_model <- tryCatch(insight::get_call(model), error = function(e) NULL)

    methods::new(
        "marginaleffects_internal",
        by = by,
        call = call,
        call_model = call_model,
        calling_function = calling_function,
        comparison = comparison,
        conf_level = conf_level,
        cross = cross,
        df = df,
        draws = draws,
        draws_chains = draws_chains,
        eps = eps,
        hypothesis = hypothesis,
        hypothesis_null = hypothesis_null,
        hypothesis_direction = hypothesis_direction,
        inference_unavailable = NULL,
        row_keys = NULL,
        jacobian = jacobian,
        jacobian_method = jacobian_method,
        jacobian_transform = NULL,
        model = model,
        modeldata = modeldata,
        modeldata_available = TRUE,
        newdata = data.frame(),
        numderiv = numderiv,
        type = type,
        variables = variables,
        variable_class = variable_class,
        variable_names_by = variable_names_by,
        variable_names_by_hypothesis = variable_names_by_hypothesis,
        variable_names_datagrid = character(),
        variable_names_predictors = variable_names_predictors,
        variable_names_response = variable_names_response,
        variable_names_wts = variable_names_wts,
        vcov_model = vcov_model,
        vcov_type = vcov_type,
        wts = wts
    )
}

marginaleffects_init <- function(
    model,
    calling_function,
    newdata,
    wts,
    vcov,
    by,
    slots = list(),
    env = parent.frame(),
    ...,
    .newdata_call = NULL) {
    # Only reuse the fit. A previous result can contain pruned model data
    # and its request and inference slots belong to a different call.
    if (inherits(model, "marginaleffects_internal")) model <- model@model
    modeldata <- if ("modeldata" %in% ...names()) ...get("modeldata")
    call <- construct_call(model, calling_function, env = env)
    model <- sanitize_model(
        model,
        call = call,
        newdata = newdata,
        wts = wts,
        vcov = vcov,
        by = by,
        ...
    )
    args <- list(call = call, model = model, modeldata = modeldata, by = by)
    mfx <- do_call(new_marginaleffects_internal, c(args, slots))

    # The public caller captures the original expression in its own frame.
    # A quosure of NULL still requests the default grid.
    if (is.null(.newdata_call)) return(mfx)
    add_newdata(mfx, .newdata_call, newdata = newdata, by = by, wts = wts)
}

#' Extract calling function name from call object
#'
#' @param call The call object from which to extract the function name
#' @return Character string of the calling function ("comparisons", "predictions", or "hypotheses")
#' @keywords internal
extract_calling_function <- function(call) {
    if (is.call(call)) {
        func_name <- as.character(call[[1]])
        # Handle namespaced calls like marginaleffects::predictions
        if (length(func_name) > 1) {
            func_name <- func_name[length(func_name)]
        }
        # Map avg_ functions to their base function
        if (startsWith(func_name, "avg_")) {
            func_name <- sub("^avg_", "", func_name)
        }
        # Return the appropriate function name if it's one of the main functions
        if (func_name %in% c("comparisons", "predictions", "hypotheses")) {
            return(func_name)
        }
    }
    # Default fallback
    return("unknown")
}
