check_prediction_type <- function(type, valid, model) {
    checkmate::assert_choice(type, choices = valid, null.ok = TRUE,
        .var.name = sprintf("type for model class %s", class(model)[1L]))
}


#' check type sanity
#'
#' @param model model object
#' @param type character vector
#' @noRd
sanitize_type <- function(model, type, by = FALSE, hypothesis = NULL, calling_function = "raw",
                          capabilities = model_capabilities(model)) {
    checkmate::assert_character(type, len = 1, null.ok = TRUE)
    # mlr3
    if (capabilities$learner) {
        if (is.null(type)) type <- "response"
        valid <- setdiff(model$predict_types, "se")
        check_prediction_type(type, valid, model)
        return(type)
    }

    cl <- capabilities$type_class
    if (capabilities$ordinal_family && glmmTMB_is_ordinal(model)) cl <- "glmmTMB_ordinal"
    dict <- type_dictionary
    dict <- dict[dict$class == cl, , drop = FALSE]
    allow_link <- identical(calling_function, "predictions") &&
        (identical(type, "invlink(link)") || isFALSE(by)) &&
        (!capabilities$fixest || isTRUE(hush(model[["method_type"]]) %in% "feglm"))
    if (!allow_link) dict <- dict[dict$type != "invlink(link)", , drop = FALSE]
    if (nrow(dict) > 0) {
        check_prediction_type(type, dict$type, model)
        if (is.null(type)) {
            type <- dict$type[1]
        }
    }

    if (is.null(type)) type <- "response"

    if (identical(type, "invlink(link)") && !is.null(hypothesis)) {
        msg <- 'When `type="invlink(link)"`, the `hypothesis` is tested and statistics are computed before back-transformation to the link scale. Make sure you specify the value of `hypothesis` accordingly.'
        warn_once(msg, "marginaleffects_invlink_link_hypothesis_must_be_on_link_scale")
    }

    return(type)
}
