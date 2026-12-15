#' @noRd
#' @export
get_prediction_jacobian_spec.geeglm <- function(model, type, ...) {
    prediction_jacobian_spec_glm_family(model, "geeglm", type)
}
