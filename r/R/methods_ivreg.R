#' @rdname get_model_matrix
#' @export
get_model_matrix.ivreg <- function(model, newdata, mfx = NULL) {
    # Match predict.ivreg(type = "response") exactly: build the model frame
    # with the full formula, then the matrix from the stage-two regressors.
    # The terms are read from the model, not with terms(): when AER is loaded
    # after ivreg, AER's terms.ivreg() handles both classes and has no
    # "full" component.
    tt_full <- stats::delete.response(model$terms$full)
    mf <- stats::model.frame(
        tt_full,
        data = newdata,
        na.action = stats::na.pass,
        xlev = model$levels
    )
    tt_regressors <- stats::delete.response(model$terms$regressors)
    stats::model.matrix(
        tt_regressors,
        data = mf,
        contrasts.arg = model$contrasts$regressors
    )
}


#' @noRd
#' @export
get_prediction_jacobian_spec.ivreg <- function(model, type, ...) {
    prediction_jacobian_spec_linear(model, "ivreg", type, "response")
}
