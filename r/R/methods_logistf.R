#' @include get_vcov.R
#' @rdname get_vcov
#' @export
get_vcov.flac <- function(model, vcov = NULL, ...) {
    # logistf::flac() fits an augmented data frame, whose column names are
    # syntactic: `mpg:vs` becomes `mpg.vs` in the covariance matrix, but not in
    # the coefficients. Both are stored in the same order.
    b <- names(get_coef(model))
    if (is.matrix(model$var) && all(dim(model$var) == length(b))) {
        dimnames(model$var) <- list(b, b)
    }
    get_vcov.default(model, vcov = vcov, ...)
}
