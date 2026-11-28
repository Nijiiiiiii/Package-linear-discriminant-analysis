#' Summary of a fitted lda model
#' @param object An object of class \code{lda}.
#' @param ... Passed to the \code{summary} method of the object.
#' @return A list with the displayed elements (invisibly).
#' @export
summary.LDA <- function(object, ...) {
  object$summary(...)
}
