#' @title Probability Density Function for Exponential Distribution
#' @description Calculate the PDF of exponential distribution manually
#' @param x numeric vector of quantiles
#' @param rate rate parameter (lambda)
#' @return probability density values
#' @examples
#' dexp_manual(1, rate = 1)
#' @export
dexp_manual <- function(x, rate = 1) {
  if (rate <= 0) stop("Rate must be positive")
  ifelse(x >= 0, rate * exp(-rate * x), 0)
}
