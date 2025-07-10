#' @title Cumulative Distribution Function for Exponential Distribution
#' @description Calculate the CDF of exponential distribution manually
#' @param q numeric vector of quantiles
#' @param rate rate parameter (lambda)
#' @return cumulative probabilities
#' @examples
#' pexp_manual(1, rate = 1)
#' @export
pexp_manual <- function(q, rate = 1) {
  if (rate <= 0) stop("Rate must be positive")
  ifelse(q >= 0, 1 - exp(-rate * q), 0)
}
