#' @title Random Number Generator for Exponential Distribution
#' @description Generate random numbers from exponential distribution using inverse transform
#' @param n number of observations
#' @param rate rate parameter (lambda)
#' @return vector of random numbers
#' @examples
#' rexp_manual(100, rate = 1)
#' @export
rexp_manual <- function(n, rate = 1) {
  if (rate <= 0) stop("Rate must be positive")
  # Inverse transform method
  u <- runif(n)
  return(-log(1 - u) / rate)
}

