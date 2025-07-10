#' @title Random Number Generator for Normal Distribution
#' @description Generate random numbers from normal distribution using Box-Muller method
#' @param n number of observations
#' @param mean mean of the distribution
#' @param sd standard deviation of the distribution
#' @return vector of random numbers
#' @examples
#' rnorm_manual(100, mean = 0, sd = 1)
#' @export
rnorm_manual <- function(n, mean = 0, sd = 1) {
  if (sd <= 0) stop("Standard deviation must be positive")
  # Box-Muller transform
  u1 <- runif(n)
  u2 <- runif(n)
  z0 <- sqrt(-2 * log(u1)) * cos(2 * pi * u2)
  return(mean + sd * z0)
}
