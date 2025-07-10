#' @title Probability Density Function for Normal Distribution
#' @description Calculate the PDF of normal distribution manually
#' @param x numeric vector of quantiles
#' @param mean mean of the distribution
#' @param sd standard deviation of the distribution
#' @return probability density values
#' @examples
#' dnorm_manual(0, mean = 0, sd = 1)
#' @export
dnorm_manual <- function(x, mean = 0, sd = 1) {
  if (sd <= 0) stop("Standard deviation must be positive")
  constant <- 1 / (sd * sqrt(2 * pi))
  exponent <- exp(-((x - mean)^2) / (2 * sd^2))
  return(constant * exponent)
}
