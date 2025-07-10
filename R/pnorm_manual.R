#' @title Cumulative Distribution Function for Normal Distribution
#' @description Calculate the CDF of normal distribution using manual approximation
#' @param q numeric vector of quantiles
#' @param mean mean of the distribution
#' @param sd standard deviation of the distribution
#' @return cumulative probabilities
#' @examples
#' pnorm_manual(0, mean = 0, sd = 1)
#' @export
pnorm_manual <- function(q, mean = 0, sd = 1) {
  if (sd <= 0) stop("Standard deviation must be positive")
  # Using the Z-score and approximation
  z <- (q - mean) / sd
  t <- 1 / (1 + 0.2316419 * abs(z))
  d <- 0.3989423 * exp(-z * z / 2)
  p <- d * t * (0.3193815 + t * (-0.3565638 + t * (1.781478 + t * (-1.821256 + t * 1.330274))))
  ifelse(z > 0, 1 - p, p)
}
