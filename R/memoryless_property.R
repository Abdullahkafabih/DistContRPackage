#' Memoryless Property Test for Exponential Distribution
#'
#' This function verifies the memoryless property of exponential distribution.
#'
#' @param data Numeric vector of data values
#' @param t Time point to condition on
#' @param rate Rate parameter (optional, if not provided will be estimated from data)
#' @return A list containing test results
#' @export
memoryless_property <- function(data, t, rate = NULL) {
  # Check input
  if (!is.numeric(data)) {
    stop("Data must be a numeric vector")
  }
  if (t <= 0) {
    stop("t must be positive")
  }

  # Remove NA values and negative values
  data <- data[!is.na(data) & data > 0]

  # Estimate rate if not provided
  if (is.null(rate)) {
    rate <- 1 / mean(data)
  }

  # Calculate theoretical probabilities
  P_X_gt_t <- pexp(t, rate = rate, lower.tail = FALSE)
  P_X_gt_s_plus_t <- pexp(t + 1, rate = rate, lower.tail = FALSE) # using s=1 for example
  theoretical_ratio <- P_X_gt_s_plus_t / P_X_gt_t

  # Calculate empirical probabilities
  empirical_P_X_gt_t <- mean(data > t)
  empirical_P_X_gt_s_plus_t <- mean(data > (t + 1))
  empirical_ratio <- empirical_P_X_gt_s_plus_t / empirical_P_X_gt_t

  # Create results
  results <- list(
    rate = rate,
    t = t,
    theoretical = list(
      P_X_gt_t = P_X_gt_t,
      P_X_gt_s_plus_t = P_X_gt_s_plus_t,
      ratio = theoretical_ratio
    ),
    empirical = list(
      P_X_gt_t = empirical_P_X_gt_t,
      P_X_gt_s_plus_t = empirical_P_X_gt_s_plus_t,
      ratio = empirical_ratio
    ),
    difference = abs(theoretical_ratio - empirical_ratio),
    conclusion = ifelse(abs(theoretical_ratio - empirical_ratio) < 0.1,
                        "Memoryless property holds",
                        "Memoryless property may not hold")
  )

  class(results) <- "memoryless_test"
  return(results)
}

#' Print method for memoryless_test objects
#'
#' @param x memoryless_test object
#' @param ... additional arguments
#' @export
print.memoryless_test <- function(x, ...) {
  cat("Memoryless Property Test for Exponential Distribution\n")
  cat("----------------------------------------------------\n")
  cat("Rate parameter (lambda):", x$rate, "\n")
  cat("Conditioning time (t):", x$t, "\n\n")

  cat("Theoretical Probabilities:\n")
  cat("  P(X > t) =", x$theoretical$P_X_gt_t, "\n")
  cat("  P(X > t + s) =", x$theoretical$P_X_gt_s_plus_t, "(with s=1)\n")
  cat("  P(X > t + s | X > t) =", x$theoretical$ratio, "\n\n")

  cat("Empirical Probabilities:\n")
  cat("  P(X > t) =", x$empirical$P_X_gt_t, "\n")
  cat("  P(X > t + s) =", x$empirical$P_X_gt_s_plus_t, "(with s=1)\n")
  cat("  P(X > t + s | X > t) =", x$empirical$ratio, "\n\n")

  cat("Difference between theoretical and empirical ratios:", x$difference, "\n")
  cat("Conclusion:", x$conclusion, "\n")
}
