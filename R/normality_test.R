#' Normality Test Function
#'
#' This function performs normality tests on a given dataset using Shapiro-Wilk, Kolmogorov-Smirnov, and Anderson-Darling tests.
#'
#' @param x Numeric vector of data values
#' @param alpha Significance level (default: 0.05)
#' @return A list containing test results and conclusion
#' @export
normality_test <- function(x, alpha = 0.05) {
  # Check input
  if (!is.numeric(x)) {
    stop("Input must be a numeric vector")
  }

  # Remove NA values
  x <- x[!is.na(x)]

  # Calculate sample mean and sd for KS test
  mu <- mean(x)
  sigma <- sd(x)

  # Perform tests
  shapiro_test <- shapiro.test(x)
  ks_test <- ks.test(x, "pnorm", mean = mu, sd = sigma)
  ad_test <- nortest::ad.test(x)

  # Create results list
  results <- list(
    Shapiro_Wilk = list(
      statistic = shapiro_test$statistic,
      p.value = shapiro_test$p.value,
      conclusion = ifelse(shapiro_test$p.value > alpha,
                          "Data is normally distributed",
                          "Data is not normally distributed")
    ),
    Kolmogorov_Smirnov = list(
      statistic = ks_test$statistic,
      p.value = ks_test$p.value,
      conclusion = ifelse(ks_test$p.value > alpha,
                          "Data is normally distributed",
                          "Data is not normally distributed")
    ),
    Anderson_Darling = list(
      statistic = ad_test$statistic,
      p.value = ad_test$p.value,
      conclusion = ifelse(ad_test$p.value > alpha,
                          "Data is normally distributed",
                          "Data is not normally distributed")
    ),
    alpha = alpha
  )

  # Add summary conclusion
  p_values <- c(shapiro_test$p.value, ks_test$p.value, ad_test$p.value)
  results$overall_conclusion <- ifelse(all(p_values > alpha),
                                       "All tests indicate normal distribution",
                                       "At least one test indicates non-normal distribution")

  class(results) <- "normality_test"
  return(results)
}

#' Print method for normality_test objects
#'
#' @param x normality_test object
#' @param ... additional arguments
#' @export
print.normality_test <- function(x, ...) {
  cat("Normality Test Results\n")
  cat("----------------------\n")
  cat("Significance level (alpha):", x$alpha, "\n\n")

  cat("Shapiro-Wilk Test:\n")
  cat("  W =", x$Shapiro_Wilk$statistic, ", p-value =", x$Shapiro_Wilk$p.value, "\n")
  cat("  Conclusion:", x$Shapiro_Wilk$conclusion, "\n\n")

  cat("Kolmogorov-Smirnov Test:\n")
  cat("  D =", x$Kolmogorov_Smirnov$statistic, ", p-value =", x$Kolmogorov_Smirnov$p.value, "\n")
  cat("  Conclusion:", x$Kolmogorov_Smirnov$conclusion, "\n\n")

  cat("Anderson-Darling Test:\n")
  cat("  A =", x$Anderson_Darling$statistic, ", p-value =", x$Anderson_Darling$p.value, "\n")
  cat("  Conclusion:", x$Anderson_Darling$conclusion, "\n\n")

  cat("Overall Conclusion:\n")
  cat("  ", x$overall_conclusion, "\n")
}

