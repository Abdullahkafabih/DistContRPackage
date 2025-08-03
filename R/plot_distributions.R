#' Plot Probability Density Function (PDF)
#'
#' This function plots the PDF of normal or exponential distribution
#'
#' @param dist Type of distribution ("normal" or "exponential")
#' @param params List of parameters (mean and sd for normal, rate for exponential)
#' @param xlim Optional x-axis limits
#' @param main Plot title
#' @param ... Additional graphical parameters
#' @export
plot_pdf <- function(dist = c("normal", "exponential"), params, xlim = NULL, main = NULL, ...) {
  dist <- match.arg(dist)

  # Set default xlim if not provided
  if (is.null(xlim)) {
    if (dist == "normal") {
      xlim <- c(params$mean - 3*params$sd, params$mean + 3*params$sd)
    } else {
      xlim <- c(0, qexp(0.99, rate = params$rate))
    }
  }

  # Create sequence of x values
  x <- seq(xlim[1], xlim[2], length.out = 1000)

  # Calculate densities
  if (dist == "normal") {
    y <- dnorm(x, mean = params$mean, sd = params$sd)
    if (is.null(main)) main <- "Normal Distribution PDF"
  } else {
    y <- dexp(x, rate = params$rate)
    if (is.null(main)) main <- "Exponential Distribution PDF"
  }

  # Plot
  plot(x, y, type = "l", lwd = 2, col = "blue",
       xlab = "x", ylab = "Density", main = main, ...)
  grid()
}

#' Plot Cumulative Distribution Function (CDF)
#'
#' This function plots the CDF of normal or exponential distribution
#'
#' @param dist Type of distribution ("normal" or "exponential")
#' @param params List of parameters (mean and sd for normal, rate for exponential)
#' @param xlim Optional x-axis limits
#' @param main Plot title
#' @param ... Additional graphical parameters
#' @export
plot_cdf <- function(dist = c("normal", "exponential"), params, xlim = NULL, main = NULL, ...) {
  dist <- match.arg(dist)

  # Set default xlim if not provided
  if (is.null(xlim)) {
    if (dist == "normal") {
      xlim <- c(params$mean - 3*params$sd, params$mean + 3*params$sd)
    } else {
      xlim <- c(0, qexp(0.99, rate = params$rate))
    }
  }

  # Create sequence of x values
  x <- seq(xlim[1], xlim[2], length.out = 1000)

  # Calculate cumulative probabilities
  if (dist == "normal") {
    y <- pnorm(x, mean = params$mean, sd = params$sd)
    if (is.null(main)) main <- "Normal Distribution CDF"
  } else {
    y <- pexp(x, rate = params$rate)
    if (is.null(main)) main <- "Exponential Distribution CDF"
  }

  # Plot
  plot(x, y, type = "l", lwd = 2, col = "red",
       xlab = "x", ylab = "Cumulative Probability", main = main, ...)
  grid()
}
