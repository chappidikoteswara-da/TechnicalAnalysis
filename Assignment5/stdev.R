# ------------------------------------------------------------------
# stdev.R - Standard Deviation (population form, divides by n)
# BDA400 Assignment 5 - Technical Analysis using R (Development Phase)
# Uses base R only (no packages).
# ------------------------------------------------------------------

stdev <- function(data) {
  if (!is.numeric(data)) stop("data must be a numeric vector")
  if (length(data) == 0) stop("data must not be empty")

  # Calculate the mean of the data
  mean_value <- sum(data) / length(data)

  # Calculate the differences between the data points and the mean
  diff_values <- data - mean_value

  # Calculate the squared differences
  squared_diff <- diff_values * diff_values

  # Calculate the variance (mean of squared differences)
  variance <- sum(squared_diff) / length(squared_diff)

  # Calculate the standard deviation (square root of the variance)
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}
