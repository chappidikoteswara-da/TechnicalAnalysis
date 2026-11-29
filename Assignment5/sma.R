# ------------------------------------------------------------------
# sma.R - Simple Moving Average (SMA)
# BDA400 Assignment 5 - Technical Analysis using R (Development Phase)
# Uses base R only (no packages).
# ------------------------------------------------------------------

sma <- function(data, period) {
  # Check if the length of data is less than the specified period
  if (!is.numeric(data)) stop("data must be a numeric vector")
  if (length(period) != 1 || is.na(period) || period < 1 || period != as.integer(period))
    stop("period must be a positive whole number")
  if (length(data) < period)
    stop("Data length should be greater than or equal to the period")

  # Initialize a vector to store the SMA values
  n_out <- length(data) - period + 1
  sma_values <- numeric(n_out)

  # Calculate SMA for each window of 'period' data points
  for (i in 1:n_out) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }

  return(sma_values)
}
