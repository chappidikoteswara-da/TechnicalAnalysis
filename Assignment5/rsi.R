# ------------------------------------------------------------------
# rsi.R - Relative Strength Index (RSI), Wilder's smoothing
# BDA400 Assignment 5 - Technical Analysis using R (Development Phase)
# Uses base R only (no packages).
# Output has the same length as data; the first 'period' values are NA
# because RSI needs 'period' price changes (period + 1 prices).
# ------------------------------------------------------------------

rsi <- function(data, period) {
  if (!is.numeric(data)) stop("data must be a numeric vector")
  if (length(period) != 1 || is.na(period) || period < 1 || period != as.integer(period))
    stop("period must be a positive whole number")

  n <- length(data)

  # Initialize the RSI vector with NA values
  rsi_values <- rep(NA_real_, n)
  if (n <= period) {
    warning("Not enough data to compute RSI: need more than 'period' data points")
    return(rsi_values)
  }

  # Calculate the differences between consecutive data points
  diff_values <- data[2:n] - data[1:(n - 1)]

  # Initialize two vectors to store the gains and losses
  gains  <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))

  # Calculate gains and losses
  for (i in seq_along(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
    } else {
      losses[i] <- abs(diff_values[i])
    }
  }

  # Helper: RSI from average gain / average loss (handles division by zero)
  to_rsi <- function(avg_gain, avg_loss) {
    if (avg_loss == 0 && avg_gain == 0) return(50)
    if (avg_loss == 0) return(100)
    rs <- avg_gain / avg_loss
    100 - (100 / (1 + rs))
  }

  # Calculate the average gains and average losses (first 'period' changes)
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period
  rsi_values[period + 1] <- to_rsi(avg_gain, avg_loss)

  # Calculate RSI values using the Wilder's smoothing method
  if (n > period + 1) {
    for (i in (period + 2):n) {
      avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
      avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
      rsi_values[i] <- to_rsi(avg_gain, avg_loss)
    }
  }

  return(rsi_values)
}
