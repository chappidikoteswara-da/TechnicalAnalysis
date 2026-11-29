# ------------------------------------------------------------------
# stoch_rsi.R - Stochastic RSI (StochRSI) with %K and %D lines
# BDA400 Assignment 5 - Technical Analysis using R (Development Phase)
# Uses base R only (no packages). Depends on rsi() and sma().
# Output vectors have the same length as data (NA where not yet defined).
# ------------------------------------------------------------------

if (!exists("rsi", mode = "function")) source("rsi.R")
if (!exists("sma", mode = "function")) source("sma.R")

# Stochastic RSI (StochRSI) function
stoch_rsi <- function(data, period, k_period, d_period) {
  n <- length(data)
  empty <- list(k_line = rep(NA_real_, n), d_line = rep(NA_real_, n))

  # Calculate the RSI
  rsi_values <- suppressWarnings(rsi(data, period))

  # Calculate the StochRSI: (RSI - lowest RSI) / (highest RSI - lowest RSI)
  # over a rolling look-back window of 'period' RSI values
  stoch_values <- rep(NA_real_, n)
  first_rsi <- period + 1                      # first non-NA RSI position
  for (i in seq_len(n)) {
    if (i - period + 1 < first_rsi) next       # window not yet full of RSI values
    window  <- rsi_values[(i - period + 1):i]
    min_rsi <- min(window)
    max_rsi <- max(window)
    if (max_rsi == min_rsi) {
      stoch_values[i] <- 0.5                   # flat RSI: no range, use midpoint
    } else {
      stoch_values[i] <- (rsi_values[i] - min_rsi) / (max_rsi - min_rsi)
    }
  }

  # Helper: apply sma() to the defined values and re-align to length n
  aligned_sma <- function(x, p) {
    out <- rep(NA_real_, length(x))
    idx <- which(!is.na(x))
    if (length(idx) < p) return(out)
    out[idx[p:length(idx)]] <- sma(x[idx], p)
    out
  }

  if (all(is.na(stoch_values))) {
    warning("Not enough data to compute Stochastic RSI (need at least 2 * period data points)")
    return(empty)
  }

  # Calculate the %K line (smoothed StochRSI)
  k_line <- aligned_sma(stoch_values, k_period)

  # Calculate the %D line (simple moving average of %K)
  d_line <- aligned_sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
