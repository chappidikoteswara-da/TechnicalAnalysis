# ------------------------------------------------------------------
# crossunder.R - Detects arr1 crossing BELOW arr2
# BDA400 Assignment 5 - Technical Analysis using R (Development Phase)
# Uses base R only (no packages).
# Returns a logical vector the same length as the inputs:
# TRUE where arr1[i] < arr2[i] and arr1[i-1] >= arr2[i-1], otherwise FALSE.
# ------------------------------------------------------------------

crossunder <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2))
    stop("Both arrays should have the same length")

  # Initialize a vector to store the crossunder signals
  crossunder_signals <- rep(FALSE, length(arr1))

  # Check for crossunder signals at each data point
  if (length(arr1) >= 2) {
    for (i in 2:length(arr1)) {
      vals <- c(arr1[i], arr2[i], arr1[i - 1], arr2[i - 1])
      if (any(is.na(vals))) next              # no signal where data is missing
      if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
        crossunder_signals[i] <- TRUE
      }
    }
  }

  return(crossunder_signals)
}
