# ==============================================================================
# rsi.R - Relative Strength Index (Wilder's smoothing)
# BDA400 - Assignment 5: Technical Analysis using R, Development Phase
# Author: Paramjeet Singh (Student ID: 664430351)
# Base R only - no packages are used in this file.
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for reviewing
# my base R translation of the course pseudocode and suggesting test cases.
# Prompts used: see Appendix_Prompts.md. I verified outputs using TTR::RSI,
# a hand calculation of the first values and spot-checks in
# test_indicators.R. All final calculations are done by myself. I am
# responsible for the accuracy and originality of this work.
# ==============================================================================
# RSI = 100 - 100 / (1 + RS),  RS = average gain / average loss
# Returns a vector the same length as data; the first 'period' values are NA.
# Follows the course pseudocode exactly: the first averages use the first
# 'period' price changes, then for i = period + 1 to n Wilder's smoothing
#   avg = (avg * (period - 1) + gains[i - 1]) / period
# is applied. (TTR::RSI uses the first average directly as its first value,
# so its values differ slightly at the start and converge later - see tests.)

rsi <- function(data, period) {
  n <- length(data)

  # Calculate the differences between consecutive data points
  diff_values <- diff(data)

  # Initialize two vectors to store the gains and losses
  gains  <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))

  # Calculate gains and losses (each change goes to one vector, the other stays 0)
  for (i in seq_along(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
    } else {
      losses[i] <- abs(diff_values[i])
    }
  }

  # Initialize the RSI vector with NA values
  rsi_values <- rep(NA_real_, n)

  # Not enough price changes to fill the first window -> all NA
  if (length(diff_values) < period) {
    warning("Not enough data points for the RSI period; returning NA values")
    return(rsi_values)
  }

  # Calculate the average gains and average losses for the first 'period' data points
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period

  # Calculate RSI values using the Wilder's smoothing method
  # (loop exactly as in the course pseudocode: i = period + 1 to n, using the
  #  gain/loss of the change that ends at data point i, i.e. gains[i - 1])
  for (i in (period + 1):n) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period

    if (avg_loss == 0) {
      # No losses: RS would be infinite (division by zero), so RSI = 100
      # (or 50 when there was no price movement at all)
      rsi_values[i] <- if (avg_gain == 0) 50 else 100
    } else {
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }

  return(rsi_values)
}
