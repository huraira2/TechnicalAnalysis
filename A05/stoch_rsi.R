# ==============================================================================
# stoch_rsi.R - Stochastic RSI (%K and %D lines)
# BDA400 - Assignment 5: Technical Analysis using R, Development Phase
# Author: Paramjeet Singh (Student ID: 664430351)
# Base R only - no packages are used in this file. Depends on: rsi.R, sma.R
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for reviewing
# my base R translation of the course pseudocode and suggesting test cases.
# Prompts used: see Appendix_Prompts.md. I verified outputs using a manual
# min/max scaling of the RSI and spot-checks in test_indicators.R. All final
# calculations are done by myself. I am responsible for the accuracy and
# originality of this work.
# ==============================================================================
# StochRSI = (RSI - lowest RSI) / (highest RSI - lowest RSI)      -> 0 to 1
# %K = SMA(StochRSI, k_period),  %D = SMA(%K, d_period)
# As in the pseudocode, the lowest/highest RSI are taken over the whole series.
# The leading NA values of the RSI are removed before smoothing, because
# sma() needs complete windows of numbers.

if (!exists("rsi", mode = "function")) source("rsi.R")
if (!exists("sma", mode = "function")) source("sma.R")

stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)
  valid_rsi  <- rsi_values[!is.na(rsi_values)]

  # Not enough RSI values to build %K and %D (e.g. 10 prices with period = 14)
  if (length(valid_rsi) < k_period + d_period - 1) {
    warning("Not enough RSI values for the given period, k_period and d_period; returning NA")
    return(list(k_line = NA_real_, d_line = NA_real_))
  }

  # Calculate the StochRSI
  min_rsi <- min(valid_rsi)
  max_rsi <- max(valid_rsi)
  if (max_rsi == min_rsi) {
    k_values <- rep(0.5, length(valid_rsi))    # flat RSI: no range to scale
  } else {
    k_values <- (valid_rsi - min_rsi) / (max_rsi - min_rsi)
  }

  # Calculate the %K line (StochRSI)
  k_line <- sma(k_values, k_period)

  # Calculate the %D line (3-day simple moving average of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
