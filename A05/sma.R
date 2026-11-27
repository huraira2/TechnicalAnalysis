# ==============================================================================
# sma.R - Simple Moving Average
# BDA400 - Assignment 5: Technical Analysis using R, Development Phase
# Author: Paramjeet Singh (Student ID: 664430351)
# Base R only - no packages are used in this file.
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for reviewing
# my base R translation of the course pseudocode and suggesting test cases.
# Prompts used: see Appendix_Prompts.md. I verified outputs using TTR::SMA,
# hand calculations in Excel and spot-checks in test_indicators.R. All final
# calculations are done by myself. I am responsible for the accuracy and
# originality of this work.
# ==============================================================================
# SMA = (sum of the values in the window) / (number of values in the window)
# Returns one value per complete window: length(data) - period + 1 values
# (first value = average of data[1:period]), exactly as in the pseudocode.

sma <- function(data, period) {
  # Check if the length of data is less than the specified period
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  # Initialize a vector to store the SMA values
  n_windows  <- length(data) - period + 1
  sma_values <- numeric(n_windows)

  # Calculate SMA for each window of 'period' data points
  for (i in 1:n_windows) {
    current_window <- data[i:(i + period - 1)]        # values in this window
    sma_values[i]  <- sum(current_window) / period    # mean of the window
  }

  return(sma_values)
}
