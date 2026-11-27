# ==============================================================================
# stdev.R - Standard Deviation (population formula, divides by n)
# BDA400 - Assignment 5: Technical Analysis using R, Development Phase
# Author: Paramjeet Singh (Student ID: 664430351)
# Base R only - no packages are used in this file.
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for reviewing
# my base R translation of the course pseudocode and suggesting test cases.
# Prompts used: see Appendix_Prompts.md. I verified outputs using base R
# sd() * sqrt((n-1)/n), Excel STDEV.P and spot-checks in test_indicators.R.
# All final calculations are done by myself. I am responsible for the
# accuracy and originality of this work.
# ==============================================================================
# sigma = sqrt( sum((x_i - mean)^2) / n )
# Note: base R's sd() divides by (n - 1) (sample SD), so
#       stdev(x) == sd(x) * sqrt((n - 1) / n)

stdev <- function(data) {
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
