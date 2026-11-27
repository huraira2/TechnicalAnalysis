# ==============================================================================
# crossover.R - Crossover signals between two series
# BDA400 - Assignment 5: Technical Analysis using R, Development Phase
# Author: Paramjeet Singh (Student ID: 664430351)
# Base R only - no packages are used in this file.
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for reviewing
# my base R translation of the course pseudocode and suggesting test cases.
# Prompts used: see Appendix_Prompts.md. I verified outputs using small
# vectors checked by hand and spot-checks in test_indicators.R. All final
# calculations are done by myself. I am responsible for the accuracy and
# originality of this work.
# ==============================================================================
# "Up"   : arr1 moves from <= arr2 to > arr2   (bullish crossover)
# "Down" : arr1 moves from >= arr2 to < arr2   (bearish crossover)
# "None" : no change in position (also used when a value is NA)

crossover <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  # Initialize a vector to store the crossover signals
  crossover_signals <- rep("None", length(arr1))

  # Check for crossovers at each data point
  if (length(arr1) >= 2) {
    for (i in 2:length(arr1)) {
      if (any(is.na(c(arr1[i], arr2[i], arr1[i - 1], arr2[i - 1])))) next
      if (arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]) {
        crossover_signals[i] <- "Up"
      } else if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
        crossover_signals[i] <- "Down"
      } else {
        crossover_signals[i] <- "None"
      }
    }
  }

  return(crossover_signals)
}
