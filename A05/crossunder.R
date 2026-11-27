# ==============================================================================
# crossunder.R - Crossunder signals between two series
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
# "True"  : arr1 moves from >= arr2 to < arr2 (arr1 crosses under arr2)
# "False" : no crossunder (also used when a value is NA)
# The first element is "None" because there is no previous point to compare,
# exactly as in the course pseudocode.

crossunder <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  # Initialize a vector to store the crossunder signals
  crossunder_signals <- rep("False", length(arr1))
  if (length(arr1) >= 1) crossunder_signals[1] <- "None"

  # Check for crossunder signals at each data point
  if (length(arr1) >= 2) {
    for (i in 2:length(arr1)) {
      if (any(is.na(c(arr1[i], arr2[i], arr1[i - 1], arr2[i - 1])))) next
      if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
        crossunder_signals[i] <- "True"
      } else {
        crossunder_signals[i] <- "False"
      }
    }
  }

  return(crossunder_signals)
}
