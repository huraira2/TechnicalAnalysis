# ==============================================================================
# macd.R - Moving Average Convergence Divergence
# BDA400 - Assignment 5: Technical Analysis using R, Development Phase
# Author: Paramjeet Singh (Student ID: 664430351)
# Base R only - no packages are used in this file. Depends on: ema.R
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for reviewing
# my base R translation of the course pseudocode and suggesting test cases.
# Prompts used: see Appendix_Prompts.md. I verified outputs using a manual
# EMA difference in Excel and spot-checks in test_indicators.R. All final
# calculations are done by myself. I am responsible for the accuracy and
# originality of this work.
# ==============================================================================
# MACD line   = EMA(data, short_period) - EMA(data, long_period)
# Signal line = EMA(MACD line, signal_period)
# Histogram   = MACD line - Signal line

if (!exists("ema", mode = "function")) source("ema.R")

macd <- function(data, short_period, long_period, signal_period) {
  # Calculate the short-term and long-term exponential moving averages (EMA)
  short_ema <- ema(data, short_period)
  long_ema  <- ema(data, long_period)

  # Calculate the MACD line
  macd_line <- short_ema - long_ema

  # Calculate the signal line (EMA of the MACD line)
  signal_line <- ema(macd_line, signal_period)

  # Calculate the histogram (the difference between the MACD line and the signal line)
  histogram <- macd_line - signal_line

  # Return the MACD line, signal line, and histogram as a list
  result <- list(macd_line = macd_line, signal_line = signal_line, histogram = histogram)
  return(result)
}
