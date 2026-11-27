# ==============================================================================
# test_indicators.R - Tests for the Assignment 5 indicator functions
# BDA400 - Assignment 5: Technical Analysis using R, Development Phase
# Author: Paramjeet Singh (Student ID: 664430351)
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for reviewing
# my base R translation of the course pseudocode and suggesting test cases.
# Prompts used: see Appendix_Prompts.md. I verified outputs using TTR (SMA,
# EMA, MACD, RSI), base R sd() and lm(), Excel (verification.xlsx) and hand
# spot-checks. All final calculations are done by myself. I am responsible
# for the accuracy and originality of this work.
#
# Run from the A05 folder:  Rscript test_indicators.R
# The indicator files use base R only. TTR is used here ONLY as a reference
# to compare against (those tests are skipped if TTR is not installed).
# ==============================================================================

for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R", "rsi.R",
            "stoch_rsi.R", "crossover.R", "crossunder.R")) source(f)

has_ttr <- requireNamespace("TTR", quietly = TRUE)
passed <- 0; failed <- 0
check <- function(name, ok) {
  ok <- isTRUE(ok)
  cat(sprintf("[%s] %s\n", if (ok) "PASS" else "FAIL", name))
  if (ok) passed <<- passed + 1 else failed <<- failed + 1
}
near <- function(a, b, tol = 1e-8) length(a) == length(b) && all(abs(a - b) < tol)
show <- function(label, x) { cat(label, "\n"); print(x); cat("\n") }

data9  <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
data7  <- c(100, 105, 110, 115, 120, 125, 130)
data10 <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
arr1   <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2   <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)

cat("=== Course examples (outputs) ===\n\n")
show("sma(data, period = 3):", sma(data9, period = 3))
show("ema(data, period = 3):", ema(data9, period = 3))
show("macd(data, short_period = 3, long_period = 5, signal_period = 2):",
     macd(data7, short_period = 3, long_period = 5, signal_period = 2))
show("stdev(data):", stdev(data9))
show("linreg(data, regressionLength = 5, regressionOffset = 1):",
     linreg(data9, regressionLength = 5, regressionOffset = 1))
show("rsi(data, period = 5):", rsi(data10, period = 5))
show("stoch_rsi(data, period = 14, k_period = 3, d_period = 3)  [10 prices < 14 -> NA]:",
     suppressWarnings(stoch_rsi(data10, period = 14, k_period = 3, d_period = 3)))
show("stoch_rsi(data, period = 5, k_period = 3, d_period = 3):",
     stoch_rsi(data10, period = 5, k_period = 3, d_period = 3))
show("crossover(arr1, arr2):", crossover(arr1, arr2))
show("crossunder(arr1, arr2):", crossunder(arr1, arr2))

cat("=== Tests ===\n")
# ---- SMA ----------------------------------------------------------------------
check("sma: hand values (37, 47, 53, 60, 65, 71, 70) / 3",
      near(sma(data9, 3), c(37, 47, 53, 60, 65, 71, 70) / 3))
check("sma: length = n - period + 1", length(sma(data9, 3)) == 7)
check("sma: period = 1 returns the data", near(sma(data9, 1), data9))
check("sma: period = n returns the mean", near(sma(data9, 9), mean(data9)))
check("sma: error when data is shorter than period",
      inherits(try(sma(1:3, 5), silent = TRUE), "try-error"))
if (has_ttr) check("sma: equals TTR::SMA (non-NA part)",
                   near(sma(data9, 3), as.numeric(na.omit(TTR::SMA(data9, 3)))))

# ---- EMA ----------------------------------------------------------------------
e <- ema(data9, 3)
check("ema: first value = first data point (10)", e[1] == 10)
check("ema: second value = (12 - 10) * 0.5 + 10 = 11", near(e[2], 11))
check("ema: third value = (15 - 11) * 0.5 + 11 = 13", near(e[3], 13))
check("ema: same length as data", length(e) == length(data9))
check("ema: constant series stays constant", near(ema(rep(5, 10), 4), rep(5, 10)))
if (has_ttr) {
  # TTR::EMA with n = 1 starts from the first value; ratio sets 2 / (period + 1)
  t_ema <- as.numeric(suppressWarnings(TTR::EMA(data9, n = 1, ratio = 2 / (3 + 1))))
  check("ema: equals TTR::EMA seeded with the first value", near(e, t_ema))
}

# ---- MACD ---------------------------------------------------------------------
m <- macd(data7, 3, 5, 2)
check("macd: macd_line = ema(3) - ema(5)", near(m$macd_line, ema(data7, 3) - ema(data7, 5)))
check("macd: signal_line = ema(macd_line, 2)", near(m$signal_line, ema(m$macd_line, 2)))
check("macd: histogram = macd_line - signal_line", near(m$histogram, m$macd_line - m$signal_line))
check("macd: returns macd_line, signal_line, histogram",
      identical(names(m), c("macd_line", "signal_line", "histogram")))
check("macd: rising prices give a positive MACD line", all(m$macd_line[-1] > 0))
if (has_ttr) {
  seeded <- function(x, n) suppressWarnings(TTR::EMA(x, n = 1, ratio = 2 / (n + 1)))
  t_macd <- as.numeric(seeded(data7, 3) - seeded(data7, 5))
  check("macd: equals the difference of two TTR EMAs", near(m$macd_line, t_macd))
  check("macd: signal equals TTR EMA of the MACD line",
        near(m$signal_line, as.numeric(seeded(t_macd, 2))))
}

# ---- Standard deviation -------------------------------------------------------
n9 <- length(data9)
check("stdev: equals sd(x) * sqrt((n - 1) / n)",
      near(stdev(data9), sd(data9) * sqrt((n9 - 1) / n9)))
check("stdev: hand value sqrt(220.2222 / 9) = 4.946629", near(stdev(data9), 4.946629, 1e-6))
check("stdev: constant data gives 0", stdev(rep(7, 5)) == 0)
check("stdev: c(2, 4, 4, 4, 5, 5, 7, 9) gives exactly 2",
      near(stdev(c(2, 4, 4, 4, 5, 5, 7, 9)), 2))

# ---- Linear regression --------------------------------------------------------
lr  <- linreg(data9, 5, 1)
sub <- data9[max(1, 9 - 5 + 1):min(9, 9 - 1)]   # window from the pseudocode: data[5:8]
fit <- lm(sub ~ seq_along(sub))
check("linreg: uses data[5:8] and predictions equal lm() fitted values",
      length(sub) == 4 && near(lr$predicted_values, as.numeric(fitted(fit))))
check("linreg: slope equals lm()", near(lr$slope, unname(coef(fit)[2])))
check("linreg: intercept equals lm()", near(lr$intercept, unname(coef(fit)[1])))
lr0  <- linreg(data9, 9, 0)
fit0 <- lm(data9 ~ seq_along(data9))
check("linreg: offset 0 over all data equals lm()",
      near(c(lr0$intercept, lr0$slope), unname(coef(fit0))))
check("linreg: perfect line y = 2x + 1 gives slope 2, intercept 1",
      near(unlist(linreg(2 * (1:6) + 1, 6, 0)[1:2]), c(2, 1)))
check("linreg: error when length > n",
      inherits(try(linreg(data9, 20, 1), silent = TRUE), "try-error"))
check("linreg: error when offset >= length",
      inherits(try(linreg(data9, 5, 5), silent = TRUE), "try-error"))

# ---- RSI ----------------------------------------------------------------------
r <- rsi(data10, 5)
# Hand check of the first value with the pseudocode: changes 5, -2, 7, -3, -3, 9
g <- c(5, 0, 7, 0, 0, 9); l <- c(0, 2, 0, 3, 3, 0)
ag <- (mean(g[1:5]) * 4 + g[5]) / 5
al <- (mean(l[1:5]) * 4 + l[5]) / 5
check("rsi: first 5 values are NA", all(is.na(r[1:5])))
check("rsi: value 6 matches the hand calculation", near(r[6], 100 - 100 / (1 + ag / al)))
check("rsi: all values between 0 and 100", all(r[!is.na(r)] >= 0 & r[!is.na(r)] <= 100))
check("rsi: only gains gives 100", all(rsi(1:20, 5)[6:20] == 100))
check("rsi: only losses gives 0", all(rsi(20:1, 5)[6:20] == 0))
check("rsi: too little data gives NA (with a warning)",
      all(is.na(suppressWarnings(rsi(1:3, 5)))))
if (has_ttr) {
  set.seed(664430351)
  px <- 100 + cumsum(rnorm(300))
  diffs <- abs(rsi(px, 14) - as.numeric(TTR::RSI(px, 14)))
  check("rsi: converges to TTR::RSI (difference < 0.01 after day 115)",
        max(diffs[115:300]) < 0.01)
  cat(sprintf("       max |rsi - TTR::RSI|: days 15-35 = %.4f, days 115-300 = %.6f\n",
              max(diffs[15:35], na.rm = TRUE), max(diffs[115:300])))
}

# ---- Stochastic RSI -----------------------------------------------------------
s  <- stoch_rsi(data10, 5, 3, 3)
vr <- r[!is.na(r)]
kv <- (vr - min(vr)) / (max(vr) - min(vr))
check("stoch_rsi: k_line = sma(min-max scaled RSI, 3)", near(s$k_line, sma(kv, 3)))
check("stoch_rsi: d_line = sma(k_line, 3)", near(s$d_line, sma(s$k_line, 3)))
check("stoch_rsi: values between 0 and 1",
      all(c(s$k_line, s$d_line) >= 0 & c(s$k_line, s$d_line) <= 1))
check("stoch_rsi: course example (period 14, 10 prices) returns NA with a warning",
      is.na(suppressWarnings(stoch_rsi(data10, 14, 3, 3))$k_line))

# ---- Crossover / crossunder ---------------------------------------------------
co <- crossover(arr1, arr2)
cu <- crossunder(arr1, arr2)
check("crossover: course example gives Up at point 4 only",
      identical(co, c("None", "None", "None", "Up", "None", "None", "None", "None", "None")))
check("crossover: Down when arr1 falls below arr2",
      identical(crossover(c(5, 3), c(4, 4)), c("None", "Down")))
check("crossover: error on different lengths",
      inherits(try(crossover(1:3, 1:4), silent = TRUE), "try-error"))
check("crossunder: course example has no crossunder",
      identical(cu, c("None", rep("False", 8))))
check("crossunder: True when arr1 crosses under arr2",
      identical(crossunder(c(5, 3, 2), c(4, 4, 4)), c("None", "True", "False")))
check("crossunder: error on different lengths",
      inherits(try(crossunder(1:3, 1:4), silent = TRUE), "try-error"))
check("crossunder True exactly where crossover is Down",
      identical(crossunder(arr2, arr1) == "True", crossover(arr2, arr1) == "Down"))

cat(sprintf("\n=== %d passed, %d failed ===\n", passed, failed))
