# Assignment 5 - Technical Analysis using R, Development Phase

**Author:** Paramjeet Singh · **Student ID:** 664430351 · **Course:** BDA400

These are nine technical analysis indicators written in **base R only** (no packages). Each one is in its own file and uses the function name and arguments from the course template.

| File | Function |
|------|----------|
| `sma.R` | `sma(data, period)` |
| `ema.R` | `ema(data, period)` |
| `macd.R` | `macd(data, short_period, long_period, signal_period)` (sources `ema.R`) |
| `stdev.R` | `stdev(data)` (population SD) |
| `linreg.R` | `linreg(regressionSource, regressionLength, regressionOffset)` |
| `rsi.R` | `rsi(data, period)` (Wilder's smoothing) |
| `stoch_rsi.R` | `stoch_rsi(data, period, k_period, d_period)` (sources `rsi.R`, `sma.R`) |
| `crossover.R` | `crossover(arr1, arr2)` returns `"Up"` / `"Down"` / `"None"` |
| `crossunder.R` | `crossunder(arr1, arr2)` returns `"None"` first, then `"True"` / `"False"` |

The other files are:

| File | Purpose |
|------|---------|
| `test_indicators.R` | Runs the course examples and 48 tests against TTR, `sd()`, `lm()` and hand values |
| `trading_demo.R` | Builds a data frame per stock, applies filters, screens stocks, runs trading rules and draws charts |
| `portfolio.txt`, `data/` | Stock symbols and daily OHLCV data for 2025-01-02 to 2026-11-27 |
| `output/` | Test log, demo log, indicator CSVs, `trades.csv`, `strategy_summary.csv`, `*_signals.png` |
| `verification.xlsx` | Excel recalculation of the course examples |
| `Appendix_Prompts.md` | The AI prompts used and the changes I made |
| `ParamjeetSingh_BDA400_A05.docx` | Report explaining each implementation and how to run it |
| `ParamjeetSingh_BDA400_A05_CoverPage.docx` | Cover page with the repository link |

## How to run

```r
setwd("TechnicalAnalysis/A05")
source("sma.R")                      # or any other indicator file
sma(c(10, 12, 15, 20, 18, 22, 25, 24, 21), period = 3)

source("test_indicators.R")          # ends with: 48 passed, 0 failed
source("trading_demo.R")             # writes results and charts to output/
```

TTR is optional. The tests use it only as a reference to compare against.
