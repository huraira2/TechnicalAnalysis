# Assignment 2 - Technical Analysis using R, Preliminary Stage

**Author:** Paramjeet Singh · **Student ID:** 664430351

This is the first stage of a three-stage technical analysis project. It reads a
list of stock symbols, downloads daily prices from Yahoo Finance with
`quantmod`, computes basic statistics and displays the data and charts.

## Files

| File | Description |
|------|-------------|
| `portfolio.txt` | Stock symbols, one per line (AAPL, MSFT, GOOGL, AMZN, NVDA) |
| `technical_analysis.R` | All functions: `read_portfolio()`, `load_stock_data()`, `calculate_statistics()`, display and plotting utilities, `main()` |
| `technical_analysis.Rmd` | R Markdown report that runs the functions and shows tables and charts |
| `technical_analysis.html` | Knitted report |
| `output/` | Statistics CSV, per-stock data CSVs and charts |
| `ParamjeetSingh_BDA400_A02.docx` | Assignment report with step-by-step instructions and screenshots |
| `ParamjeetSingh_BDA400_A02_CoverPage.docx` | Cover page with the repository link |

## How to run

```r
setwd("path/to/TechnicalAnalysis/A02")
source("technical_analysis.R")
results <- main()              # downloads data, prints tables, saves output/
rmarkdown::render("technical_analysis.Rmd")
```

## Main functions

| Function | Purpose |
|----------|---------|
| `read_portfolio()` | Reads symbols from `portfolio.txt` |
| `load_stock_data()` | Downloads OHLCV data for each symbol; returns a named list of data frames |
| `calculate_statistics()` | 20/50-day SMA, mean, median, mode, standard deviation, min, max, volume, return volatility |
| `display_stock_data()` | Prints first and last rows of a stock's data frame |
| `display_quote_summary()` | Yahoo-Finance-style quote summary |
| `display_statistics()` | Comparison table for all stocks |
| `plot_candlestick()`, `plot_price_ma()`, `plot_portfolio_performance()`, `plot_statistics()` | Charts |

![Portfolio performance](output/portfolio_performance.png)
