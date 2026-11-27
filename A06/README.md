# Assignment 6 - Technical Analysis using R, Visualization Phase

**Author:** Paramjeet Singh · **Student ID:** 664430351 · **Course:** BDA400

This is an interactive **R Shiny portfolio dashboard**. It downloads daily prices from **Yahoo Finance** with `quantmod`, falling back to a local CSV cache when Yahoo can't be reached. It shows the prices as **candlestick, line, area or OHLC bar** charts on a **daily, weekly or monthly** time frame. **Moving averages, Bollinger Bands, RSI, MACD and volume** can each be switched on or off. The bars are annotated with **BUY / SELL / HOLD** signals from five trading rules whose parameters you can change. The dashboard also includes a back-test and a portfolio overview.

![Dashboard](screenshots/app_01_default_candlestick.png)

## How to run

```r
# from the repository folder
shiny::runApp("A06")
```

You can also open `A06/app.R` in RStudio and click **Run App**. Any missing packages (`shiny`, `ggplot2`, `quantmod`, `TTR`, `xts`, `zoo`, `bslib`, `patchwork`, `scales`) are installed automatically.

## Files

| File | Purpose |
|------|---------|
| `app.R` | The whole dashboard in one script, organised in sections STEP 1 to STEP 4 |
| `portfolio.txt` | Portfolio symbols (AAPL, MSFT, GOOGL, AMZN, NVDA) |
| `data/` | Local CSV cache, refreshed after each Yahoo download |
| `test_dashboard.R` / `test_output_log.txt` | 29 checks covering data, indicators, rules and the Shiny server (`testServer`); all 29 pass |
| `screenshots/` | Screenshots of the running app and the example charts |
| `Appendix_Prompts.md` | The AI prompts used and the changes I made |
| `ParamjeetSingh_BDA400_A06.docx` | Report covering each step, with code, screenshots and tests |
| `ParamjeetSingh_BDA400_A06_CoverPage.docx` | Cover page (name, title, description, repository link) |

## Features by assignment step

| Step | What the dashboard does |
|------|-------------------------|
| 1. Data collection | Yahoo Finance via `getSymbols()`, with `tryCatch` error handling and a local CSV fallback. Missing values are filled with `na.locf`, and 400 days of warm-up history are loaded before the start date |
| 2. Visualization | `page_sidebar` layout with `dateRangeInput("date_range")`, `selectInput("time_frame")`, a symbol picker or free-text symbol, a choice of 4 chart types, value boxes and 4 tabs |
| 3. Indicators | SMA/EMA, Bollinger Bands, RSI, MACD and Volume, each toggled with check boxes. All periods are editable. Panels are stacked with `patchwork` |
| 4. Trading rules | The template MA state rule, plus 5 event rules: MA Crossover, MA + RSI filter, MACD Crossover, RSI Reversal and Bollinger Bounce. BUY/SELL arrows and labels mark the bars, open positions are shaded, and Hold labels are optional. Trades and the back-test appear in the Signals tab |

This is a learning exercise, not investment advice.
