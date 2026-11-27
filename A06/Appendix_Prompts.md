# Appendix - AI Prompts Used

**Assignment 6: Technical Analysis using R, Visualization Phase** · Paramjeet Singh (664430351) · BDA400

> **AI Assistance Declaration:** I used Claude (Anthropic, Opus 5.5) for
> suggesting the Shiny layout, the ggplot2 candlestick code and test ideas.
> Prompts used: listed below. I verified outputs using `test_dashboard.R`
> (29 checks with `shiny::testServer`, a cross-check of every signal against
> my own A05 `crossover()` function, and TTR values) and by comparing the chart
> annotations with the signal table. All final calculations are done by
> myself. I am responsible for the accuracy and originality of this work.

| Item | Detail |
|------|--------|
| AI tool | Claude (Anthropic), model Opus 5.5 |
| Date | 2026-11-28 |
| Data shared with AI | None. Only questions about code |

## P1 - Layout
```text
Suggest a Shiny layout for a stock dashboard with a sidebar for the date range, time frame, chart type and indicator check boxes, and tabs for the chart and the signals.
```
*Key response:* use `bslib::page_sidebar()` with value boxes and `navset_card_tab()`.
*What I did:* grouped the widgets in an accordion, kept the input IDs from the assignment (`date_range`, `time_frame`, `technical_indicators`), and added the Portfolio and Data tabs.

## P2 - Candlestick in ggplot2
```text
How can I draw a candlestick chart in ggplot2 without an extra package?
```
*Key response:* draw the high-low wick with `geom_segment()` and the open-close body with `geom_rect()`, coloured by direction.
*What I did:* calculated the bar width from the median gap between dates so weekly and monthly bars aren't too thin, and added an OHLC bar version myself.

## P3 - RSI and MACD with the price
```text
RSI and MACD have different scales from the price. How do I show them with the price chart and turn them on and off?
```
*Key response:* use separate panels that share the date axis, combined with `patchwork`.
*What I did:* `build_dashboard_chart()` adds a panel only when its check box is selected and uses the same x-limits for every panel.

## P4 - Errors and missing data
```text
How should my app handle a Yahoo Finance download error or missing values?
```
*Key response:* wrap `getSymbols()` in `tryCatch()`, use `validate(need())` for messages, and fill gaps with `na.locf()`.
*What I did:* added the local CSV cache as a second source, a symbol format check, and 400 days of warm-up history so the moving averages start on day 1.

## P5 - Testing
```text
How can I test a Shiny app's server logic automatically?
```
*Key response:* use `shiny::testServer()` with `session$setInputs()`.
*What I did:* wrote 29 checks, including a cross-check that every BUY/SELL matches my own A05 `crossover()` function.

## What I changed myself

| Change | Reason |
|--------|--------|
| Event signals (Buy opens, Sell closes) in addition to the template state rule | The template labels every bar Buy or Sell, which is not tradable |
| Five rules with editable parameters | Rubric: "sophisticated trading rules with customizable parameters" |
| Validation (short MA < long MA, oversold < overbought) | Wrong inputs gave empty charts |
| Value boxes show "-" on errors | They repeated the long error text |
