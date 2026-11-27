# ==============================================================================
# trading_demo.R - Data frames, filters and trading rules with my indicators
# BDA400 - Assignment 5: Technical Analysis using R, Development Phase
# Author: Paramjeet Singh (Student ID: 664430351)
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for reviewing
# my base R translation of the course pseudocode and suggesting test cases.
# Prompts used: see Appendix_Prompts.md. I verified outputs using the test
# file test_indicators.R, TTR reference values and manual spot-checks of the
# signal dates on the charts. All final calculations are done by myself. I am
# responsible for the accuracy and originality of this work.
#
# Run from the A05 folder:  Rscript trading_demo.R
# Base R only. Price data: data/<SYMBOL>.csv (daily OHLCV downloaded from
# Yahoo Finance with quantmod in Assignment 2, 2025-01-02 to 2026-11-27).
# This is a learning exercise, not investment advice.
# ==============================================================================

for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R", "rsi.R",
            "stoch_rsi.R", "crossover.R", "crossunder.R")) source(f)
dir.create("output", showWarnings = FALSE)
options(width = 140)

# Pads an indicator that is shorter than the data (e.g. sma) with leading NAs
pad_front <- function(x, n) c(rep(NA_real_, n - length(x)), x)

# ------------------------------------------------------------------------------
# 1. Build a data frame for each stock symbol
# ------------------------------------------------------------------------------
symbols <- trimws(readLines("portfolio.txt"))
symbols <- symbols[symbols != ""]

load_stock <- function(symbol, folder = "data") {
  df <- read.csv(file.path(folder, paste0(symbol, ".csv")))
  df$Date   <- as.Date(df$Date)
  df$Symbol <- symbol
  df <- df[order(df$Date), c("Symbol", "Date", "Open", "High", "Low", "Close",
                             "Volume", "Adjusted")]
  rownames(df) <- NULL
  df
}
stocks <- lapply(symbols, load_stock)
names(stocks) <- symbols

cat("=== 1. Data frames ===\n")
for (s in symbols) cat(sprintf("%-6s %d rows  %s to %s\n", s, nrow(stocks[[s]]),
                               min(stocks[[s]]$Date), max(stocks[[s]]$Date)))
cat("\nFirst rows of AAPL:\n"); print(head(stocks$AAPL, 5))

# ------------------------------------------------------------------------------
# 2. Add the technical indicators to each data frame
# ------------------------------------------------------------------------------
add_indicators <- function(df) {
  n <- nrow(df); cl <- df$Close
  df$SMA20  <- pad_front(sma(cl, 20), n)
  df$SMA50  <- pad_front(sma(cl, 50), n)
  df$EMA12  <- ema(cl, 12)
  m <- macd(cl, 12, 26, 9)
  df$MACD <- m$macd_line; df$MACD_Signal <- m$signal_line; df$MACD_Hist <- m$histogram
  df$RSI14 <- rsi(cl, 14)
  sr <- stoch_rsi(cl, 14, 3, 3)
  df$StochK <- pad_front(sr$k_line, n)
  df$StochD <- pad_front(sr$d_line, n)
  # 20-day rolling volatility (population SD of daily returns, in %)
  ret <- c(NA, diff(cl) / cl[-n]) * 100
  df$Vol20 <- NA_real_
  for (i in 21:n) df$Vol20[i] <- stdev(ret[(i - 19):i])
  df$SMA_Cross <- crossover(df$SMA20, df$SMA50)
  df$MACD_Under <- crossunder(df$MACD, df$MACD_Signal)
  df
}
stocks <- lapply(stocks, add_indicators)

# ------------------------------------------------------------------------------
# 3. Filters: time period, time frame and data source (column)
# ------------------------------------------------------------------------------
filter_period <- function(df, from, to) df[df$Date >= as.Date(from) & df$Date <= as.Date(to), ]

to_weekly <- function(df) {                     # daily -> weekly bars (time frame)
  wk <- format(df$Date, "%G-W%V")
  out <- do.call(rbind, lapply(split(df, wk), function(w) data.frame(
    Symbol = w$Symbol[1], Week = format(w$Date[1], "%G-W%V"), Date = max(w$Date),
    Open = w$Open[1], High = max(w$High), Low = min(w$Low),
    Close = w$Close[nrow(w)], Volume = sum(w$Volume))))
  out <- out[order(out$Date), ]; rownames(out) <- NULL; out
}

select_source <- function(df, source = "Close") df[[source]]   # data source

cat("\n=== 3. Filters ===\n")
q3 <- filter_period(stocks$NVDA, "2026-07-01", "2026-09-30")
cat(sprintf("Time period filter: NVDA Q3 2026 has %d trading days, close %.2f -> %.2f\n",
            nrow(q3), q3$Close[1], q3$Close[nrow(q3)]))
wk <- to_weekly(stocks$MSFT)
cat(sprintf("Time frame filter: MSFT %d daily bars -> %d weekly bars; weekly RSI(14) now %.1f\n",
            nrow(stocks$MSFT), nrow(wk), tail(rsi(wk$Close, 14), 1)))
hl2 <- (select_source(stocks$AAPL, "High") + select_source(stocks$AAPL, "Low")) / 2
cat(sprintf("Data source filter: AAPL SMA20 of Close %.2f vs of (High+Low)/2 %.2f\n",
            tail(sma(select_source(stocks$AAPL, "Close"), 20), 1), tail(sma(hl2, 20), 1)))

# Linear regression trend over the last 60 closes for every stock
trend <- do.call(rbind, lapply(stocks, function(df) {
  lr <- linreg(df$Close, 60, 0)
  data.frame(Symbol = df$Symbol[1], Slope_per_day = round(lr$slope, 3),
             Slope_pct = round(100 * lr$slope / mean(tail(df$Close, 60)), 3))
}))

# ------------------------------------------------------------------------------
# 4. Screen stocks with indicator criteria (latest day)
# ------------------------------------------------------------------------------
latest <- do.call(rbind, lapply(stocks, function(df) {
  x <- df[nrow(df), ]
  data.frame(Symbol = x$Symbol, Date = x$Date, Close = round(x$Close, 2),
             SMA20 = round(x$SMA20, 2), SMA50 = round(x$SMA50, 2),
             RSI14 = round(x$RSI14, 1), MACD_Hist = round(x$MACD_Hist, 3),
             StochK = round(x$StochK, 3), Vol20 = round(x$Vol20, 2))
}))
latest <- merge(latest, trend, by = "Symbol")
latest$Uptrend     <- latest$Close > latest$SMA50 & latest$SMA20 > latest$SMA50
latest$Not_Overbought <- latest$RSI14 < 70
latest$Momentum_Up <- latest$MACD_Hist > 0
latest$Rising_Line <- latest$Slope_per_day > 0
latest$Passes_Screen <- with(latest, Uptrend & Not_Overbought & Momentum_Up & Rising_Line)
cat("\n=== 4. Screen (latest day) ===\n"); print(latest, row.names = FALSE)
cat("\nStocks passing all four criteria:",
    if (any(latest$Passes_Screen)) paste(latest$Symbol[latest$Passes_Screen], collapse = ", ") else "none", "\n")
write.csv(latest, "output/screen_latest.csv", row.names = FALSE)

# ------------------------------------------------------------------------------
# 5. Trading rules -> buy / sell signals and a simple back-test
#    BUY : SMA20 crosses over SMA50 ("Up") and RSI14 < 70
#    SELL: SMA20 crosses under SMA50 ("Down") or MACD crosses under its
#          signal line while RSI14 > 70 (take profit when overbought)
#    Long only, one position at a time, trade at the close of the signal day.
# ------------------------------------------------------------------------------
apply_rules <- function(df) {
  df$Signal <- "Hold"; in_pos <- FALSE
  for (i in seq_len(nrow(df))) {
    if (is.na(df$RSI14[i])) next
    buy  <- df$SMA_Cross[i] == "Up" && df$RSI14[i] < 70
    sell <- df$SMA_Cross[i] == "Down" || (df$MACD_Under[i] == "True" && df$RSI14[i] > 70)
    if (!in_pos && buy)  { df$Signal[i] <- "BUY";  in_pos <- TRUE }
    else if (in_pos && sell) { df$Signal[i] <- "SELL"; in_pos <- FALSE }
  }
  df
}
backtest <- function(df) {
  b <- which(df$Signal == "BUY"); s <- which(df$Signal == "SELL")
  trades <- do.call(rbind, lapply(seq_along(b), function(k) {
    out <- s[s > b[k]][1]; open <- is.na(out); if (open) out <- nrow(df)
    data.frame(Symbol = df$Symbol[1], Buy_Date = df$Date[b[k]], Buy = round(df$Close[b[k]], 2),
               Sell_Date = df$Date[out], Sell = round(df$Close[out], 2),
               Return_pct = round(100 * (df$Close[out] / df$Close[b[k]] - 1), 2),
               Status = if (open) "Open" else "Closed")
  }))
  trades
}
stocks <- lapply(stocks, apply_rules)
trades <- do.call(rbind, lapply(stocks, backtest))
rownames(trades) <- NULL
cat("\n=== 5. Trades from the rules ===\n"); print(trades, row.names = FALSE)

summary_tbl <- do.call(rbind, lapply(stocks, function(df) {
  t <- trades[trades$Symbol == df$Symbol[1], ]
  data.frame(Symbol = df$Symbol[1], Trades = nrow(t),
             Wins = sum(t$Return_pct > 0),
             Strategy_pct = round(100 * (prod(1 + t$Return_pct / 100) - 1), 2),
             BuyHold_pct = round(100 * (df$Close[nrow(df)] / df$Close[1] - 1), 2))
}))
rownames(summary_tbl) <- NULL
cat("\nStrategy vs buy-and-hold (compounded trade returns):\n"); print(summary_tbl, row.names = FALSE)
write.csv(trades, "output/trades.csv", row.names = FALSE)
write.csv(summary_tbl, "output/strategy_summary.csv", row.names = FALSE)
for (s in symbols) write.csv(stocks[[s]], file.path("output", paste0(s, "_indicators.csv")), row.names = FALSE)

# ------------------------------------------------------------------------------
# 6. Charts (base R graphics)
# ------------------------------------------------------------------------------
plot_stock <- function(df) {
  png(file.path("output", paste0(df$Symbol[1], "_signals.png")), width = 1100, height = 900, res = 110)
  layout(matrix(1:3), heights = c(3, 1.4, 1.4)); par(mar = c(2, 4, 2.5, 1))
  plot(df$Date, df$Close, type = "l", col = "grey30", xlab = "", ylab = "Price (USD)",
       main = paste(df$Symbol[1], "- Close, SMA20/SMA50 and rule signals"))
  lines(df$Date, df$SMA20, col = "#1f77b4", lwd = 1.5)
  lines(df$Date, df$SMA50, col = "#ff7f0e", lwd = 1.5)
  b <- df$Signal == "BUY"; s <- df$Signal == "SELL"
  points(df$Date[b], df$Close[b], pch = 24, bg = "#2ca02c", col = "#2ca02c", cex = 1.6)
  points(df$Date[s], df$Close[s], pch = 25, bg = "#d62728", col = "#d62728", cex = 1.6)
  legend("topleft", c("Close", "SMA20", "SMA50", "BUY", "SELL"), bty = "n", cex = 0.85,
         col = c("grey30", "#1f77b4", "#ff7f0e", "#2ca02c", "#d62728"),
         lty = c(1, 1, 1, NA, NA), pch = c(NA, NA, NA, 24, 25),
         pt.bg = c(NA, NA, NA, "#2ca02c", "#d62728"))
  plot(df$Date, df$RSI14, type = "l", col = "#9467bd", ylim = c(0, 100), xlab = "", ylab = "RSI(14)")
  abline(h = c(30, 70), lty = 2, col = "grey50")
  plot(df$Date, df$MACD_Hist, type = "h", col = ifelse(df$MACD_Hist >= 0, "#2ca02c", "#d62728"),
       xlab = "", ylab = "MACD", ylim = range(c(df$MACD, df$MACD_Signal, df$MACD_Hist), na.rm = TRUE))
  lines(df$Date, df$MACD, col = "#1f77b4"); lines(df$Date, df$MACD_Signal, col = "#ff7f0e")
  dev.off()
}
invisible(lapply(stocks, plot_stock))
cat("\nCharts and CSV files written to the output/ folder.\n")
