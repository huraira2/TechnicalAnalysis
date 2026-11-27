# ==============================================================================
# test_dashboard.R - Checks for the Assignment 6 portfolio dashboard
# BDA400 - Assignment 6: Technical Analysis using R, Visualization Phase
# Author: Paramjeet Singh (Student ID: 664430351)
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for
# suggesting the Shiny layout, the ggplot2 candlestick code and test ideas.
# Prompts used: see Appendix_Prompts.md. I verified outputs using this file
# (shiny::testServer, my own A05 crossover() function and TTR values) and by
# comparing the chart annotations with the signal table. All final
# calculations are done by myself. I am responsible for the accuracy and
# originality of this work.
#
# Run from the A06 folder:  Rscript test_dashboard.R
# Uses the local CSV cache so the checks give the same result offline.
# ==============================================================================

app <- shiny::shinyAppFile("app.R")          # loads all functions of the app
env <- environment(app$serverFuncSource())   # environment holding the app functions
for (nm in ls(env)) assign(nm, get(nm, env))
source("../A05/crossover.R")                 # my own base R crossover() from A05

passed <- 0; failed <- 0
check <- function(name, ok) {
  ok <- isTRUE(ok); cat(sprintf("[%s] %s\n", if (ok) "PASS" else "FAIL", name))
  if (ok) passed <<- passed + 1 else failed <<- failed + 1
}
dir.create("screenshots", showWarnings = FALSE)
P <- list(ma_type = "SMA", ma_short = 20, ma_long = 50, bb_n = 20, bb_sd = 2, rsi_n = 14,
          rsi_os = 30, rsi_ob = 70, macd_fast = 12, macd_slow = 26, macd_sig = 9)

cat("=== STEP 1: data collection ===\n")
r <- fetch_stock("AAPL", as.Date("2025-01-01"), as.Date("2026-11-27"), "Local CSV cache")
check("local CSV cache returns AAPL data", !is.null(r$data) && NROW(r$data) > 400)
check("columns are Open/High/Low/Close/Volume/Adjusted",
      identical(colnames(r$data), c("Open", "High", "Low", "Close", "Volume", "Adjusted")))
check("no missing prices after cleaning", !anyNA(r$data[, 1:4]))
bad <- fetch_stock("NOT_A_REAL_TICKER_123", Sys.Date() - 30, Sys.Date(), "Local CSV cache")
check("unknown symbol gives a clear message instead of an error", is.null(bad$data) && nzchar(bad$message))
check("invalid characters are rejected", is.null(fetch_stock("AA PL;", Sys.Date() - 30, Sys.Date())$data))
x <- r$data; x[5, "Close"] <- NA
check("a missing close is filled by na.locf", !anyNA(clean_ohlcv(x)$Close))
wk <- apply_time_frame(r$data, "Weekly"); mo <- apply_time_frame(r$data, "Monthly")
check("weekly bars: about 1/5 of the daily bars", abs(NROW(wk) - NROW(r$data) / 5) < 10)
check("monthly bars: 23 months", NROW(mo) == 23)
check("weekly high = max of the daily highs in that week",
      as.numeric(wk$High[3]) == max(r$data$High[paste0(format(zoo::index(wk)[3] - 6), "/", format(zoo::index(wk)[3]))]))

cat("\n=== STEP 3: indicators ===\n")
df <- add_indicators(r$data[, 1:5], P)
check("SMA 20 equals TTR::SMA", isTRUE(all.equal(df$MA_short, as.numeric(TTR::SMA(df$Close, 20)))))
check("RSI between 0 and 100", all(df$RSI >= 0 & df$RSI <= 100, na.rm = TRUE))
check("MACD histogram = MACD - signal", isTRUE(all.equal(df$MACD_hist, df$MACD - df$MACD_signal)))
check("Bollinger: lower < middle < upper", all(df$BB_dn < df$BB_mid & df$BB_mid < df$BB_up, na.rm = TRUE))

cat("\n=== STEP 4: trading rules ===\n")
sig <- generate_signals(df, "MA Crossover", P)
co  <- crossover(sig$MA_short, sig$MA_long)          # independent A05 implementation
check("every Buy is on an 'Up' crossover from my A05 crossover()", all(co[sig$Signal == "Buy"] == "Up"))
check("every Sell is on a 'Down' crossover from my A05 crossover()", all(co[sig$Signal == "Sell"] == "Down"))
check("all A05 crossovers become signals (alternating long-only)",
      sum(sig$Signal != "Hold") == sum(co != "None") - (co[co != "None"][1] == "Down"))
check("Buy and Sell alternate, starting with Buy",
      all(rle(sig$Signal[sig$Signal != "Hold"])$lengths == 1) && sig$Signal[sig$Signal != "Hold"][1] == "Buy")
check("template state rule: Buy when short MA > long MA",
      all(sig$Signal_State[which(sig$MA_short > sig$MA_long)] == "Buy"))
f <- generate_signals(df, "MA Crossover + RSI filter", P)
check("RSI filter: no Buy when RSI >= 70", all(f$RSI[f$Signal == "Buy"] < 70))
m <- generate_signals(df, "MACD Crossover", P)
check("MACD rule: Buy bars have MACD > signal", all(m$MACD[m$Signal == "Buy"] > m$MACD_signal[m$Signal == "Buy"]))
rr <- generate_signals(df, "RSI Reversal", P)
check("RSI rule: Buy bars have RSI just above 30", all(rr$RSI[rr$Signal == "Buy"] > 30))
toy <- data.frame(Date = Sys.Date() + 0:5, Open = 1, High = 2, Low = 0, Close = 1, MA_short = c(1, 1, 3, 3, 1, 1),
                  MA_long = 2, RSI = 50, MACD = 0, MACD_signal = 0, BB_up = 3, BB_dn = 0, BB_mid = 1)
check("toy example: Buy on bar 3, Sell on bar 5",
      identical(generate_signals(toy, "MA Crossover", P)$Signal, c("Hold", "Hold", "Buy", "Hold", "Sell", "Hold")))
bt <- backtest(sig)
check("back-test return = sell / buy - 1", isTRUE(all.equal(bt$`Return %`[1],
      round(100 * (bt$`Sell price`[1] / bt$`Buy price`[1] - 1), 2), tolerance = 0.01)))

cat("\n=== Shiny server (testServer) ===\n")
shiny::testServer(app, {
  session$setInputs(symbol = "NVDA", custom_symbol = "", data_source = "Local CSV cache",
                    date_range = as.Date(c("2025-06-01", "2026-11-27")), time_frame = "Daily",
                    chart_type = "Candlestick", technical_indicators = c("Moving Averages", "RSI", "MACD"),
                    ma_type = "SMA", ma_short = 20, ma_long = 50, bb_n = 20, bb_sd = 2, rsi_n = 14,
                    rsi_os = 30, rsi_ob = 70, macd_fast = 12, macd_slow = 26, macd_sig = 9,
                    rule = "MA Crossover", annotate = TRUE, shade = TRUE, show_hold = FALSE)
  session$elapse(1000)
  d <- chart_data()
  check("server: data filtered to the date range", min(d$Date) >= as.Date("2025-06-01") && max(d$Date) <= as.Date("2026-11-27"))
  check("server: MA exists on the first bar (warm-up history)", !is.na(d$MA_long[1]))
  check("server: chart renders", !is.null(output$stock_chart))
  check("server: value box shows the last close", grepl("^\\$", output$vb_close))
  session$setInputs(time_frame = "Weekly"); session$elapse(100)
  check("server: weekly time frame has fewer bars", nrow(chart_data()) < nrow(d))
  session$setInputs(ma_short = 60); session$elapse(100)
  check("server: short MA >= long MA is rejected with a message",
        inherits(try(params(), silent = TRUE), "try-error") || inherits(tryCatch(params(), error = function(e) e), "error"))
})

cat("\n=== Saving example charts (for the report) ===\n")
save_chart <- function(file, sym, ct, ind, rule, from = "2025-06-01", tf = "Daily", h = 9) {
  rr <- fetch_stock(sym, as.Date(from) - 400, as.Date("2026-11-27"), "Local CSV cache")
  dd <- add_indicators(apply_time_frame(rr$data, tf), P)
  dd <- generate_signals(subset(dd, Date >= as.Date(from)), rule, P)
  g <- build_dashboard_chart(dd, ct, ind, P, sym, tf)
  ggplot2::ggsave(file.path("screenshots", file), g, width = 11, height = h, dpi = 100, bg = "white")
  cat("saved", file, "\n")
}
save_chart("chart_candlestick_ma_rsi_macd.png", "AAPL", "Candlestick", c("Moving Averages", "RSI", "MACD"), "MA Crossover")
save_chart("chart_line_bollinger.png", "MSFT", "Line", c("Bollinger Bands", "Volume"), "Bollinger Bounce", h = 7)
save_chart("chart_area_weekly.png", "NVDA", "Area", c("Moving Averages", "RSI"), "MA Crossover + RSI filter",
           from = "2025-01-01", tf = "Weekly", h = 7)
save_chart("chart_ohlc_macd_rule.png", "GOOGL", "OHLC Bars", c("MACD"), "MACD Crossover", from = "2026-06-01", h = 7)

cat(sprintf("\n=== %d passed, %d failed ===\n", passed, failed))
