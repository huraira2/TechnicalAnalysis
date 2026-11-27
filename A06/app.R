# ==============================================================================
# app.R - Portfolio Dashboard (R Shiny)
# BDA400 - Assignment 6: Technical Analysis using R, Visualization Phase
# Author: Paramjeet Singh (Student ID: 664430351)
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) for
# suggesting the Shiny layout, the ggplot2 candlestick code and test ideas.
# Prompts used: see Appendix_Prompts.md. I verified outputs using
# test_dashboard.R (shiny::testServer, a cross-check of the signals with my
# own A05 crossover() function, and TTR values), and by comparing the chart
# annotations with the signal table by eye. All final calculations are done
# by myself. I am responsible for the accuracy and originality of this work.
#
# How to run:
#   * RStudio: open this file and click "Run App", or
#   * Console: shiny::runApp("A06")   (from the repository folder)
#
# Sections (match the assignment steps):
#   STEP 1 - Data collection and setup  (packages, Yahoo Finance, fallbacks)
#   STEP 2 - Visualizing stock data     (Shiny skeleton, widgets, chart types)
#   STEP 3 - Overlay technical indicators (SMA/EMA, Bollinger, RSI, MACD, Volume)
#   STEP 4 - Trading rules and annotations (rules, signals, labels, back-test)
# ==============================================================================


# ==============================================================================
# STEP 1 - DATA COLLECTION AND SETUP
# ==============================================================================

# ---- 1.1 Install (if missing) and load the packages --------------------------
required_packages <- c("shiny", "ggplot2", "quantmod", "TTR", "xts", "zoo",
                       "bslib", "patchwork", "scales")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                              logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) install.packages(missing_packages)

suppressPackageStartupMessages({
  library(shiny)      # web application framework
  library(ggplot2)    # charts
  library(quantmod)   # getSymbols() from Yahoo Finance, to.weekly()/to.monthly()
  library(TTR)        # SMA, EMA, BBands, RSI, MACD
  library(bslib)      # modern Bootstrap theme and value boxes
  library(patchwork)  # stack price / RSI / MACD / volume panels on one chart
  library(scales)     # axis labels
})

# ---- 1.2 Settings ------------------------------------------------------------
# All paths are relative to this file, so the app runs from any working folder.
APP_DIR <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())
if (!file.exists(file.path(APP_DIR, "portfolio.txt"))) APP_DIR <- getwd()

DATA_DIR       <- file.path(APP_DIR, "data")          # local CSV cache
PORTFOLIO_FILE <- file.path(APP_DIR, "portfolio.txt")
DEFAULT_START  <- as.Date("2025-01-01")
WARMUP_DAYS    <- 400   # extra history so a 200-day MA exists on the first shown day

# Data source: Yahoo Finance (as required). Local CSV cache is the fallback.
read_portfolio <- function(file = PORTFOLIO_FILE) {
  if (!file.exists(file)) return(c("AAPL", "MSFT", "GOOGL", "AMZN", "NVDA"))
  s <- toupper(trimws(readLines(file, warn = FALSE)))
  unique(s[s != ""])
}
PORTFOLIO <- read_portfolio()

# ---- 1.3 Fetch historical stock data -----------------------------------------
# Returns list(data = xts OHLCV, source = text, message = text).
# Order: 1) Yahoo Finance with quantmod  2) local CSV cache  3) error message.
# Missing values are handled with na.locf() (carry the last price forward) and
# rows that are still incomplete are removed.
clean_ohlcv <- function(x) {
  x <- x[, 1:min(6, ncol(x))]
  colnames(x) <- c("Open", "High", "Low", "Close", "Volume", "Adjusted")[seq_len(ncol(x))]
  x <- zoo::na.locf(x, na.rm = FALSE)
  x <- x[complete.cases(x[, 1:4]), ]
  x[x$Volume < 0 | is.na(x$Volume), "Volume"] <- 0
  x
}

read_cache <- function(symbol) {
  f <- file.path(DATA_DIR, paste0(symbol, ".csv"))
  if (!file.exists(f)) return(NULL)
  df <- read.csv(f)
  xts::xts(df[, c("Open", "High", "Low", "Close", "Volume", "Adjusted")],
           order.by = as.Date(df$Date))
}

write_cache <- function(symbol, x) {
  dir.create(DATA_DIR, showWarnings = FALSE)
  df <- data.frame(Date = zoo::index(x), zoo::coredata(x))
  write.csv(df, file.path(DATA_DIR, paste0(symbol, ".csv")), row.names = FALSE)
}

fetch_stock <- function(symbol, from, to, source = c("Yahoo Finance", "Local CSV cache")) {
  source <- match.arg(source)
  symbol <- toupper(trimws(symbol))
  if (!grepl("^[A-Z0-9.^=-]{1,12}$", symbol)) {
    return(list(data = NULL, source = "none", message = "Invalid stock symbol."))
  }
  if (source == "Yahoo Finance") {
    x <- tryCatch(
      getSymbols(symbol, src = "yahoo", from = from, to = to + 1, auto.assign = FALSE),
      error = function(e) NULL, warning = function(w) NULL)
    if (!is.null(x) && NROW(x) > 0) {
      x <- clean_ohlcv(x)
      cached <- read_cache(symbol)                     # keep the widest history in the cache
      if (is.null(cached) || NROW(x) >= NROW(cached)) try(write_cache(symbol, x), silent = TRUE)
      return(list(data = x, source = "Yahoo Finance",
                  message = sprintf("Downloaded %d rows from Yahoo Finance.", NROW(x))))
    }
  }
  cached <- read_cache(symbol)
  if (!is.null(cached)) {
    cached <- clean_ohlcv(cached)
    cached <- cached[zoo::index(cached) >= from & zoo::index(cached) <= to]
    if (NROW(cached) > 0) {
      msg <- if (source == "Yahoo Finance") "Yahoo Finance was not reachable - using the local CSV cache."
             else "Loaded from the local CSV cache."
      return(list(data = cached, source = "Local CSV cache", message = msg))
    }
  }
  list(data = NULL, source = "none",
       message = sprintf("No data found for %s (check the symbol or the internet connection).", symbol))
}

# Change the time frame (Daily / Weekly / Monthly bars).
apply_time_frame <- function(x, time_frame = "Daily") {
  ohlcv <- x[, c("Open", "High", "Low", "Close", "Volume")]
  out <- switch(time_frame,
                "Weekly"  = to.weekly(ohlcv, indexAt = "endof", OHLC = TRUE),
                "Monthly" = to.monthly(ohlcv, indexAt = "endof", OHLC = TRUE),
                ohlcv)
  colnames(out) <- c("Open", "High", "Low", "Close", "Volume")
  out
}


# ==============================================================================
# STEP 3 (calculation part) - TECHNICAL INDICATORS
# Indicators are calculated on the full history (incl. warm-up), then the data
# is cut to the chosen date range, so moving averages are complete from day 1.
# ==============================================================================
safe <- function(expr, n) tryCatch(as.numeric(expr), error = function(e) rep(NA_real_, n))

add_indicators <- function(bars, p) {
  n  <- NROW(bars); cl <- as.numeric(bars$Close)
  df <- data.frame(Date = as.Date(zoo::index(bars)), zoo::coredata(bars))
  ma <- if (p$ma_type == "EMA") TTR::EMA else TTR::SMA
  df$MA_short <- if (n >= p$ma_short) safe(ma(cl, n = p$ma_short), n) else NA_real_
  df$MA_long  <- if (n >= p$ma_long)  safe(ma(cl, n = p$ma_long),  n) else NA_real_
  if (n >= p$bb_n) {
    bb <- TTR::BBands(cl, n = p$bb_n, sd = p$bb_sd)
    df$BB_up <- as.numeric(bb[, "up"]); df$BB_mid <- as.numeric(bb[, "mavg"]); df$BB_dn <- as.numeric(bb[, "dn"])
  } else df$BB_up <- df$BB_mid <- df$BB_dn <- NA_real_
  df$RSI <- if (n > p$rsi_n) safe(TTR::RSI(cl, n = p$rsi_n), n) else NA_real_
  if (n > p$macd_slow + p$macd_sig) {
    m <- TTR::MACD(cl, nFast = p$macd_fast, nSlow = p$macd_slow, nSig = p$macd_sig, percent = FALSE)
    df$MACD <- as.numeric(m[, "macd"]); df$MACD_signal <- as.numeric(m[, "signal"])
  } else df$MACD <- df$MACD_signal <- NA_real_
  df$MACD_hist <- df$MACD - df$MACD_signal
  df
}


# ==============================================================================
# STEP 4 (logic part) - TRADING RULES
# ==============================================================================
# Cross helpers: TRUE on the bar where a moves above / below b.
cross_up   <- function(a, b) { prev_a <- c(NA, head(a, -1)); prev_b <- c(NA, head(b, -1))
                               out <- a > b & prev_a <= prev_b; out[is.na(out)] <- FALSE; out }
cross_down <- function(a, b) { prev_a <- c(NA, head(a, -1)); prev_b <- c(NA, head(b, -1))
                               out <- a < b & prev_a >= prev_b; out[is.na(out)] <- FALSE; out }

# Template rule from the assignment (state signal for every bar):
#   short MA above long MA -> "Buy", below -> "Sell", otherwise "Hold".
ma_state_signal <- function(short_ma, long_ma) {
  s <- ifelse(short_ma > long_ma, "Buy", ifelse(short_ma < long_ma, "Sell", "Hold"))
  s[is.na(s)] <- "Hold"
  s
}

# Entry / exit conditions for each rule. All thresholds come from the sidebar.
rule_conditions <- function(df, rule, p) {
  ob <- p$rsi_ob; os <- p$rsi_os; rsi <- df$RSI
  switch(rule,
    "MA Crossover" = list(
      buy  = cross_up(df$MA_short, df$MA_long),
      sell = cross_down(df$MA_short, df$MA_long)),
    "MA Crossover + RSI filter" = list(
      buy  = cross_up(df$MA_short, df$MA_long) & !is.na(rsi) & rsi < ob,
      sell = cross_down(df$MA_short, df$MA_long) | (!is.na(rsi) & rsi > ob)),
    "MACD Crossover" = list(
      buy  = cross_up(df$MACD, df$MACD_signal),
      sell = cross_down(df$MACD, df$MACD_signal)),
    "RSI Reversal" = list(
      buy  = cross_up(rsi, rep(os, length(rsi))),
      sell = cross_down(rsi, rep(ob, length(rsi)))),
    "Bollinger Bounce" = list(
      buy  = cross_up(df$Close, df$BB_dn),
      sell = cross_down(df$Close, df$BB_up)))
}

# Turn conditions into Buy / Sell / Hold for every bar. Long only: a Buy opens
# a position, a Sell closes it, every other bar is Hold. Trades are taken at
# the close of the signal bar.
generate_signals <- function(df, rule, p) {
  cond <- rule_conditions(df, rule, p)
  cond$buy[is.na(cond$buy)] <- FALSE; cond$sell[is.na(cond$sell)] <- FALSE
  signal <- rep("Hold", nrow(df)); position <- integer(nrow(df)); in_pos <- FALSE
  for (i in seq_len(nrow(df))) {
    if (!in_pos && cond$buy[i])      { signal[i] <- "Buy";  in_pos <- TRUE  }
    else if (in_pos && cond$sell[i]) { signal[i] <- "Sell"; in_pos <- FALSE }
    position[i] <- as.integer(in_pos)
  }
  df$Signal   <- signal
  df$Position <- position
  df$Signal_State <- ma_state_signal(df$MA_short, df$MA_long)   # template rule
  df
}

# Simple back-test of the Buy/Sell pairs (an open trade is valued at the last close).
backtest <- function(df) {
  b <- which(df$Signal == "Buy"); s <- which(df$Signal == "Sell")
  if (length(b) == 0) return(data.frame())
  do.call(rbind, lapply(b, function(i) {
    j <- s[s > i][1]; open <- is.na(j); if (open) j <- nrow(df)
    data.frame(`Buy date` = format(df$Date[i]), `Buy price` = round(df$Close[i], 2),
               `Sell date` = format(df$Date[j]), `Sell price` = round(df$Close[j], 2),
               `Return %` = round(100 * (df$Close[j] / df$Close[i] - 1), 2),
               Status = if (open) "Open" else "Closed", check.names = FALSE)
  }))
}


# ==============================================================================
# STEP 2/3/4 (drawing part) - CHART BUILDERS (ggplot2)
# ==============================================================================
COL <- list(up = "#1a9850", down = "#d73027", line = "#2c3e50", short = "#1f77b4",
            long = "#ff7f0e", bb = "#7f7f7f", buy = "#1a9850", sell = "#d73027")

bar_width <- function(dates) {
  if (length(dates) < 2) return(1)
  0.7 * as.numeric(median(diff(dates)))
}

price_chart <- function(df, chart_type, indicators, p, symbol, time_frame,
                        annotate = TRUE, show_hold = FALSE, shade = TRUE) {
  w   <- bar_width(df$Date)
  rng <- range(c(df$Low, df$High), na.rm = TRUE)
  pad <- diff(rng) * 0.06
  g <- ggplot(df, aes(x = Date))

  # Background shading while a position is open (annotation of the rule state)
  if (shade && annotate && any(df$Position == 1)) {
    runs <- rle(df$Position); ends <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1
    sh <- data.frame(x0 = df$Date[starts[runs$values == 1]], x1 = df$Date[ends[runs$values == 1]])
    g <- g + geom_rect(data = sh, aes(xmin = x0, xmax = x1, ymin = -Inf, ymax = Inf),
                       inherit.aes = FALSE, fill = COL$buy, alpha = 0.07)
  }
  # Bollinger Bands under the price
  if ("Bollinger Bands" %in% indicators && any(!is.na(df$BB_up))) {
    g <- g + geom_ribbon(aes(ymin = BB_dn, ymax = BB_up), fill = COL$bb, alpha = 0.15, na.rm = TRUE) +
      geom_line(aes(y = BB_mid, colour = "BB middle"), linetype = "dashed", linewidth = 0.4, na.rm = TRUE)
  }
  # Chart type
  if (chart_type == "Candlestick") {
    df$dir <- ifelse(df$Close >= df$Open, "Up", "Down")
    g <- g + geom_segment(data = df, aes(x = Date, xend = Date, y = Low, yend = High, colour = dir),
                          linewidth = 0.35, show.legend = FALSE) +
      geom_rect(data = df, aes(xmin = Date - w / 2, xmax = Date + w / 2,
                               ymin = pmin(Open, Close), ymax = pmax(Open, Close), fill = dir),
                colour = NA, show.legend = FALSE) +
      scale_fill_manual(values = c(Up = COL$up, Down = COL$down))
  } else if (chart_type == "OHLC Bars") {
    df$dir <- ifelse(df$Close >= df$Open, "Up", "Down")
    g <- g + geom_segment(data = df, aes(x = Date, xend = Date, y = Low, yend = High, colour = dir), show.legend = FALSE) +
      geom_segment(data = df, aes(x = Date - w / 2, xend = Date, y = Open, yend = Open, colour = dir), show.legend = FALSE) +
      geom_segment(data = df, aes(x = Date, xend = Date + w / 2, y = Close, yend = Close, colour = dir), show.legend = FALSE)
  } else if (chart_type == "Area") {
    g <- g + geom_ribbon(aes(ymin = rng[1] - pad, ymax = Close), fill = COL$short, alpha = 0.25) +
      geom_line(aes(y = Close), colour = COL$short, linewidth = 0.6)
  } else {
    g <- g + geom_line(aes(y = Close, colour = "Close"), linewidth = 0.6)
  }
  # Moving averages
  if ("Moving Averages" %in% indicators) {
    g <- g + geom_line(aes(y = MA_short, colour = paste0(p$ma_type, " ", p$ma_short)), linewidth = 0.8, na.rm = TRUE) +
      geom_line(aes(y = MA_long, colour = paste0(p$ma_type, " ", p$ma_long)), linewidth = 0.8, na.rm = TRUE)
  }
  # Signal annotations on the bars
  if (annotate) {
    buys  <- df[df$Signal == "Buy", ]; sells <- df[df$Signal == "Sell", ]
    if (nrow(buys)) g <- g +
      geom_segment(data = buys, aes(x = Date, xend = Date, y = Low - pad * 0.9, yend = Low - pad * 0.15),
                   colour = COL$buy, arrow = arrow(length = unit(0.12, "cm")), linewidth = 0.6) +
      geom_label(data = buys, aes(x = Date, y = Low - pad * 1.25, label = "BUY"), fill = COL$buy,
                 colour = "white", size = 2.8, fontface = "bold", linewidth = 0, label.padding = unit(0.12, "lines"))
    if (nrow(sells)) g <- g +
      geom_segment(data = sells, aes(x = Date, xend = Date, y = High + pad * 0.9, yend = High + pad * 0.15),
                   colour = COL$sell, arrow = arrow(length = unit(0.12, "cm")), linewidth = 0.6) +
      geom_label(data = sells, aes(x = Date, y = High + pad * 1.25, label = "SELL"), fill = COL$sell,
                 colour = "white", size = 2.8, fontface = "bold", linewidth = 0, label.padding = unit(0.12, "lines"))
    if (show_hold) {
      holds <- df[df$Signal == "Hold", ]
      g <- g + geom_text(data = holds, aes(x = Date, y = Close, label = "H"), vjust = 1.8,
                         colour = "blue", size = 2, alpha = 0.6)
    }
  }
  colours <- c("Close" = COL$line, "BB middle" = COL$bb)
  colours[paste0(p$ma_type, " ", p$ma_short)] <- COL$short
  colours[paste0(p$ma_type, " ", p$ma_long)]  <- COL$long
  g + scale_colour_manual(values = c(colours, Up = COL$up, Down = COL$down),
                          breaks = setdiff(names(colours), "BB middle"), name = NULL) +
    scale_y_continuous(labels = label_dollar(), expand = expansion(mult = 0.02)) +
    coord_cartesian(ylim = c(rng[1] - pad * 1.6, rng[2] + pad * 1.6)) +
    labs(title = sprintf("%s - %s chart (%s)", symbol, chart_type, time_frame),
         subtitle = sprintf("%s to %s  |  %d bars", format(min(df$Date)), format(max(df$Date)), nrow(df)),
         x = NULL, y = "Price (USD)") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top", legend.justification = "left",
          plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
}

rsi_chart <- function(df, p) {
  ggplot(df, aes(Date, RSI)) +
    annotate("rect", xmin = min(df$Date), xmax = max(df$Date), ymin = p$rsi_os, ymax = p$rsi_ob, fill = "#9467bd", alpha = 0.06) +
    geom_hline(yintercept = c(p$rsi_os, p$rsi_ob), linetype = "dashed", colour = "grey45") +
    geom_line(colour = "#9467bd", linewidth = 0.6, na.rm = TRUE) +
    geom_point(data = df[df$Signal != "Hold" & !is.na(df$RSI), ], aes(colour = Signal), size = 2) +
    scale_colour_manual(values = c(Buy = COL$buy, Sell = COL$sell), guide = "none") +
    scale_y_continuous(limits = c(0, 100), breaks = c(0, p$rsi_os, 50, p$rsi_ob, 100)) +
    labs(x = NULL, y = paste0("RSI(", p$rsi_n, ")")) + theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank())
}

macd_chart <- function(df, p) {
  ggplot(df, aes(Date)) +
    geom_col(aes(y = MACD_hist, fill = MACD_hist >= 0), width = bar_width(df$Date), na.rm = TRUE, show.legend = FALSE) +
    geom_line(aes(y = MACD, colour = "MACD"), linewidth = 0.6, na.rm = TRUE) +
    geom_line(aes(y = MACD_signal, colour = "Signal"), linewidth = 0.6, na.rm = TRUE) +
    geom_hline(yintercept = 0, colour = "grey50") +
    scale_fill_manual(values = c(`TRUE` = COL$up, `FALSE` = COL$down)) +
    scale_colour_manual(values = c(MACD = COL$short, Signal = COL$long), name = NULL) +
    labs(x = NULL, y = sprintf("MACD(%d,%d,%d)", p$macd_fast, p$macd_slow, p$macd_sig)) +
    theme_minimal(base_size = 11) + theme(legend.position = "right", panel.grid.minor = element_blank())
}

volume_chart <- function(df) {
  ggplot(df, aes(Date, Volume / 1e6, fill = Close >= Open)) +
    geom_col(width = bar_width(df$Date), show.legend = FALSE) +
    scale_fill_manual(values = c(`TRUE` = COL$up, `FALSE` = COL$down)) +
    labs(x = NULL, y = "Volume (M)") + theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank())
}

# Combine the panels that are switched on into one chart (shared x-axis).
build_dashboard_chart <- function(df, chart_type, indicators, p, symbol, time_frame,
                                  annotate = TRUE, show_hold = FALSE, shade = TRUE) {
  panels  <- list(price_chart(df, chart_type, indicators, p, symbol, time_frame, annotate, show_hold, shade))
  heights <- 3
  if ("RSI" %in% indicators)    { panels <- c(panels, list(rsi_chart(df, p)));  heights <- c(heights, 1) }
  if ("MACD" %in% indicators)   { panels <- c(panels, list(macd_chart(df, p))); heights <- c(heights, 1) }
  if ("Volume" %in% indicators) { panels <- c(panels, list(volume_chart(df)));  heights <- c(heights, 0.8) }
  xlim <- range(df$Date) + c(-1, 1) * bar_width(df$Date)
  panels <- lapply(panels, function(g) g + scale_x_date(limits = xlim, date_labels = "%b %Y",
                                                        expand = expansion(mult = 0.01)))
  wrap_plots(panels, ncol = 1, heights = heights)
}

# Portfolio overview: growth of $100 for every stock in the portfolio.
portfolio_chart <- function(all_close) {
  ggplot(all_close, aes(Date, Growth, colour = Symbol)) +
    geom_hline(yintercept = 100, colour = "grey60") + geom_line(linewidth = 0.8) +
    scale_y_continuous(labels = label_dollar()) +
    labs(title = "Portfolio performance - growth of $100", x = NULL, y = "Value") +
    theme_minimal(base_size = 12) + theme(legend.position = "top", plot.title = element_text(face = "bold"))
}


# ==============================================================================
# STEP 2 - SHINY APP SKELETON: USER INTERFACE (widgets)
# ==============================================================================
INDICATORS <- c("Moving Averages", "Bollinger Bands", "RSI", "MACD", "Volume")
RULES <- c("MA Crossover", "MA Crossover + RSI filter", "MACD Crossover", "RSI Reversal", "Bollinger Bounce")

ui <- function(request) {
  page_sidebar(
    title = "Portfolio Dashboard - Paramjeet Singh (BDA400 A06)",
    theme = bs_theme(version = 5, bootswatch = "flatly", base_font = font_collection("Segoe UI", "Arial")),
    sidebar = sidebar(width = 320,
      accordion(open = c("Data", "Chart", "Indicators", "Trading rule"),
        accordion_panel("Data",
          selectInput("symbol", "Stock symbol:", choices = PORTFOLIO, selected = PORTFOLIO[1]),
          textInput("custom_symbol", "...or type another symbol:", placeholder = "e.g. TSLA"),
          radioButtons("data_source", "Data source:", c("Yahoo Finance", "Local CSV cache"), inline = TRUE),
          dateRangeInput("date_range", "Select Date Range:", start = DEFAULT_START, end = Sys.Date(),
                         max = Sys.Date()),
          selectInput("time_frame", "Select Time Frame:", choices = c("Daily", "Weekly", "Monthly"))),
        accordion_panel("Chart",
          radioButtons("chart_type", "Chart type:", c("Candlestick", "Line", "Area", "OHLC Bars"), inline = TRUE)),
        accordion_panel("Indicators",
          checkboxGroupInput("technical_indicators", "Overlays (turn on / off):", INDICATORS,
                             selected = c("Moving Averages", "RSI", "MACD")),
          radioButtons("ma_type", "Moving average type:", c("SMA", "EMA"), inline = TRUE),
          fluidRow(column(6, numericInput("ma_short", "Short MA", 20, min = 2, max = 100)),
                   column(6, numericInput("ma_long", "Long MA", 50, min = 5, max = 250))),
          fluidRow(column(6, numericInput("bb_n", "BB period", 20, min = 5, max = 100)),
                   column(6, numericInput("bb_sd", "BB SD", 2, min = 0.5, max = 4, step = 0.5))),
          fluidRow(column(4, numericInput("rsi_n", "RSI", 14, min = 2, max = 50)),
                   column(4, numericInput("rsi_os", "Oversold", 30, min = 5, max = 50)),
                   column(4, numericInput("rsi_ob", "Overbought", 70, min = 50, max = 95))),
          fluidRow(column(4, numericInput("macd_fast", "Fast", 12, min = 2, max = 50)),
                   column(4, numericInput("macd_slow", "Slow", 26, min = 5, max = 100)),
                   column(4, numericInput("macd_sig", "Signal", 9, min = 2, max = 50)))),
        accordion_panel("Trading rule",
          selectInput("rule", "Rule:", RULES),
          checkboxInput("annotate", "Annotate BUY / SELL on the bars", TRUE),
          checkboxInput("shade", "Shade bars while in a position", TRUE),
          checkboxInput("show_hold", "Also label Hold bars (H)", FALSE),
          helpText(textOutput("rule_text")))),
      bookmarkButton(label = "Share this view")
    ),
    tags$style(".bslib-value-box .value-box-value{font-size:1.45rem;} .bslib-value-box .value-box-title{font-size:0.9rem;}"),
    uiOutput("status"),
    layout_columns(fill = FALSE,
      value_box("Last close", textOutput("vb_close"), theme = "primary", height = "95px"),
      value_box("Change in range", textOutput("vb_change"), theme = "secondary", height = "95px"),
      value_box("Current signal", textOutput("vb_signal"), theme = "info", height = "95px"),
      value_box("Strategy return vs buy & hold", textOutput("vb_strategy"), theme = "light", height = "95px")),
    navset_card_tab(
      nav_panel("Chart", plotOutput("stock_chart", height = "820px")),
      nav_panel("Signals",
                h5("Trades generated by the selected rule"), tableOutput("trades_table"),
                h5("Latest bars with signals"), tableOutput("signals_table")),
      nav_panel("Portfolio",
                plotOutput("portfolio_chart", height = "430px"),
                tableOutput("portfolio_table")),
      nav_panel("Data", downloadButton("download", "Download data with indicators (CSV)"),
                tableOutput("data_table")))
  )
}


# ==============================================================================
# STEP 2/3/4 - SHINY APP SKELETON: SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {

  # ---- Parameters from the widgets (validated) ---------------------------------
  params <- reactive({
    v <- function(x, d) if (is.null(x) || is.na(x)) d else x
    p <- list(ma_type = input$ma_type, ma_short = v(input$ma_short, 20), ma_long = v(input$ma_long, 50),
              bb_n = v(input$bb_n, 20), bb_sd = v(input$bb_sd, 2), rsi_n = v(input$rsi_n, 14),
              rsi_os = v(input$rsi_os, 30), rsi_ob = v(input$rsi_ob, 70), macd_fast = v(input$macd_fast, 12),
              macd_slow = v(input$macd_slow, 26), macd_sig = v(input$macd_sig, 9))
    validate(need(p$ma_short < p$ma_long, "The short MA period must be smaller than the long MA period."),
             need(p$rsi_os < p$rsi_ob, "Oversold must be lower than overbought."),
             need(p$macd_fast < p$macd_slow, "MACD fast period must be smaller than the slow period."))
    p
  })

  symbol <- reactive({
    s <- toupper(trimws(input$custom_symbol))
    if (nzchar(s)) s else input$symbol
  }) |> debounce(800)

  # ---- STEP 1: fetch the data (with warm-up history) ---------------------------
  raw <- reactive({
    req(input$date_range)
    from <- as.Date(input$date_range[1]) - WARMUP_DAYS; to <- as.Date(input$date_range[2])
    validate(need(from < to, "The start date must be before the end date."))
    withProgress(message = paste("Loading", symbol()), {
      fetch_stock(symbol(), from, to, input$data_source)
    })
  })

  output$status <- renderUI({
    r <- raw()
    cls <- if (is.null(r$data)) "danger" else if (r$source == "Yahoo Finance") "success" else "warning"
    div(class = paste0("alert alert-", cls, " py-2 mb-2"), strong(symbol(), ": "), r$message)
  })

  # ---- Filter by time frame, calculate indicators, filter by date range --------
  # ---- then apply the trading rule (STEP 3 + STEP 4) ---------------------------
  chart_data <- reactive({
    r <- raw(); validate(need(!is.null(r$data), r$message))
    bars <- apply_time_frame(r$data, input$time_frame)
    df <- add_indicators(bars, params())
    filtered_data <- subset(df, Date >= input$date_range[1] & Date <= input$date_range[2])
    validate(need(nrow(filtered_data) >= 2, "Not enough bars in this date range / time frame."))
    generate_signals(filtered_data, input$rule, params())
  })

  output$rule_text <- renderText({
    p <- params(); s <- paste(p$ma_type, p$ma_short); l <- paste(p$ma_type, p$ma_long)
    switch(input$rule,
      "MA Crossover" = sprintf("BUY when %s crosses above %s; SELL when it crosses below.", s, l),
      "MA Crossover + RSI filter" = sprintf("BUY when %s crosses above %s and RSI < %d; SELL on the cross below or RSI > %d.", s, l, p$rsi_ob, p$rsi_ob),
      "MACD Crossover" = "BUY when MACD crosses above its signal line; SELL when it crosses below.",
      "RSI Reversal" = sprintf("BUY when RSI rises back above %d (oversold); SELL when it falls back below %d (overbought).", p$rsi_os, p$rsi_ob),
      "Bollinger Bounce" = "BUY when the close moves back above the lower band; SELL when it falls back below the upper band.")
  })

  # ---- STEP 2: the main chart ---------------------------------------------------
  output$stock_chart <- renderPlot({
    df <- chart_data()
    build_dashboard_chart(df, input$chart_type, input$technical_indicators, params(), symbol(),
                          input$time_frame, input$annotate, input$show_hold, input$shade)
  }, res = 96)

  # ---- Value boxes ---------------------------------------------------------------
  trades <- reactive(backtest(chart_data()))
  # Value boxes show "-" while the chart shows the error / validation message
  vb_data <- reactive(tryCatch(chart_data(), error = function(e) NULL))
  output$vb_close  <- renderText({ df <- vb_data(); if (is.null(df)) return("-")
    sprintf("$%.2f on %s", tail(df$Close, 1), format(tail(df$Date, 1), "%b %d")) })
  output$vb_change <- renderText({ df <- vb_data(); if (is.null(df)) return("-")
    sprintf("%+.2f%%", 100 * (tail(df$Close, 1) / df$Close[1] - 1)) })
  output$vb_signal <- renderText({
    df <- vb_data(); if (is.null(df)) return("-")
    last <- tail(df[df$Signal != "Hold", ], 1)
    pos <- if (tail(df$Position, 1) == 1) "HOLD (long)" else "OUT (flat)"
    if (nrow(last)) sprintf("%s since %s", pos, format(last$Date, "%b %d, %Y")) else pos
  })
  output$vb_strategy <- renderText({
    df <- vb_data(); if (is.null(df)) return("-")
    t <- backtest(df)
    strat <- if (nrow(t)) 100 * (prod(1 + t$`Return %` / 100) - 1) else 0
    sprintf("%+.1f%% / B&H %+.1f%%", strat, 100 * (tail(df$Close, 1) / df$Close[1] - 1))
  })

  # ---- STEP 4: signal tables -----------------------------------------------------
  output$trades_table <- renderTable({
    t <- trades(); validate(need(nrow(t) > 0, "No trades for this rule in the selected range."))
    t
  }, striped = TRUE, digits = 2)
  output$signals_table <- renderTable({
    df <- chart_data()
    out <- tail(df[, c("Date", "Close", "MA_short", "MA_long", "RSI", "MACD", "MACD_signal",
                       "Signal_State", "Signal")], 15)
    out$Date <- format(out$Date)
    names(out)[3:4] <- paste(params()$ma_type, c(params()$ma_short, params()$ma_long))
    names(out)[8] <- "MA state (template rule)"
    out
  }, striped = TRUE, digits = 2)

  # ---- Portfolio tab -----------------------------------------------------------
  portfolio_data <- reactive({
    from <- as.Date(input$date_range[1]); to <- as.Date(input$date_range[2])
    res <- lapply(PORTFOLIO, function(s) {
      r <- fetch_stock(s, from, to, input$data_source)
      if (is.null(r$data)) return(NULL)
      cl <- as.numeric(r$data$Close)
      data.frame(Date = as.Date(zoo::index(r$data)), Symbol = s, Close = cl, Growth = 100 * cl / cl[1])
    })
    do.call(rbind, res)
  })
  output$portfolio_chart <- renderPlot({
    d <- portfolio_data(); validate(need(!is.null(d), "No portfolio data."))
    portfolio_chart(d)
  }, res = 96)
  output$portfolio_table <- renderTable({
    d <- portfolio_data(); req(d)
    do.call(rbind, lapply(split(d, d$Symbol), function(x) {
      r <- diff(log(x$Close))
      data.frame(Symbol = x$Symbol[1], First = x$Close[1], Last = tail(x$Close, 1),
                 `Return %` = 100 * (tail(x$Close, 1) / x$Close[1] - 1),
                 `Volatility % (ann.)` = 100 * sd(r) * sqrt(252),
                 `Max drawdown %` = 100 * min(x$Close / cummax(x$Close) - 1), check.names = FALSE)
    }))
  }, striped = TRUE, digits = 2)

  # ---- Data tab ------------------------------------------------------------------
  output$data_table <- renderTable({
    df <- tail(chart_data(), 25); df$Date <- format(df$Date); df
  }, striped = TRUE, digits = 2)
  output$download <- downloadHandler(
    filename = function() paste0(symbol(), "_", input$time_frame, "_signals.csv"),
    content = function(file) write.csv(chart_data(), file, row.names = FALSE))
}


# ==============================================================================
# RUN THE APP
# ==============================================================================
enableBookmarking(store = "url")
shinyApp(ui, server)
