# ==============================================================================
# technical_analysis.R
# BDA400 - Data Science Tools and Techniques
# Assignment 2: Technical Analysis using R, Preliminary Stage
# Author : Paramjeet Singh (Student ID: 664430351)
#
# Purpose:
#   1. Read stock symbols from portfolio.txt
#   2. Import daily price data for each symbol with quantmod (Yahoo Finance)
#   3. Compute basic statistics (moving average, mean, mode, median, SD)
#   4. Display the imported data, the statistics and charts
#
# Usage (from the A02 folder):
#   source("technical_analysis.R")
#   main()
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Packages
# ------------------------------------------------------------------------------
required_packages <- c("quantmod", "TTR", "xts", "zoo")

install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    install.packages(missing, repos = "https://cloud.r-project.org")
  }
  invisible(lapply(pkgs, library, character.only = TRUE))
}

install_if_missing(required_packages)

# ------------------------------------------------------------------------------
# 1. Configuration
# ------------------------------------------------------------------------------
CONFIG <- list(
  portfolio_file = "portfolio.txt",
  from           = as.Date("2025-01-01"),
  to             = Sys.Date(),
  ma_short       = 20,    # 20-day simple moving average
  ma_long        = 50,    # 50-day simple moving average
  output_dir     = "output"
)

# ------------------------------------------------------------------------------
# 2. Read the portfolio file
# ------------------------------------------------------------------------------
#' Read stock symbols from a text file (one symbol per line).
#' Blank lines and lines starting with # are ignored.
read_portfolio <- function(file = CONFIG$portfolio_file) {
  if (!file.exists(file)) stop("Portfolio file not found: ", file)
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- symbols[symbols != "" & !startsWith(symbols, "#")]
  unique(toupper(symbols))
}

# ------------------------------------------------------------------------------
# 3. Import stock data
# ------------------------------------------------------------------------------
#' Import OHLCV data for every symbol in the portfolio using quantmod.
#' Returns a named list with one data frame per symbol, e.g. stocks$AAPL.
load_stock_data <- function(file = CONFIG$portfolio_file,
                            from = CONFIG$from, to = CONFIG$to) {
  symbols <- read_portfolio(file)
  stocks  <- list()

  for (sym in symbols) {
    message("Downloading ", sym, " ...")
    xts_data <- tryCatch(
      getSymbols(sym, src = "yahoo", from = from, to = to,
                 auto.assign = FALSE),
      error = function(e) {
        warning("Could not download ", sym, ": ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(xts_data)) next

    # Convert the xts object to a plain data frame with clean column names
    df <- data.frame(Date = index(xts_data), coredata(xts_data),
                     row.names = NULL)
    names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
    stocks[[sym]] <- df
  }

  message("Loaded ", length(stocks), " of ", length(symbols), " symbols.")
  stocks
}

# ------------------------------------------------------------------------------
# 4. Statistics
# ------------------------------------------------------------------------------
#' Statistical mode: the most frequent value. Prices are continuous, so they
#' are rounded to the nearest cent first; ties return the first value found.
calc_mode <- function(x, digits = 2) {
  x <- round(x[!is.na(x)], digits)
  if (length(x) == 0) return(NA_real_)
  tab <- table(x)
  as.numeric(names(tab)[which.max(tab)])
}

#' Compute statistics for one stock data frame.
#' Returns a list with
#'   $summary : one-row data frame of scalar statistics
#'   $data    : the input data with SMA columns and daily return added
calculate_statistics <- function(df, symbol = "",
                                 ma_short = CONFIG$ma_short,
                                 ma_long  = CONFIG$ma_long) {
  close <- df$Close

  df$SMA_short    <- as.numeric(TTR::SMA(close, n = ma_short))
  df$SMA_long     <- as.numeric(TTR::SMA(close, n = ma_long))
  df$Daily_Return <- c(NA, diff(close) / head(close, -1))

  summary <- data.frame(
    Symbol        = symbol,
    From          = min(df$Date),
    To            = max(df$Date),
    Trading_Days  = nrow(df),
    Last_Close    = round(tail(close, 1), 2),
    Mean          = round(mean(close, na.rm = TRUE), 2),
    Median        = round(median(close, na.rm = TRUE), 2),
    Mode          = calc_mode(close),
    SD            = round(sd(close, na.rm = TRUE), 2),
    Min           = round(min(close, na.rm = TRUE), 2),
    Max           = round(max(close, na.rm = TRUE), 2),
    SMA_20_Last   = round(tail(df$SMA_short, 1), 2),
    SMA_50_Last   = round(tail(df$SMA_long, 1), 2),
    Avg_Volume    = round(mean(df$Volume, na.rm = TRUE)),
    Daily_Ret_SD  = round(sd(df$Daily_Return, na.rm = TRUE) * 100, 3),
    row.names = NULL
  )

  list(summary = summary, data = df)
}

#' Apply calculate_statistics() to every stock in the list.
calculate_all_statistics <- function(stocks) {
  stats <- lapply(names(stocks), function(s)
    calculate_statistics(stocks[[s]], symbol = s))
  names(stats) <- names(stocks)
  stats
}

#' Combine the per-stock summaries into one comparison table.
statistics_table <- function(stats) {
  tbl <- do.call(rbind, lapply(stats, `[[`, "summary"))
  rownames(tbl) <- NULL
  tbl
}

# ------------------------------------------------------------------------------
# 5. Display utilities
# ------------------------------------------------------------------------------
#' Print a header line for console output.
print_header <- function(title, width = 70) {
  cat("\n", strrep("=", width), "\n", " ", title, "\n",
      strrep("=", width), "\n", sep = "")
}

#' Display 1: first and last rows of one stock's data frame.
display_stock_data <- function(df, symbol, n = 5) {
  print_header(paste0(symbol, " - Daily Prices (", nrow(df), " rows)"))
  cat("First", n, "rows:\n");  print(head(df, n), row.names = FALSE)
  cat("\nLast", n, "rows:\n"); print(tail(df, n), row.names = FALSE)
}

#' Display 2: a Yahoo-Finance-style quote summary for one stock.
display_quote_summary <- function(df, symbol) {
  last <- tail(df, 1); prev <- tail(df, 2)[1, ]
  change     <- last$Close - prev$Close
  change_pct <- change / prev$Close * 100
  last_52w   <- df[df$Date > (max(df$Date) - 365), ]

  print_header(paste0(symbol, " - Quote Summary (", last$Date, ")"))
  cat(sprintf("  %-18s %10.2f   %+.2f (%+.2f%%)\n", "Close", last$Close,
              change, change_pct))
  cat(sprintf("  %-18s %10.2f\n", "Previous Close", prev$Close))
  cat(sprintf("  %-18s %10.2f\n", "Open", last$Open))
  cat(sprintf("  %-18s %10.2f - %.2f\n", "Day's Range", last$Low, last$High))
  cat(sprintf("  %-18s %10.2f - %.2f\n", "52 Week Range",
              min(last_52w$Low), max(last_52w$High)))
  cat(sprintf("  %-18s %10s\n", "Volume",
              format(last$Volume, big.mark = ",")))
}

#' Display 3: statistics comparison table for all stocks.
display_statistics <- function(stats_tbl) {
  print_header("Portfolio Statistics (Closing Price)")
  print(stats_tbl, row.names = FALSE)
}

#' Display 4: candlestick chart with 20/50-day SMA and volume (quantmod).
plot_candlestick <- function(df, symbol, file = NULL) {
  x <- xts(df[, c("Open", "High", "Low", "Close", "Volume", "Adjusted")],
           order.by = df$Date)
  if (!is.null(file)) png(file, width = 1100, height = 650)
  chartSeries(x, name = paste(symbol, "- Daily Candlestick"),
              theme = chartTheme("white"), type = "candlesticks",
              TA = "addVo();addSMA(n=20,col='blue');addSMA(n=50,col='red')")
  if (!is.null(file)) dev.off()
}

#' Display 5: closing price with moving averages (base R graphics).
plot_price_ma <- function(df, symbol, file = NULL) {
  if (!is.null(file)) png(file, width = 1000, height = 550)
  plot(df$Date, df$Close, type = "l", col = "grey30", lwd = 1.5,
       main = paste(symbol, "- Close Price with 20 & 50-Day SMA"),
       xlab = "Date", ylab = "Price (USD)")
  lines(df$Date, df$SMA_short, col = "steelblue", lwd = 2)
  lines(df$Date, df$SMA_long,  col = "firebrick", lwd = 2)
  abline(h = mean(df$Close), col = "darkgreen", lty = 2)
  legend("topleft", bty = "n",
         legend = c("Close", "SMA 20", "SMA 50", "Mean"),
         col = c("grey30", "steelblue", "firebrick", "darkgreen"),
         lty = c(1, 1, 1, 2), lwd = 2)
  if (!is.null(file)) dev.off()
}

#' Display 6: normalised performance of all stocks (start = 100).
plot_portfolio_performance <- function(stocks, file = NULL) {
  norm <- lapply(stocks, function(d) d$Close / d$Close[1] * 100)
  cols <- c("steelblue", "firebrick", "darkgreen", "darkorange", "purple",
            "black", "brown", "deeppink")[seq_along(stocks)]
  if (!is.null(file)) png(file, width = 1000, height = 550)
  plot(stocks[[1]]$Date, norm[[1]], type = "n",
       ylim = range(unlist(norm), na.rm = TRUE),
       main = "Portfolio Performance (Normalised, Start = 100)",
       xlab = "Date", ylab = "Index")
  for (i in seq_along(norm)) lines(stocks[[i]]$Date, norm[[i]],
                                   col = cols[i], lwd = 2)
  abline(h = 100, lty = 2, col = "grey50")
  legend("topleft", legend = names(stocks), col = cols, lwd = 2, bty = "n")
  if (!is.null(file)) dev.off()
}

#' Display 7: bar chart of mean, median and mode for each stock.
plot_statistics <- function(stats_tbl, file = NULL) {
  m <- t(as.matrix(stats_tbl[, c("Mean", "Median", "Mode")]))
  colnames(m) <- stats_tbl$Symbol
  if (!is.null(file)) png(file, width = 1000, height = 550)
  barplot(m, beside = TRUE, col = c("steelblue", "darkorange", "grey60"),
          main = "Mean, Median and Mode of Closing Price",
          ylab = "Price (USD)", legend.text = rownames(m),
          args.legend = list(x = "topright", bty = "n"))
  if (!is.null(file)) dev.off()
}

# ------------------------------------------------------------------------------
# 6. Main
# ------------------------------------------------------------------------------
main <- function() {
  dir.create(CONFIG$output_dir, showWarnings = FALSE)

  stocks    <- load_stock_data()
  stats     <- calculate_all_statistics(stocks)
  stats_tbl <- statistics_table(stats)

  for (s in names(stocks)) {
    display_stock_data(stocks[[s]], s)
    display_quote_summary(stocks[[s]], s)
  }
  display_statistics(stats_tbl)

  # Save outputs
  write.csv(stats_tbl, file.path(CONFIG$output_dir, "statistics_summary.csv"),
            row.names = FALSE)
  for (s in names(stats)) {
    write.csv(stats[[s]]$data,
              file.path(CONFIG$output_dir, paste0(s, "_data.csv")),
              row.names = FALSE)
    plot_candlestick(stats[[s]]$data, s,
                     file.path(CONFIG$output_dir, paste0(s, "_candlestick.png")))
    plot_price_ma(stats[[s]]$data, s,
                  file.path(CONFIG$output_dir, paste0(s, "_price_ma.png")))
  }
  plot_portfolio_performance(stocks,
                             file.path(CONFIG$output_dir, "portfolio_performance.png"))
  plot_statistics(stats_tbl, file.path(CONFIG$output_dir, "statistics_chart.png"))

  message("\nAll outputs saved to '", CONFIG$output_dir, "/'.")
  invisible(list(stocks = stocks, stats = stats, table = stats_tbl))
}

# Run automatically when executed with Rscript
if (sys.nframe() == 0) main()
