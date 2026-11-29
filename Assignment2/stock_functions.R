# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# File   : stock_functions.R
# Purpose: Utility functions to (1) read the portfolio file, (2) import stock
#          data for each symbol with quantmod and (3) compute basic statistics.
# =============================================================================

# ---- Packages ---------------------------------------------------------------
# Install once (uncomment the first time you run the project):
# install.packages(c("quantmod", "TTR", "xts", "zoo"))

suppressPackageStartupMessages({
  library(quantmod)   # getSymbols(), chartSeries(), OHLC helpers
  library(TTR)        # SMA(), EMA() and other technical trading rules
  library(xts)        # time-series objects used by quantmod
  library(zoo)
})


# -----------------------------------------------------------------------------
# read_portfolio()
# Reads the portfolio file and returns a clean character vector of symbols.
# Blank lines and lines starting with '#' are ignored; symbols are upper-cased
# and de-duplicated.
# -----------------------------------------------------------------------------
read_portfolio <- function(file = "portfolio.txt") {
  if (!file.exists(file)) {
    stop("Portfolio file not found: ", file)
  }
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- symbols[symbols != "" & !startsWith(symbols, "#")]
  symbols <- unique(toupper(symbols))
  if (length(symbols) == 0) stop("No stock symbols found in ", file)
  symbols
}


# -----------------------------------------------------------------------------
# load_stock_data()
# Reads 'portfolio.txt' and imports daily OHLCV data for every symbol using
# quantmod::getSymbols().
#
# Arguments
#   portfolio_file : path to the text file with one symbol per line
#   from, to       : date range to download
#   src            : "yahoo" (default, live download from Yahoo Finance) or
#                    "csv" (read <SYMBOL>.csv files from 'csv_dir' - useful
#                    when working offline)
#   csv_dir        : folder holding the CSV files when src = "csv"
#   assign_global  : if TRUE, each stock is also stored as its own data frame
#                    in the global environment (e.g. AAPL_df, MSFT_df, ...)
#
# Returns a named list of data frames, one per symbol, with columns:
#   Date, Open, High, Low, Close, Volume, Adjusted
# -----------------------------------------------------------------------------
load_stock_data <- function(portfolio_file = "portfolio.txt",
                            from = Sys.Date() - 365 * 2,
                            to   = Sys.Date(),
                            src  = "yahoo",
                            csv_dir = "data",
                            assign_global = TRUE) {

  symbols <- read_portfolio(portfolio_file)
  message("Symbols in portfolio: ", paste(symbols, collapse = ", "))

  stock_list <- list()

  for (sym in symbols) {
    message("Loading ", sym, " ...")
    result <- tryCatch({
      xts_data <- if (src == "csv") {
        getSymbols(sym, src = "csv", dir = csv_dir,
                   from = from, to = to, auto.assign = FALSE)
      } else {
        getSymbols(sym, src = src,
                   from = from, to = to, auto.assign = FALSE)
      }
      xts_data <- xts_data[paste0(from, "/", to)]

      # Convert the xts object into a plain data frame with tidy column names
      df <- data.frame(Date = index(xts_data), coredata(xts_data),
                       row.names = NULL)
      names(df) <- c("Date", "Open", "High", "Low", "Close",
                     "Volume", "Adjusted")
      df
    }, error = function(e) {
      warning("Could not load ", sym, ": ", conditionMessage(e))
      NULL
    })

    if (!is.null(result)) {
      stock_list[[sym]] <- result
      if (assign_global) {
        assign(paste0(sym, "_df"), result, envir = .GlobalEnv)
      }
    }
  }

  message("Loaded ", length(stock_list), " of ", length(symbols), " symbols.")
  stock_list
}


# -----------------------------------------------------------------------------
# stat_mode()
# Base R has no function for the statistical mode. Prices are continuous, so
# values are rounded (to the nearest dollar by default) before finding the
# most frequent price level. If several values tie, the lowest is returned.
# -----------------------------------------------------------------------------
stat_mode <- function(x, digits = 0) {
  x <- round(x[!is.na(x)], digits)
  if (length(x) == 0) return(NA_real_)
  freq <- table(x)
  as.numeric(names(freq)[which.max(freq)])
}


# -----------------------------------------------------------------------------
# calculate_statistics()
# Takes ONE stock's data frame and returns a list with:
#   $summary        : one-row data frame with mean, median, mode, standard
#                     deviation, min, max and latest moving averages of the
#                     closing price, plus daily-return statistics
#   $moving_averages: data frame of Date, Close and SMA/EMA columns
#
# Arguments
#   df        : data frame produced by load_stock_data()
#   ma_window : vector of moving-average window lengths (trading days)
#   price_col : column to analyse (default "Close")
# -----------------------------------------------------------------------------
calculate_statistics <- function(df, ma_window = c(20, 50, 200),
                                 price_col = "Close") {
  price <- df[[price_col]]
  n <- length(price)

  # Moving averages (TTR) ------------------------------------------------------
  ma_df <- data.frame(Date = df$Date, Close = price)
  for (w in ma_window) {
    ma_df[[paste0("SMA_", w)]] <- if (n >= w) as.numeric(SMA(price, n = w)) else NA
  }
  ma_df[["EMA_20"]] <- if (n >= 20) as.numeric(EMA(price, n = 20)) else NA

  # Daily returns (%) ----------------------------------------------------------
  daily_ret <- c(NA, diff(price) / head(price, -1)) * 100

  last_ma <- sapply(ma_window, function(w) tail(ma_df[[paste0("SMA_", w)]], 1))
  names(last_ma) <- paste0("SMA_", ma_window)

  summary_df <- data.frame(
    Start         = min(df$Date),
    End           = max(df$Date),
    Trading_Days  = n,
    Mean          = mean(price, na.rm = TRUE),
    Median        = median(price, na.rm = TRUE),
    Mode          = stat_mode(price),
    Std_Dev       = sd(price, na.rm = TRUE),
    Min           = min(price, na.rm = TRUE),
    Max           = max(price, na.rm = TRUE),
    Last_Close    = tail(price, 1),
    t(last_ma),
    Avg_Volume    = mean(df$Volume, na.rm = TRUE),
    Mean_Return_pct = mean(daily_ret, na.rm = TRUE),
    SD_Return_pct   = sd(daily_ret, na.rm = TRUE),
    check.names = FALSE
  )

  list(summary = summary_df, moving_averages = ma_df,
       daily_returns = data.frame(Date = df$Date, Return_pct = daily_ret))
}


# -----------------------------------------------------------------------------
# calculate_portfolio_statistics()
# Applies calculate_statistics() to every stock in the list and returns
#   $by_stock : named list of the individual results
#   $table    : one data frame with a row per symbol (structured format)
# -----------------------------------------------------------------------------
calculate_portfolio_statistics <- function(stock_list, ...) {
  by_stock <- lapply(stock_list, calculate_statistics, ...)
  table <- do.call(rbind, lapply(names(by_stock), function(s) {
    cbind(Symbol = s, by_stock[[s]]$summary)
  }))
  rownames(table) <- NULL
  list(by_stock = by_stock, table = table)
}
