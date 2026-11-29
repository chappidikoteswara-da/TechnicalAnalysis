# =============================================================================
#  BDA400 - Data Science Tools and Techniques
#  Assignment 6: Technical Analysis using R - Visualization Phase
#
#  Portfolio Technical-Analysis Dashboard built with R Shiny
#
#  What this app does
#    * Fetches historical OHLCV stock data from web sources (Yahoo Finance by
#      default, with Tiingo / Alpha Vantage / CSV upload / offline demo data
#      as fall-backs) using the 'quantmod' package.
#    * Visualises the data as a Line, Area, Candlestick or OHLC-bar chart
#      (ggplot2) for a user-selected date range and time frame
#      (Daily / Weekly / Monthly).
#    * Overlays technical indicators - Moving Averages, Bollinger Bands, RSI,
#      MACD and Volume - each of which can be switched on and off.
#    * Applies a configurable trading strategy (MA crossover, RSI
#      mean-reversion, MACD crossover, or a combined "majority vote" rule),
#      generates Buy / Sell / Hold signals and annotates them on the chart.
#    * Back-tests the strategy against buy-and-hold and shows a multi-stock
#      portfolio overview.
#
#  How to run
#    1. Open this file in RStudio and click "Run App", or
#    2. From the R console:  shiny::runApp("path/to/this/folder")
#
#  The script is organised into sections that mirror the assignment steps:
#    STEP 1 - Data Collection and Setup
#    STEP 2 - Visualizing Stock Data
#    STEP 3 - Overlay Technical Indicators
#    STEP 4 - Implement Trading Rules and Annotations
#    STEP 5 - Shiny UI and Server (puts everything together)
# =============================================================================


# =============================================================================
# STEP 1 - DATA COLLECTION AND SETUP
# =============================================================================

# ---- 1a. Install and load the necessary packages ----------------------------
# The assignment requires shiny, ggplot2 and quantmod. We also use:
#   TTR       - technical indicators (installed together with quantmod)
#   patchwork - stacks the price / RSI / MACD panels into one figure
#   scales    - nicer axis labels ($, %)
#   bslib     - a modern Bootstrap theme for the Shiny UI
# Any package that is missing is installed automatically the first time.
required_packages <- c("shiny", "ggplot2", "quantmod", "TTR",
                       "patchwork", "scales", "bslib")

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(shiny)
  library(ggplot2)
  library(quantmod)   # getSymbols(), OHLC helpers, to.weekly()/to.monthly()
  library(TTR)        # SMA(), EMA(), RSI(), MACD(), BBands()
  library(patchwork)  # combine several ggplots vertically
  library(scales)
  library(bslib)
})

options(getSymbols.warning4.0 = FALSE, getSymbols.yahoo.warning = FALSE)


# ---- 1b. Choose a data source -----------------------------------------------
# Yahoo Finance is the primary source (as required by the assignment).
# To make the dashboard robust we add fall-back sources:
#   * Tiingo        (free API key, set env var TIINGO_API_KEY)
#   * Alpha Vantage (free API key, set env var ALPHAVANTAGE_API_KEY)
#   * Upload CSV    (any file with Date, Open, High, Low, Close[, Volume])
#   * Offline demo  (simulated prices - lets the app run with no internet)
# "Auto" tries Yahoo -> Tiingo -> Alpha Vantage -> Offline demo in order.
DATA_SOURCES <- c(
  "Auto (Yahoo, then fall-backs)" = "auto",
  "Yahoo Finance"                 = "yahoo",
  "Tiingo (API key)"              = "tiingo",
  "Alpha Vantage (API key)"       = "av",
  "Upload CSV file"               = "csv",
  "Offline demo (simulated)"      = "demo"
)

# Default values (same as the assignment template, but more recent dates)
stock_symbol <- "AAPL"                         # default stock symbol
start_date   <- Sys.Date() - 365               # default start date (1 year)
end_date     <- Sys.Date()                     # default end date

# Tickers offered in the drop-down (the user can also type any other symbol)
POPULAR_TICKERS <- c("AAPL", "MSFT", "GOOGL", "AMZN", "NVDA", "META", "TSLA",
                     "JPM", "V", "KO", "SPY", "QQQ", "SHOP.TO", "RY.TO", "TD.TO")


# ---- 1c. Helper: clean and standardise downloaded data ----------------------
# Different sources name their columns differently (e.g. "AAPL.Close",
# "close", "adjClose"). This function renames them to Open/High/Low/Close/
# Volume/Adjusted and handles missing or inconsistent values.
standardise_ohlc <- function(x) {
  if (is.null(x) || NROW(x) == 0) stop("No rows returned.")

  nm  <- tolower(colnames(x))
  pick <- function(pattern) {
    i <- grep(pattern, nm)
    if (length(i) == 0) NULL else x[, i[1]]
  }
  op <- pick("open$");  hi <- pick("high$"); lo <- pick("low$")
  cl <- pick("(^|\\.)close$")
  vo <- pick("volume$"); ad <- pick("adj")

  if (is.null(cl)) stop("No Close column found.")
  # If the source only provides closing prices, build flat OHLC bars
  if (is.null(op)) op <- cl
  if (is.null(hi)) hi <- cl
  if (is.null(lo)) lo <- cl
  if (is.null(vo)) vo <- xts(rep(0, NROW(cl)), index(cl))

  out <- merge(op, hi, lo, cl, vo)
  colnames(out) <- c("Open", "High", "Low", "Close", "Volume")
  if (!is.null(ad)) {
    out$Adjusted <- ad
  }
  storage.mode(out) <- "double"

  # -- Missing-data handling --
  out <- out[!duplicated(index(out)), ]          # duplicated dates
  out <- out[order(index(out)), ]                # make sure it is sorted
  out <- out[!is.na(out$Close), ]                # rows with no close price
  out[, c("Open", "High", "Low")] <- na.locf(out[, c("Open", "High", "Low")],
                                             na.rm = FALSE)
  out$Open[is.na(out$Open)] <- out$Close[is.na(out$Open)]
  out$High[is.na(out$High)] <- out$Close[is.na(out$High)]
  out$Low[is.na(out$Low)]   <- out$Close[is.na(out$Low)]
  out$Volume[is.na(out$Volume)] <- 0

  # -- Consistency: High must be the max and Low the min of the bar --
  out$High <- pmax(out$High, out$Open, out$Close)
  out$Low  <- pmin(out$Low,  out$Open, out$Close)

  if (NROW(out) < 2) stop("Not enough valid rows after cleaning.")
  out
}


# ---- 1d. Helper: offline demo data ------------------------------------------
# Generates a realistic-looking random-walk price series (geometric Brownian
# motion with changing trend) so the app works even with no internet. The
# series is seeded by the ticker so the same ticker always gives the same data.
simulate_stock_data <- function(symbol, from, to) {
  # Always simulate from a fixed origin so a ticker's history is identical
  # no matter which date range is requested, then cut out the range.
  origin <- min(as.Date("2015-01-01"), as.Date(from))
  dates <- seq(origin, as.Date(to), by = "day")
  dates <- dates[!format(dates, "%u") %in% c("6", "7")]   # weekdays only
  n     <- length(dates)
  set.seed(sum(utf8ToInt(symbol)) * 7 + 11)

  start_px <- runif(1, 20, 120)
  drift    <- 0.0012 * sin(seq(0, runif(1, 40, 70) * pi, length.out = n)) + 0.0003
  ret      <- rnorm(n, mean = drift, sd = runif(1, 0.012, 0.022))
  close    <- start_px * cumprod(1 + ret)
  open     <- c(start_px, head(close, -1)) * (1 + rnorm(n, 0, 0.004))
  high     <- pmax(open, close) * (1 + abs(rnorm(n, 0, 0.008)))
  low      <- pmin(open, close) * (1 - abs(rnorm(n, 0, 0.008)))
  volume   <- round(rlnorm(n, log(2e7), 0.35))

  x <- xts(cbind(Open = open, High = high, Low = low, Close = close,
                 Volume = volume, Adjusted = close), order.by = dates)
  x[paste0(as.Date(from), "/", as.Date(to))]
}


# ---- 1e. Helper: read an uploaded CSV ----------------------------------------
read_csv_prices <- function(path) {
  df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  date_col <- grep("date|time", names(df), ignore.case = TRUE)[1]
  if (is.na(date_col)) stop("CSV needs a 'Date' column.")
  dates <- as.Date(df[[date_col]],
                   tryFormats = c("%Y-%m-%d", "%m/%d/%Y", "%d/%m/%Y", "%Y/%m/%d"))
  num <- df[, -date_col, drop = FALSE]
  num[] <- lapply(num, function(v) suppressWarnings(as.numeric(gsub("[$,]", "", v))))
  xts(as.matrix(num), order.by = dates)
}


# ---- 1f. Fetch historical stock data (with error handling) ------------------
# Returns a list:  data    = cleaned xts object (Open..Volume)
#                  source  = which source actually delivered the data
#                  log     = messages about failed attempts / fall-backs
fetch_stock_data <- function(symbol, from, to, source = "auto",
                             csv_path = NULL, use_adjusted = TRUE) {
  symbol <- toupper(trimws(symbol))
  if (!grepl("^[A-Z0-9.^=\\-]{1,15}$", symbol)) {
    stop("'", symbol, "' is not a valid ticker symbol.")
  }
  from <- as.Date(from); to <- as.Date(to)
  if (from >= to) stop("Start date must be before end date.")

  log <- character(0)

  # One function per source; each either returns data or throws an error
  get_from <- function(src) {
    switch(src,
      yahoo = getSymbols(symbol, src = "yahoo", from = from, to = to + 1,
                         auto.assign = FALSE),
      tiingo = {
        key <- Sys.getenv("TIINGO_API_KEY")
        if (key == "") stop("TIINGO_API_KEY environment variable not set.")
        getSymbols(symbol, src = "tiingo", from = from, to = to,
                   api.key = key, auto.assign = FALSE)
      },
      av = {
        key <- Sys.getenv("ALPHAVANTAGE_API_KEY")
        if (key == "") stop("ALPHAVANTAGE_API_KEY environment variable not set.")
        x <- getSymbols(symbol, src = "av", api.key = key, output.size = "full",
                        auto.assign = FALSE)
        x[paste0(from, "/", to)]
      },
      csv = {
        if (is.null(csv_path)) stop("No CSV file uploaded.")
        x <- read_csv_prices(csv_path)
        x[paste0(from, "/", to)]
      },
      demo = simulate_stock_data(symbol, from, to)
    )
  }

  labels <- c(yahoo = "Yahoo Finance", tiingo = "Tiingo",
              av = "Alpha Vantage", csv = "Uploaded CSV",
              demo = "Offline demo (simulated data)")
  order  <- if (source == "auto") c("yahoo", "tiingo", "av", "demo") else source

  for (src in order) {
    result <- tryCatch({
      x <- standardise_ohlc(get_from(src))
      # Optionally adjust OHLC for splits & dividends using the Adjusted column
      if (use_adjusted && "Adjusted" %in% colnames(x)) {
        ratio <- x$Adjusted / x$Close
        ratio[!is.finite(ratio)] <- 1
        x[, c("Open", "High", "Low", "Close")] <-
          x[, c("Open", "High", "Low", "Close")] * as.numeric(ratio)
      }
      x
    }, error = function(e) {
      log <<- c(log, sprintf("%s failed: %s", labels[[src]],
                             gsub("\\s+", " ", conditionMessage(e))))
      NULL
    })
    if (!is.null(result)) {
      return(list(data = result[, c("Open", "High", "Low", "Close", "Volume")],
                  source = labels[[src]], log = log))
    }
  }
  stop(paste(c("Could not load data for ", symbol, ".", log), collapse = " "))
}


# ---- 1g. Convert to the selected time frame ---------------------------------
# Daily data are aggregated into Weekly or Monthly OHLC bars with quantmod.
apply_time_frame <- function(x, time_frame = "Daily") {
  switch(time_frame,
    Daily   = x,
    Weekly  = to.weekly(x,  name = NULL, indexAt = "endof", drop.time = TRUE),
    Monthly = to.monthly(x, name = NULL, indexAt = "endof", drop.time = TRUE)
  )
}

# Calendar days per bar - used to download enough history before the chosen
# start date so that long indicators (e.g. a 50-bar MA) are ready on day one.
days_per_bar <- c(Daily = 1.5, Weekly = 7, Monthly = 31)


# =============================================================================
# STEP 3 - TECHNICAL INDICATORS (calculation)
# =============================================================================
# Indicators are calculated on the FULL downloaded history (including the
# warm-up buffer) and only afterwards filtered to the visible date range, so
# lines start at the first visible bar instead of being blank.

safe_indicator <- function(expr, n, cols = 1) {
  tryCatch(expr, error = function(e) matrix(NA_real_, n, cols))
}

compute_indicators <- function(x, p) {
  n   <- NROW(x)
  cl  <- Cl(x)
  ma  <- if (p$ma_type == "EMA") EMA else SMA

  df <- data.frame(Date = as.Date(index(x)), coredata(x), row.names = NULL)

  # Moving averages (short & long)
  df$MA_short <- as.numeric(safe_indicator(ma(cl, n = p$short_n), n))
  df$MA_long  <- as.numeric(safe_indicator(ma(cl, n = p$long_n),  n))

  # Bollinger Bands (20, 2) on typical price
  bb <- safe_indicator(BBands(HLC(x), n = p$bb_n, sd = p$bb_sd), n, 4)
  df$BB_up <- as.numeric(bb[, 3]); df$BB_mid <- as.numeric(bb[, 2])
  df$BB_dn <- as.numeric(bb[, 1])

  # Relative Strength Index
  df$RSI <- as.numeric(safe_indicator(RSI(cl, n = p$rsi_n), n))

  # MACD (values in price units, not %)
  m <- safe_indicator(MACD(cl, nFast = p$macd_fast, nSlow = p$macd_slow,
                           nSig = p$macd_sig, maType = "EMA", percent = FALSE),
                      n, 2)
  df$MACD        <- as.numeric(m[, 1])
  df$MACD_signal <- as.numeric(m[, 2])
  df$MACD_hist   <- df$MACD - df$MACD_signal
  df
}


# =============================================================================
# STEP 4 - TRADING RULES (signal generation)
# =============================================================================
# Each rule produces, for every bar:
#   Bias   - the per-bar state exactly as in the assignment template
#            ("Buy" when short MA > long MA, "Sell" when below, else "Hold")
#   Signal - the actionable event: "Buy" / "Sell" on the bar where the rule
#            triggers (e.g. the crossover itself), "Hold" on all other bars
#   Position - 1 when the (long-only) strategy holds the stock, 0 when flat

lag1 <- function(v) c(NA, head(v, -1))
cross_above <- function(a, b) {
  r <- a > b & lag1(a) <= lag1(b); r[is.na(r)] <- FALSE; r
}
cross_below <- function(a, b) {
  r <- a < b & lag1(a) >= lag1(b); r[is.na(r)] <- FALSE; r
}
to_bias <- function(score, threshold = 1) {
  out <- ifelse(score >= threshold, "Buy",
                ifelse(score <= -threshold, "Sell", "Hold"))
  out[is.na(out)] <- "Hold"
  out
}

STRATEGIES <- c(
  "Moving Average Crossover"           = "ma",
  "RSI Overbought / Oversold"          = "rsi",
  "MACD Signal-Line Crossover"         = "macd",
  "Combined (majority vote MA+RSI+MACD)" = "combo"
)

generate_signals <- function(df, strategy, p) {
  s <- df$MA_short; l <- df$MA_long

  if (strategy == "ma") {
    # Rule from the assignment: short-term MA crossing the long-term MA
    df$Bias  <- to_bias(sign(s - l))
    buy_ev   <- cross_above(s, l)
    sell_ev  <- cross_below(s, l)

  } else if (strategy == "rsi") {
    # Mean reversion: Buy when RSI climbs back ABOVE the oversold level,
    # Sell when RSI falls back BELOW the overbought level.
    df$Bias  <- to_bias(ifelse(df$RSI < p$rsi_os, 1,
                               ifelse(df$RSI > p$rsi_ob, -1, 0)))
    buy_ev   <- cross_above(df$RSI, rep(p$rsi_os, nrow(df)))
    sell_ev  <- cross_below(df$RSI, rep(p$rsi_ob, nrow(df)))

  } else if (strategy == "macd") {
    # Momentum: MACD line crossing its signal line
    df$Bias  <- to_bias(sign(df$MACD - df$MACD_signal))
    buy_ev   <- cross_above(df$MACD, df$MACD_signal)
    sell_ev  <- cross_below(df$MACD, df$MACD_signal)

  } else {
    # Combined rule - each indicator casts a vote (+1 bullish, -1 bearish):
    #   MA   : +1 if short MA > long MA, -1 if below
    #   MACD : +1 if MACD > signal line, -1 if below
    #   RSI  : +1 if oversold, -1 if overbought, 0 otherwise
    # Buy when the total score >= 2, Sell when <= -2, otherwise Hold.
    votes <- cbind(sign(s - l), sign(df$MACD - df$MACD_signal),
                   ifelse(df$RSI < p$rsi_os, 1, ifelse(df$RSI > p$rsi_ob, -1, 0)))
    votes[is.na(votes)] <- 0
    df$Score <- rowSums(votes)
    df$Bias  <- to_bias(df$Score, threshold = 2)
    buy_ev   <- df$Bias == "Buy"  & lag1(df$Bias) != "Buy"
    sell_ev  <- df$Bias == "Sell" & lag1(df$Bias) != "Sell"
    buy_ev[is.na(buy_ev)] <- FALSE; sell_ev[is.na(sell_ev)] <- FALSE
  }

  # Keep only alternating events (Buy, Sell, Buy, ...) so we never annotate a
  # second "Buy" while already holding the stock, and derive the position.
  signal   <- rep("Hold", nrow(df))
  position <- numeric(nrow(df))
  last <- "none"; pos <- 0
  for (i in seq_len(nrow(df))) {
    if (buy_ev[i] && last != "Buy")       { signal[i] <- "Buy";  last <- "Buy";  pos <- 1 }
    else if (sell_ev[i] && last != "Sell") { signal[i] <- "Sell"; last <- "Sell"; pos <- 0 }
    position[i] <- pos
  }
  df$Signal   <- signal
  df$Position <- position
  df
}


# ---- Back-test: strategy vs. buy-and-hold over the visible range ------------
# Trades are executed at the close of the bar AFTER the signal (no look-ahead).
backtest <- function(df, cost_bps = 0, bars_per_year = 252) {
  ret     <- c(0, diff(df$Close) / head(df$Close, -1))
  pos_lag <- c(0, head(df$Position, -1))     # yesterday's decision
  trades  <- abs(diff(c(0, pos_lag)))
  strat_r <- pos_lag * ret - trades * cost_bps / 1e4

  df$Strategy_equity <- cumprod(1 + strat_r)
  df$BuyHold_equity  <- df$Close / df$Close[1]

  dd <- function(eq) min(eq / cummax(eq) - 1)
  ann <- function(eq) eq[length(eq)]^(bars_per_year / max(1, length(eq) - 1)) - 1

  # Round-trip trades for the win rate
  entries <- which(df$Signal == "Buy"); exits <- which(df$Signal == "Sell")
  pnl <- c()
  for (e in entries) {
    x <- exits[exits > e][1]
    exit_px <- if (is.na(x)) tail(df$Close, 1) else df$Close[x]
    pnl <- c(pnl, exit_px / df$Close[e] - 1)
  }

  stats <- data.frame(
    Metric = c("Total return", "Annualised return", "Annualised volatility",
               "Sharpe ratio (rf = 0)", "Max drawdown", "Round-trip trades",
               "Win rate", "Time in market"),
    Strategy = c(
      percent(tail(df$Strategy_equity, 1) - 1, 0.1),
      percent(ann(df$Strategy_equity), 0.1),
      percent(sd(strat_r) * sqrt(bars_per_year), 0.1),
      sprintf("%.2f", mean(strat_r) / sd(strat_r) * sqrt(bars_per_year)),
      percent(dd(df$Strategy_equity), 0.1),
      as.character(length(pnl)),
      if (length(pnl)) percent(mean(pnl > 0), 1) else "-",
      percent(mean(pos_lag), 1)),
    `Buy & Hold` = c(
      percent(tail(df$BuyHold_equity, 1) - 1, 0.1),
      percent(ann(df$BuyHold_equity), 0.1),
      percent(sd(ret) * sqrt(bars_per_year), 0.1),
      sprintf("%.2f", mean(ret) / sd(ret) * sqrt(bars_per_year)),
      percent(dd(df$BuyHold_equity), 0.1),
      "1", "-", "100%"),
    check.names = FALSE)
  list(data = df, stats = stats)
}


# =============================================================================
# STEP 2 & 3 & 4 - CHART BUILDING (ggplot2)
# =============================================================================
UP_COL <- "#16a34a"; DN_COL <- "#dc2626"; PRICE_COL <- "#1d4ed8"
IND_COLS <- c("Short MA" = "#f59e0b", "Long MA" = "#7c3aed",
              "Bollinger Bands" = "#64748b")

base_theme <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "top", legend.title = element_blank(),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey35"))

bar_width <- function(dates) {
  if (length(dates) < 2) return(1)
  0.7 * as.numeric(stats::median(diff(dates)))
}

# ---- Price panel: chart type + MA/Bollinger overlays + signal annotations ---
build_price_panel <- function(df, chart_type, indicators, p, annotate_mode,
                              title, subtitle) {
  w   <- bar_width(df$Date)
  up  <- df$Close >= df$Open
  col <- ifelse(up, UP_COL, DN_COL)
  g   <- ggplot(df, aes(x = Date))

  # --- Chart type (Step 2) ---
  if (chart_type == "Line") {
    g <- g + geom_line(aes(y = Close), colour = PRICE_COL, linewidth = 0.8)
  } else if (chart_type == "Area") {
    floor_y <- min(df$Low, na.rm = TRUE) * 0.98
    g <- g + geom_ribbon(aes(ymin = floor_y, ymax = Close),
                         fill = PRICE_COL, alpha = 0.18) +
      geom_line(aes(y = Close), colour = PRICE_COL, linewidth = 0.8)
  } else if (chart_type == "Candlestick") {
    body_lo <- pmin(df$Open, df$Close); body_hi <- pmax(df$Open, df$Close)
    tiny <- diff(range(df$Close)) * 0.001
    body_hi <- ifelse(body_hi - body_lo < tiny, body_lo + tiny, body_hi)
    g <- g +
      geom_segment(aes(xend = Date, y = Low, yend = High), colour = col,
                   linewidth = 0.4) +
      geom_rect(aes(xmin = Date - w / 2, xmax = Date + w / 2,
                    ymin = body_lo, ymax = body_hi), fill = col, colour = col,
                linewidth = 0.2)
  } else { # OHLC bars
    g <- g +
      geom_segment(aes(xend = Date, y = Low, yend = High), colour = col) +
      geom_segment(aes(x = Date - w / 2, xend = Date, y = Open, yend = Open),
                   colour = col) +
      geom_segment(aes(x = Date, xend = Date + w / 2, y = Close, yend = Close),
                   colour = col)
  }

  # --- Overlays on the price scale (Step 3) ---
  if ("Bollinger Bands" %in% indicators) {
    g <- g +
      geom_ribbon(aes(ymin = BB_dn, ymax = BB_up), fill = "#94a3b8",
                  alpha = 0.15, na.rm = TRUE) +
      geom_line(aes(y = BB_up, colour = "Bollinger Bands"), linewidth = 0.4,
                linetype = "dashed", na.rm = TRUE) +
      geom_line(aes(y = BB_dn, colour = "Bollinger Bands"), linewidth = 0.4,
                linetype = "dashed", na.rm = TRUE)
  }
  if ("Moving Averages" %in% indicators) {
    g <- g +
      geom_line(aes(y = MA_short, colour = "Short MA"), linewidth = 0.8, na.rm = TRUE) +
      geom_line(aes(y = MA_long,  colour = "Long MA"),  linewidth = 0.8, na.rm = TRUE)
  }
  g <- g + scale_colour_manual(
    values = IND_COLS, breaks = names(IND_COLS),
    labels = c("Short MA" = sprintf("%s %d", p$ma_type, p$short_n),
               "Long MA"  = sprintf("%s %d", p$ma_type, p$long_n),
               "Bollinger Bands" = sprintf("Bollinger (%d, %g)", p$bb_n, p$bb_sd)))

  # --- Signal annotations (Step 4) ---
  ev <- df[df$Signal != "Hold", ]
  rng <- diff(range(c(df$Low, df$High)))
  if (annotate_mode %in% c("events", "both") && nrow(ev) > 0) {
    ev$y     <- ifelse(ev$Signal == "Buy", ev$Low - 0.04 * rng, ev$High + 0.04 * rng)
    ev$label <- paste0(toupper(ev$Signal), "\n", dollar(ev$Close, 0.01))
    ev$fill  <- ifelse(ev$Signal == "Buy", UP_COL, DN_COL)
    buys <- ev[ev$Signal == "Buy", ]; sells <- ev[ev$Signal == "Sell", ]
    g <- g +
      geom_vline(data = ev, aes(xintercept = Date), colour = ev$fill,
                 alpha = 0.25, linetype = "dotted") +
      geom_point(data = buys, aes(y = y), shape = 24, size = 3.5,
                 fill = UP_COL, colour = "white") +
      geom_point(data = sells, aes(y = y), shape = 25, size = 3.5,
                 fill = DN_COL, colour = "white") +
      geom_label(data = buys, aes(y = y, label = label), vjust = 1.25,
                 size = 3, fill = UP_COL, colour = "white", fontface = "bold",
                 label.size = 0, lineheight = 0.9) +
      geom_label(data = sells, aes(y = y, label = label), vjust = -0.25,
                 size = 3, fill = DN_COL, colour = "white", fontface = "bold",
                 label.size = 0, lineheight = 0.9)
  }
  if (annotate_mode %in% c("bars", "both")) {
    # Assignment-style: label EVERY bar with its Buy / Sell / Hold state
    df$lab_y <- df$Low - 0.015 * rng
    g <- g + geom_text(aes(y = lab_y, label = substr(Bias, 1, 1),
                           colour = NULL), data = df,
                       colour = ifelse(df$Bias == "Buy", UP_COL,
                                       ifelse(df$Bias == "Sell", DN_COL, "grey50")),
                       size = 2.6, vjust = 1, check_overlap = TRUE,
                       fontface = "bold")
  }

  g + scale_y_continuous(labels = dollar, expand = expansion(mult = 0.12)) +
    labs(title = title, subtitle = subtitle, x = NULL, y = "Price") +
    base_theme
}

# ---- Lower panels: Volume, RSI, MACD ----------------------------------------
build_volume_panel <- function(df) {
  ggplot(df, aes(Date, Volume)) +
    geom_col(fill = ifelse(df$Close >= df$Open, UP_COL, DN_COL), alpha = 0.6,
             width = bar_width(df$Date)) +
    scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
    labs(x = NULL, y = "Volume") + base_theme
}

build_rsi_panel <- function(df, p) {
  ggplot(df, aes(Date, RSI)) +
    annotate("rect", xmin = min(df$Date), xmax = max(df$Date), ymin = p$rsi_os, ymax = p$rsi_ob,
             fill = "#7c3aed", alpha = 0.06) +
    geom_hline(yintercept = c(p$rsi_os, p$rsi_ob), linetype = "dashed",
               colour = c(UP_COL, DN_COL)) +
    geom_line(colour = "#7c3aed", linewidth = 0.7, na.rm = TRUE) +
    scale_y_continuous(limits = c(0, 100), breaks = c(0, p$rsi_os, 50, p$rsi_ob, 100)) +
    labs(x = NULL, y = sprintf("RSI(%d)", p$rsi_n)) + base_theme
}

build_macd_panel <- function(df, p) {
  ggplot(df, aes(Date)) +
    geom_col(aes(y = MACD_hist), width = bar_width(df$Date), na.rm = TRUE,
             fill = ifelse(!is.na(df$MACD_hist) & df$MACD_hist >= 0, UP_COL, DN_COL),
             alpha = 0.5) +
    geom_line(aes(y = MACD, colour = "MACD"), linewidth = 0.7, na.rm = TRUE) +
    geom_line(aes(y = MACD_signal, colour = "Signal"), linewidth = 0.7, na.rm = TRUE) +
    geom_hline(yintercept = 0, colour = "grey60") +
    scale_colour_manual(values = c(MACD = "#0ea5e9", Signal = "#f97316")) +
    labs(x = NULL, y = sprintf("MACD(%d,%d,%d)", p$macd_fast, p$macd_slow, p$macd_sig)) +
    base_theme + theme(legend.position = "right")
}

# ---- Combine everything into one figure -------------------------------------
build_dashboard_chart <- function(df, chart_type, indicators, p, annotate_mode,
                                  title, subtitle) {
  xlim <- range(df$Date)
  # Vertical guide lines on the lower panels so signals line up visually
  ev_dates <- df$Date[df$Signal != "Hold"]
  ev_cols  <- ifelse(df$Signal[df$Signal != "Hold"] == "Buy", UP_COL, DN_COL)
  add_common <- function(g, last = FALSE) {
    if (annotate_mode != "none" && length(ev_dates)) {
      g <- g + geom_vline(xintercept = ev_dates, colour = ev_cols,
                          alpha = 0.25, linetype = "dotted")
    }
    g <- g + coord_cartesian(xlim = xlim)
    if (!last) g <- g + theme(axis.text.x = element_blank())
    g
  }

  panels  <- list(build_price_panel(df, chart_type, indicators, p, annotate_mode,
                                    title, subtitle) + coord_cartesian(xlim = xlim))
  heights <- 3
  if ("Volume" %in% indicators) { panels <- c(panels, list(build_volume_panel(df)));  heights <- c(heights, 0.8) }
  if ("RSI"    %in% indicators) { panels <- c(panels, list(build_rsi_panel(df, p)));  heights <- c(heights, 1.1) }
  if ("MACD"   %in% indicators) { panels <- c(panels, list(build_macd_panel(df, p))); heights <- c(heights, 1.1) }

  k <- length(panels)
  if (k > 1) {
    panels[[1]] <- panels[[1]] + theme(axis.text.x = element_blank())
    for (i in 2:k) panels[[i]] <- add_common(panels[[i]], last = i == k)
  }
  wrap_plots(panels, ncol = 1, heights = heights)
}


# =============================================================================
# STEP 5 - SHINY USER INTERFACE
# =============================================================================
ui <- fluidPage(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  tags$head(tags$style(HTML("
    .kpi {background:#fff;border:1px solid #e5e7eb;border-radius:10px;
          padding:10px 14px;margin-bottom:12px}
    .kpi .lab {font-size:.75rem;color:#6b7280;text-transform:uppercase;letter-spacing:.04em}
    .kpi .val {font-size:1.35rem;font-weight:700}
    .well {background:#f8fafc}
    .source-note {font-size:.8rem;color:#6b7280}
  "))),

  titlePanel("Portfolio Technical-Analysis Dashboard",
             windowTitle = "BDA400 A6 - Stock Dashboard"),

  sidebarLayout(
    sidebarPanel(width = 3,
      # ---- Step 1 / 2 widgets: what data to load ----
      h5("1. Data"),
      selectizeInput("symbol", "Stock symbol:", choices = POPULAR_TICKERS,
                     selected = stock_symbol,
                     options = list(create = TRUE, placeholder = "Type a ticker")),
      selectInput("source", "Data source:", choices = DATA_SOURCES),
      conditionalPanel("input.source == 'csv'",
        fileInput("csv_file", "CSV (Date, Open, High, Low, Close, Volume):",
                  accept = ".csv")),
      dateRangeInput("date_range", "Select Date Range:",
                     start = start_date, end = end_date, max = Sys.Date()),
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly")),
      checkboxInput("adjusted", "Adjust for splits & dividends", TRUE),
      actionButton("refresh", "Refresh data", icon = icon("rotate"),
                   class = "btn-sm btn-outline-primary"),
      hr(),

      # ---- Step 2 widget: chart type ----
      h5("2. Chart"),
      radioButtons("chart_type", "Chart type:", inline = TRUE,
                   choices = c("Candlestick", "Line", "Area", "OHLC")),
      hr(),

      # ---- Step 3 widgets: indicator toggles + parameters ----
      h5("3. Technical indicators"),
      checkboxGroupInput("technical_indicators", "Show / hide overlays:",
        choices  = c("Moving Averages", "Bollinger Bands", "Volume", "RSI", "MACD"),
        selected = c("Moving Averages", "Volume", "RSI", "MACD")),
      tags$details(tags$summary("Indicator parameters"),
        radioButtons("ma_type", "MA type:", c("SMA", "EMA"), inline = TRUE),
        sliderInput("short_n", "Short MA period:", 5, 100, 20),
        sliderInput("long_n",  "Long MA period:", 10, 250, 50),
        sliderInput("rsi_n",   "RSI period:", 2, 30, 14),
        sliderInput("rsi_band", "RSI oversold / overbought:", 5, 95, c(30, 70)),
        sliderInput("macd_fast", "MACD fast EMA:", 2, 30, 12),
        sliderInput("macd_slow", "MACD slow EMA:", 10, 60, 26),
        sliderInput("macd_sig",  "MACD signal EMA:", 2, 20, 9),
        sliderInput("bb_n", "Bollinger period:", 5, 50, 20),
        sliderInput("bb_sd", "Bollinger std. devs:", 1, 3, 2, step = 0.5)
      ),
      hr(),

      # ---- Step 4 widgets: trading rules & annotations ----
      h5("4. Trading rules"),
      selectInput("strategy", "Strategy:", choices = STRATEGIES),
      radioButtons("annotate_mode", "Annotate chart with:",
        choices = c("Signal events (Buy/Sell labels)" = "events",
                    "Every bar (B / S / H)"           = "bars",
                    "Both" = "both", "None" = "none")),
      numericInput("cost_bps", "Transaction cost per trade (bps):", 5, 0, 100, 1)
    ),

    mainPanel(width = 9,
      uiOutput("kpis"),
      tabsetPanel(id = "tabs",
        tabPanel("Chart", br(),
                 plotOutput("stock_chart", height = "auto"),
                 div(class = "source-note", textOutput("source_note"))),
        tabPanel("Signals", br(),
                 p("Every Buy / Sell event generated by the selected rule in the chosen range."),
                 tableOutput("signal_table"),
                 downloadButton("dl_signals", "Download all bars with signals (CSV)")),
        tabPanel("Back-test", br(),
                 plotOutput("equity_chart", height = "380px"),
                 tableOutput("bt_stats"),
                 p(class = "source-note",
                   "Long-only: buy on a Buy signal, go to cash on a Sell signal; trades fill at the",
                   "next bar's close. Educational only - not investment advice.")),
        tabPanel("Portfolio", br(),
                 fluidRow(
                   column(8, selectizeInput("portfolio", "Portfolio holdings (equal weight):",
                            choices = POPULAR_TICKERS, multiple = TRUE,
                            selected = c("AAPL", "MSFT", "NVDA", "KO", "SPY"),
                            options = list(create = TRUE), width = "100%")),
                   column(4, br(), actionButton("load_portfolio", "Update portfolio",
                                                class = "btn-primary"))),
                 plotOutput("portfolio_chart", height = "380px"),
                 tableOutput("portfolio_table")),
        tabPanel("Data", br(), tableOutput("data_table")),
        tabPanel("About the rules", br(), uiOutput("rules_help"))
      )
    )
  )
)


# =============================================================================
# STEP 5 - SHINY SERVER LOGIC
# =============================================================================
server <- function(input, output, session) {

  # ---- Collect indicator / rule parameters into one list ----
  params <- reactive({
    validate(need(input$short_n < input$long_n,
                  "The short MA period must be smaller than the long MA period."),
             need(input$macd_fast < input$macd_slow,
                  "MACD fast period must be smaller than the slow period."))
    list(ma_type = input$ma_type, short_n = input$short_n, long_n = input$long_n,
         rsi_n = input$rsi_n, rsi_os = input$rsi_band[1], rsi_ob = input$rsi_band[2],
         macd_fast = input$macd_fast, macd_slow = input$macd_slow,
         macd_sig = input$macd_sig, bb_n = input$bb_n, bb_sd = input$bb_sd)
  })

  # ---- STEP 1: fetch the data (cached; re-runs only when inputs change) ----
  # We download extra history before the start date (a warm-up buffer) so the
  # long indicators already have values on the first visible bar. The buffer
  # is rounded up to whole years so slider tweaks reuse the cached download.
  buffer_years <- reactive({
    p <- params()
    bars <- max(p$long_n, p$macd_slow + p$macd_sig, p$rsi_n, p$bb_n) * 1.2
    ceiling(bars * days_per_bar[[input$time_frame]] / 365)
  })

  raw_data <- reactive({
    req(input$symbol, input$date_range)
    input$refresh
    validate(need(input$date_range[1] < input$date_range[2],
                  "Start date must be before end date."))
    if (input$source == "csv") validate(need(input$csv_file, "Please upload a CSV file."))
    from <- as.Date(input$date_range[1]) - 365 * buffer_years()
    res <- tryCatch(
      withProgress(message = paste("Fetching", toupper(input$symbol), "..."),
        fetch_stock_data(input$symbol, from, input$date_range[2], input$source,
                         csv_path = input$csv_file$datapath,
                         use_adjusted = input$adjusted)),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 10)
        NULL
      })
    validate(need(!is.null(res), "Data could not be loaded - see the message."))
    if (length(res$log) && input$source == "auto") {
      showNotification(paste("Using", res$source, "-", paste(res$log, collapse = " | ")),
                       type = "warning", duration = 8)
    }
    res
  }) |> bindCache(input$symbol, input$source, input$date_range, input$adjusted,
                  buffer_years(), input$time_frame, input$refresh,
                  input$csv_file$datapath)

  # ---- STEP 2-4: time frame -> indicators -> signals -> filter to range ----
  analysed <- reactive({
    x  <- apply_time_frame(raw_data()$data, input$time_frame)
    df <- compute_indicators(x, params())
    df <- generate_signals(df, input$strategy, params())
    # Filter on the selected date range (as in the assignment template)
    df <- subset(df, Date >= input$date_range[1] & Date <= input$date_range[2])
    validate(need(nrow(df) >= 2, "Not enough bars in this range - widen the dates."))
    df
  })

  bt <- reactive({
    backtest(analysed(), input$cost_bps,
             c(Daily = 252, Weekly = 52, Monthly = 12)[[input$time_frame]])
  })

  # ---- KPI cards ----
  output$kpis <- renderUI({
    df <- analysed(); last <- tail(df, 1)
    chg <- last$Close / df$Close[1] - 1
    last_sig <- tail(df[df$Signal != "Hold", ], 1)
    st <- bt()$stats
    card <- function(lab, val, col = "#111827")
      column(3, div(class = "kpi", div(class = "lab", lab),
                    div(class = "val", style = paste0("color:", col), val)))
    fluidRow(
      card(paste(toupper(input$symbol), "last close"), dollar(last$Close, 0.01)),
      card("Change in range", percent(chg, 0.1), if (chg >= 0) UP_COL else DN_COL),
      card("Current bias / last signal",
           paste(last$Bias, "/", if (nrow(last_sig))
             paste(last_sig$Signal, format(last_sig$Date, "%b %d")) else "none"),
           c(Buy = UP_COL, Sell = DN_COL, Hold = "#6b7280")[[last$Bias]]),
      card("Strategy vs buy & hold",
           paste(st$Strategy[1], "vs", st$`Buy & Hold`[1])))
  })

  # ---- Main chart ----
  n_panels <- reactive(1 + sum(c("Volume", "RSI", "MACD") %in% input$technical_indicators))
  output$stock_chart <- renderPlot({
    df <- analysed(); p <- params()
    title <- sprintf("%s - %s %s chart", toupper(input$symbol), input$time_frame,
                     tolower(input$chart_type))
    subtitle <- sprintf("%s to %s  |  Strategy: %s  |  %d Buy / %d Sell signals",
                        format(min(df$Date)), format(max(df$Date)),
                        names(STRATEGIES)[STRATEGIES == input$strategy],
                        sum(df$Signal == "Buy"), sum(df$Signal == "Sell"))
    build_dashboard_chart(df, input$chart_type, input$technical_indicators, p,
                          input$annotate_mode, title, subtitle)
  }, height = function() 420 + 150 * (n_panels() - 1), res = 96)

  output$source_note <- renderText(paste("Data source:", raw_data()$source))

  # ---- Signals table & download ----
  output$signal_table <- renderTable({
    df <- analysed()
    ev <- df[df$Signal != "Hold",
             c("Date", "Signal", "Close", "MA_short", "MA_long", "RSI", "MACD", "MACD_signal")]
    validate(need(nrow(ev) > 0, "No Buy/Sell signals in this range for the chosen rule."))
    ev$Date <- format(ev$Date)
    names(ev) <- c("Date", "Signal", "Close", paste("Short", input$ma_type),
                   paste("Long", input$ma_type), "RSI", "MACD", "MACD signal")
    ev
  }, digits = 2, striped = TRUE, hover = TRUE)

  output$dl_signals <- downloadHandler(
    filename = function() sprintf("%s_%s_signals.csv", toupper(input$symbol), input$strategy),
    content  = function(file) utils::write.csv(analysed(), file, row.names = FALSE))

  # ---- Back-test ----
  output$equity_chart <- renderPlot({
    d <- bt()$data
    long <- rbind(data.frame(Date = d$Date, Equity = d$Strategy_equity, Series = "Strategy"),
                  data.frame(Date = d$Date, Equity = d$BuyHold_equity, Series = "Buy & Hold"))
    ggplot(long, aes(Date, Equity, colour = Series)) +
      geom_hline(yintercept = 1, colour = "grey70") +
      geom_line(linewidth = 0.9) +
      geom_point(data = d[d$Signal != "Hold", ], aes(Date, Strategy_equity),
                 inherit.aes = FALSE,
                 colour = ifelse(d$Signal[d$Signal != "Hold"] == "Buy", UP_COL, DN_COL),
                 size = 2.5) +
      scale_colour_manual(values = c("Strategy" = PRICE_COL, "Buy & Hold" = "grey45")) +
      scale_y_continuous(labels = function(v) dollar(v * 10000, 1)) +
      labs(title = "Growth of $10,000", x = NULL, y = NULL) + base_theme
  }, res = 96)
  output$bt_stats <- renderTable(bt()$stats, striped = TRUE)

  # ---- Portfolio overview ----
  portfolio_data <- eventReactive(list(input$load_portfolio, input$date_range,
                                       input$source), {
    tick <- toupper(input$portfolio)
    validate(need(length(tick) > 0, "Add at least one ticker to the portfolio."))
    out <- list()
    withProgress(message = "Loading portfolio", value = 0, {
      for (t in tick) {
        incProgress(1 / length(tick), detail = t)
        r <- tryCatch(fetch_stock_data(t, as.Date(input$date_range[1]) - 400,
                                       input$date_range[2],
                                       if (input$source == "csv") "auto" else input$source),
                      error = function(e) {
                        showNotification(paste(t, ":", conditionMessage(e)), type = "error")
                        NULL })
        if (!is.null(r)) out[[t]] <- r
      }
    })
    validate(need(length(out) > 0, "None of the portfolio tickers could be loaded."))
    out
  }, ignoreNULL = FALSE)

  portfolio_frame <- reactive({
    pd <- portfolio_data(); p <- params()
    rows <- lapply(names(pd), function(t) {
      df <- generate_signals(compute_indicators(pd[[t]]$data, p), input$strategy, p)
      df <- subset(df, Date >= input$date_range[1] & Date <= input$date_range[2])
      df$Ticker <- t; df$Norm <- df$Close / df$Close[1]; df$Source <- pd[[t]]$source
      df
    })
    do.call(rbind, rows)
  })

  output$portfolio_chart <- renderPlot({
    d <- portfolio_frame()
    # Equal-weight, buy-and-hold portfolio = average of normalised prices
    common <- Reduce(intersect, split(format(d$Date), d$Ticker))
    port <- aggregate(Norm ~ Date, data = d[format(d$Date) %in% common, ], FUN = mean)
    ggplot(d, aes(Date, Norm * 100, colour = Ticker)) +
      geom_line(linewidth = 0.6, alpha = 0.8) +
      geom_line(data = port, aes(Date, Norm * 100), colour = "black",
                linewidth = 1.3, inherit.aes = FALSE) +
      annotate("text", x = max(port$Date), y = tail(port$Norm, 1) * 100,
               label = "Portfolio", hjust = 1, vjust = -0.8, fontface = "bold") +
      geom_hline(yintercept = 100, colour = "grey70") +
      labs(title = "Normalised performance (start = 100)", x = NULL, y = NULL) +
      base_theme
  }, res = 96)

  output$portfolio_table <- renderTable({
    d <- portfolio_frame()
    do.call(rbind, lapply(split(d, d$Ticker), function(s) {
      r <- c(0, diff(s$Close) / head(s$Close, -1)); ls <- tail(s[s$Signal != "Hold", ], 1)
      data.frame(Ticker = s$Ticker[1], Weight = percent(1 / length(unique(d$Ticker))),
                 `Last close` = dollar(tail(s$Close, 1), 0.01),
                 Return = percent(tail(s$Norm, 1) - 1, 0.1),
                 `Ann. volatility` = percent(sd(r) * sqrt(252), 0.1),
                 `Max drawdown` = percent(min(s$Close / cummax(s$Close) - 1), 0.1),
                 `RSI` = round(tail(s$RSI, 1), 1),
                 `Current bias` = tail(s$Bias, 1),
                 `Last signal` = if (nrow(ls)) paste(ls$Signal, format(ls$Date)) else "-",
                 Source = s$Source[1], check.names = FALSE)
    }))
  }, striped = TRUE)

  # ---- Raw data table ----
  output$data_table <- renderTable({
    df <- tail(analysed(), 30)
    df$Date <- format(df$Date)
    df[rev(seq_len(nrow(df))), c("Date", "Open", "High", "Low", "Close", "Volume",
                                 "MA_short", "MA_long", "RSI", "MACD", "Bias", "Signal")]
  }, digits = 2, striped = TRUE)

  # ---- Explanation of the trading rules ----
  output$rules_help <- renderUI({
    p <- params()
    tagList(
      h4("Moving Average Crossover (assignment rule)"),
      p(sprintf("Short %s(%d) crosses ABOVE long %s(%d) -> Buy. Crosses BELOW -> Sell. Otherwise Hold.",
                p$ma_type, p$short_n, p$ma_type, p$long_n)),
      h4("RSI Overbought / Oversold"),
      p(sprintf("RSI(%d) rises back above %d (leaving oversold) -> Buy. Falls back below %d (leaving overbought) -> Sell.",
                p$rsi_n, p$rsi_os, p$rsi_ob)),
      h4("MACD Signal-Line Crossover"),
      p(sprintf("MACD(%d,%d) crosses above its %d-period signal line -> Buy; below -> Sell.",
                p$macd_fast, p$macd_slow, p$macd_sig)),
      h4("Combined majority vote"),
      p("MA trend (+1/-1), MACD momentum (+1/-1) and RSI extremes (+1 oversold / -1 overbought) are summed.",
        "Score >= 2 -> Buy, score <= -2 -> Sell, otherwise Hold."),
      h4("Annotations"),
      p("'Signal events' marks the bar on which each rule fires with a green BUY / red SELL label and price.",
        "'Every bar' writes the per-bar state (B / S / H) under each bar, as in the assignment template.",
        "Repeated signals in the same direction are suppressed so labels always alternate Buy -> Sell.")
    )
  })
}


# =============================================================================
# RUN THE APP
# =============================================================================
shinyApp(ui, server)
