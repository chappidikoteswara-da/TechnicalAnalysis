# ------------------------------------------------------------------
# demo_indicators.R - Applies all indicators to a stock data frame
# (date, open, high, low, close, volume) and builds simple buy/sell
# signals with crossover()/crossunder().
#
# Usage:  Rscript demo_indicators.R                 (synthetic sample data)
#         Rscript demo_indicators.R AAPL.csv        (your own CSV with the
#                  columns date, open, high, low, close, volume)
# ------------------------------------------------------------------

for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
            "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")) source(f)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1) {
  stock <- read.csv(args[1], stringsAsFactors = FALSE)
  names(stock) <- tolower(names(stock))
  stock$date <- as.Date(stock$date)
  stock <- stock[order(stock$date), ]
} else {
  set.seed(7)
  n <- 150
  close <- round(100 + cumsum(rnorm(n, 0.1, 1.5)), 2)
  stock <- data.frame(date   = seq(as.Date("2026-01-02"), by = "day", length.out = n),
                      open   = round(close + rnorm(n, 0, 0.5), 2),
                      high   = round(close + abs(rnorm(n, 1, 0.5)), 2),
                      low    = round(close - abs(rnorm(n, 1, 0.5)), 2),
                      close  = close,
                      volume = round(runif(n, 1e5, 5e5)))
}

pad <- function(x, n) c(rep(NA, n - length(x)), x)   # align shorter SMA output
N <- nrow(stock)

stock$sma20   <- pad(sma(stock$close, 20), N)
stock$ema10   <- ema(stock$close, 10)
m             <- macd(stock$close, 12, 26, 9)
stock$macd    <- m$macd_line
stock$signal  <- m$signal_line
stock$hist    <- m$histogram
stock$rsi14   <- rsi(stock$close, 14)
s             <- stoch_rsi(stock$close, 14, 3, 3)
stock$stoch_k <- s$k_line
stock$stoch_d <- s$d_line

# Trading rules: BUY  when EMA10 crosses above SMA20 while RSI < 70 (not overbought);
#                SELL when EMA10 crosses below SMA20, or RSI falls back below 70.
up       <- crossover(stock$ema10, stock$sma20)
down     <- crossunder(stock$ema10, stock$sma20)
rsi_exit <- crossunder(stock$rsi14, rep(70, N))
stock$action <- ifelse(up & !is.na(stock$rsi14) & stock$rsi14 < 70, "BUY",
                ifelse(down | rsi_exit, "SELL", ""))

cat("Rows:", N, " Period:", format(min(stock$date)), "to", format(max(stock$date)), "\n")
cat("Volatility (stdev of close):", round(stdev(stock$close), 3), "\n")
lr <- linreg(stock$close, 20, 0)
cat("20-bar regression slope:", round(lr$slope, 4),
    if (lr$slope > 0) "(uptrend)\n" else "(downtrend)\n")

cat("\nLast 5 rows:\n")
print(tail(within(stock[, c("date", "close", "sma20", "ema10", "macd",
                                       "rsi14", "stoch_k", "action")], {
  sma20 <- round(sma20, 2); ema10 <- round(ema10, 2); macd <- round(macd, 3)
  rsi14 <- round(rsi14, 1); stoch_k <- round(stoch_k, 3) }), 5), row.names = FALSE)

cat("\nSignals generated:\n")
print(stock[stock$action != "", c("date", "close", "action")], row.names = FALSE)

# Filter example: rows in the last 60 days where RSI is oversold (< 30)
recent <- stock[stock$date >= max(stock$date) - 60, ]
cat("\nOversold days (RSI < 30) in the last 60 days:", sum(recent$rsi14 < 30, na.rm = TRUE), "\n")
