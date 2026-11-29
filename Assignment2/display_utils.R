# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# File   : display_utils.R
# Purpose: Custom functions to display the imported stock data and the
#          calculated statistics as tables and charts. The layouts follow the
#          way finance sites such as Yahoo Finance present market data:
#          a quote summary panel, a historical-prices table, candlestick
#          charts with moving averages and volume, and comparison charts.
# =============================================================================

fmt_num <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ",")
fmt_vol <- function(x) formatC(round(x), format = "d", big.mark = ",")

# -----------------------------------------------------------------------------
# display_stock_data()
# Prints the structure, first rows and last rows of one stock's data frame
# (similar to the "Historical Data" tab on Yahoo Finance).
# -----------------------------------------------------------------------------
display_stock_data <- function(df, symbol, n = 5) {
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat(" ", symbol, " - Historical Prices (", format(min(df$Date)), " to ",
      format(max(df$Date)), ", ", nrow(df), " trading days)\n", sep = "")
  cat(strrep("=", 70), "\n", sep = "")
  cat("\nStructure:\n"); str(df)
  cat("\nFirst", n, "rows:\n"); print(head(df, n), row.names = FALSE)
  cat("\nLast", n, "rows:\n");  print(tail(df, n), row.names = FALSE)
  invisible(df)
}

# -----------------------------------------------------------------------------
# display_quote_summary()
# Prints a Yahoo-Finance-style "Summary" panel for one stock using its most
# recent trading day.
# -----------------------------------------------------------------------------
display_quote_summary <- function(df, symbol) {
  last <- tail(df, 1); prev <- df[nrow(df) - 1, ]
  chg  <- last$Close - prev$Close
  pct  <- chg / prev$Close * 100
  yr   <- df[df$Date > max(df$Date) - 365, ]

  cat("\n", symbol, "   ", fmt_num(last$Close), "  ",
      sprintf("%+.2f (%+.2f%%)", chg, pct),
      "   At close: ", format(last$Date, "%B %d, %Y"), "\n", sep = "")
  cat(strrep("-", 62), "\n", sep = "")
  rows <- list(
    c("Previous Close", fmt_num(prev$Close),
      "Day's Range", paste(fmt_num(last$Low), "-", fmt_num(last$High))),
    c("Open", fmt_num(last$Open),
      "52 Week Range", paste(fmt_num(min(yr$Low)), "-", fmt_num(max(yr$High)))),
    c("Volume", fmt_vol(last$Volume),
      "Avg. Volume (3M)", fmt_vol(mean(tail(df$Volume, 63))))
  )
  for (r in rows) cat(sprintf("%-16s %14s   %-17s %20s\n", r[1], r[2], r[3], r[4]))
  invisible(NULL)
}

# -----------------------------------------------------------------------------
# display_statistics()
# Prints the portfolio statistics table in a readable, rounded format.
# -----------------------------------------------------------------------------
display_statistics <- function(stats_table) {
  out <- stats_table
  num <- sapply(out, is.numeric)
  out[num] <- lapply(out[num], round, 2)
  out$Avg_Volume <- fmt_vol(stats_table$Avg_Volume)

  cat("\n", strrep("=", 70), "\n", sep = "")
  cat(" Portfolio Statistics - Closing Price (USD)\n")
  cat(strrep("=", 70), "\n", sep = "")
  cat("\nCentral tendency and spread:\n")
  print(out[, c("Symbol", "Trading_Days", "Mean", "Median", "Mode",
                "Std_Dev", "Min", "Max")], row.names = FALSE)
  cat("\nMoving averages (latest value) vs. last close:\n")
  ma_cols <- grep("^SMA_", names(out), value = TRUE)
  print(out[, c("Symbol", "Last_Close", ma_cols)], row.names = FALSE)
  cat("\nVolume and daily returns:\n")
  print(out[, c("Symbol", "Avg_Volume", "Mean_Return_pct", "SD_Return_pct")],
        row.names = FALSE)
  invisible(out)
}

# -----------------------------------------------------------------------------
# display_moving_averages()
# Shows the last n rows of the moving-average table for one stock.
# -----------------------------------------------------------------------------
display_moving_averages <- function(stats, symbol, n = 10) {
  cat("\n", symbol, " - Close and moving averages (last ", n, " days)\n", sep = "")
  ma <- tail(stats$moving_averages, n)
  ma[-1] <- lapply(ma[-1], round, 2)
  print(ma, row.names = FALSE)
  invisible(ma)
}

# =============================== CHARTS ======================================

# Candlestick chart with volume and 20/50-day SMAs (quantmod::chartSeries)
plot_candlestick <- function(df, symbol, last_n = 130) {
  x <- xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = df$Date)
  x <- tail(x, last_n)
  chartSeries(x, name = paste(symbol, "- Daily candlestick (last", last_n, "days)"),
              theme = chartTheme("white", up.col = "#1a9850", dn.col = "#d73027"),
              TA = "addVo();addSMA(n=20,col='#1f77b4');addSMA(n=50,col='#ff7f0e')")
}

# Closing price with SMA 20 / 50 / 200 and a 1-SD band around the mean
plot_price_with_ma <- function(stats, symbol) {
  ma <- stats$moving_averages; s <- stats$summary
  plot(ma$Date, ma$Close, type = "l", lwd = 1.4, col = "grey25",
       main = paste(symbol, "- Close price with moving averages"),
       xlab = "Date", ylab = "Price (USD)")
  abline(h = s$Mean, lty = 2, col = "#7b3294")
  abline(h = s$Mean + c(-1, 1) * s$Std_Dev, lty = 3, col = "#c2a5cf")
  cols <- c(SMA_20 = "#1f77b4", SMA_50 = "#ff7f0e", SMA_200 = "#2ca02c")
  for (nm in intersect(names(cols), names(ma))) lines(ma$Date, ma[[nm]], col = cols[nm], lwd = 1.6)
  legend("topleft", bty = "n", cex = 0.8,
         legend = c("Close", "SMA 20", "SMA 50", "SMA 200", "Mean", "Mean +/- 1 SD"),
         col = c("grey25", cols, "#7b3294", "#c2a5cf"),
         lty = c(1, 1, 1, 1, 2, 3), lwd = c(1.4, 1.6, 1.6, 1.6, 1, 1))
}

# All stocks rebased to 100 at the start date (relative performance)
plot_portfolio_performance <- function(stock_list) {
  rebased <- lapply(stock_list, function(d) data.frame(Date = d$Date, V = d$Close / d$Close[1] * 100))
  rng <- range(unlist(lapply(rebased, `[[`, "V")))
  pal <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2", "#17becf")
  plot(rebased[[1]]$Date, rebased[[1]]$V, type = "n", ylim = rng,
       main = "Portfolio - relative performance (start = 100)",
       xlab = "Date", ylab = "Index (start = 100)")
  abline(h = 100, col = "grey70", lty = 2)
  for (i in seq_along(rebased)) lines(rebased[[i]]$Date, rebased[[i]]$V, col = pal[i], lwd = 1.6)
  legend("topleft", legend = names(rebased), col = pal[seq_along(rebased)], lwd = 2, bty = "n", cex = 0.85)
}

# Mean, median and mode side by side, with SD shown as an error bar on the mean
plot_statistics_bars <- function(stats_table) {
  m <- t(as.matrix(stats_table[, c("Mean", "Median", "Mode")]))
  colnames(m) <- stats_table$Symbol
  bp <- barplot(m, beside = TRUE, col = c("#4575b4", "#91bfdb", "#fc8d59"),
                ylim = c(0, max(m + rbind(stats_table$Std_Dev, 0, 0)) * 1.1),
                main = "Mean, median and mode of closing price (error bar = mean +/- 1 SD)",
                ylab = "Price (USD)", legend.text = rownames(m),
                args.legend = list(x = "topleft", bty = "n", cex = 0.85))
  arrows(bp[1, ], stats_table$Mean - stats_table$Std_Dev,
         bp[1, ], stats_table$Mean + stats_table$Std_Dev,
         angle = 90, code = 3, length = 0.04)
}

# Distribution of daily returns for each stock
plot_return_distributions <- function(stats_by_stock) {
  rets <- lapply(stats_by_stock, function(s) na.omit(s$daily_returns$Return_pct))
  boxplot(rets, col = "#d1e5f0", border = "#2166ac", outline = TRUE, cex = 0.5,
          main = "Distribution of daily returns", ylab = "Daily return (%)")
  abline(h = 0, col = "grey50", lty = 2)
}

# Histogram of one stock's closing prices with mean / median / mode markers
plot_price_histogram <- function(df, stats, symbol) {
  s <- stats$summary
  hist(df$Close, breaks = 30, col = "#deebf7", border = "white",
       main = paste(symbol, "- Distribution of closing prices"), xlab = "Close (USD)")
  abline(v = c(s$Mean, s$Median, s$Mode), col = c("#d73027", "#1a9850", "#7b3294"), lwd = 2, lty = c(1, 2, 3))
  legend("topright", bty = "n", cex = 0.8, lwd = 2, lty = 1:3,
         col = c("#d73027", "#1a9850", "#7b3294"),
         legend = c(paste("Mean", fmt_num(s$Mean)), paste("Median", fmt_num(s$Median)),
                    paste("Mode", fmt_num(s$Mode))))
}

# Saves one chart to a PNG file in out_dir (and still works interactively)
save_plot <- function(file, expr, out_dir = "output", width = 1100, height = 650) {
  dir.create(out_dir, showWarnings = FALSE)
  png(file.path(out_dir, file), width = width, height = height, res = 110)
  on.exit(dev.off())
  eval.parent(substitute(expr))
}
