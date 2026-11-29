# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# File   : main.R
# Purpose: Runs the whole preliminary-stage workflow:
#          read portfolio -> import data -> compute statistics -> display.
# How to run: open the 'Assignment2' folder as the working directory in
#             RStudio (Session > Set Working Directory) and click "Source".
# =============================================================================

source("stock_functions.R")
source("display_utils.R")

# ---- 1. Configuration --------------------------------------------------------
PORTFOLIO_FILE <- "portfolio.txt"
START_DATE     <- as.Date("2025-01-01")
END_DATE       <- Sys.Date()
DATA_SOURCE    <- "yahoo"   # use "csv" to read the offline copies in ./data

# ---- 2. Import data (one data frame per symbol) ------------------------------
stocks <- load_stock_data(PORTFOLIO_FILE, from = START_DATE, to = END_DATE,
                          src = DATA_SOURCE, csv_dir = "data")
ls(pattern = "_df$")          # AAPL_df, MSFT_df, ... are now in the workspace

# ---- 3. Compute statistics ---------------------------------------------------
portfolio_stats <- calculate_portfolio_statistics(stocks, ma_window = c(20, 50, 200))
stats_table     <- portfolio_stats$table

# ---- 4. Display the data frames ---------------------------------------------
for (sym in names(stocks)) {
  display_quote_summary(stocks[[sym]], sym)
  display_stock_data(stocks[[sym]], sym, n = 5)
  display_moving_averages(portfolio_stats$by_stock[[sym]], sym, n = 5)
}
display_statistics(stats_table)
if (interactive()) View(stats_table)   # opens the statistics table in RStudio's data viewer

# ---- 5. Charts ---------------------------------------------------------------
# Shown in the RStudio Plots pane and saved as PNG files in ./output
plot_portfolio_performance(stocks)
save_plot("portfolio_performance.png", plot_portfolio_performance(stocks))
save_plot("statistics_bars.png",       plot_statistics_bars(stats_table))
save_plot("return_distributions.png",  plot_return_distributions(portfolio_stats$by_stock))

for (sym in names(stocks)) {
  st <- portfolio_stats$by_stock[[sym]]
  save_plot(paste0(sym, "_candlestick.png"), plot_candlestick(stocks[[sym]], sym))
  save_plot(paste0(sym, "_price_ma.png"),    plot_price_with_ma(st, sym))
  save_plot(paste0(sym, "_histogram.png"),   plot_price_histogram(stocks[[sym]], st, sym))
}

# Save the statistics table for later stages of the project
write.csv(stats_table, file.path("output", "portfolio_statistics.csv"), row.names = FALSE)
cat("\nDone. Charts and statistics saved in the 'output' folder.\n")
