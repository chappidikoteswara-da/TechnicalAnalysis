# Assignment 2 – Technical Analysis using R (Preliminary Stage)

BDA400 – Data Science Tools and Techniques

| File | Purpose |
|---|---|
| `portfolio.txt` | Stock symbols, one per line |
| `stock_functions.R` | `read_portfolio()`, `load_stock_data()`, `stat_mode()`, `calculate_statistics()`, `calculate_portfolio_statistics()` |
| `display_utils.R` | Table and chart display functions |
| `main.R` | Runs the full workflow |
| `data/` | Offline CSV copies of daily prices (use `DATA_SOURCE <- "csv"`) |
| `output/` | Saved charts and `portfolio_statistics.csv` |

## Run
1. In R: `install.packages(c("quantmod", "TTR"))`
2. Set the working directory to this folder.
3. `source("main.R")`
