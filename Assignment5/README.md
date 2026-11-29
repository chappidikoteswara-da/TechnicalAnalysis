# BDA400 Assignment 5 – Technical Analysis using R (Development Phase)

Technical indicators written in **base R only** (no packages), one script per indicator, following the assignment templates and naming conventions.

| File | Function | What it returns |
|---|---|---|
| `sma.R` | `sma(data, period)` | Vector of length `length(data) - period + 1` |
| `ema.R` | `ema(data, period)` | Vector the same length as `data` |
| `macd.R` | `macd(data, short_period, long_period, signal_period)` | List: `macd_line`, `signal_line`, `histogram` |
| `stdev.R` | `stdev(data)` | Single number (population standard deviation) |
| `linreg.R` | `linreg(regressionSource, regressionLength, regressionOffset)` | List: `slope`, `intercept`, `predicted_values` |
| `rsi.R` | `rsi(data, period)` | Vector the same length as `data` (first `period` values NA) |
| `stoch_rsi.R` | `stoch_rsi(data, period, k_period, d_period)` | List: `k_line`, `d_line` (same length as `data`) |
| `crossover.R` | `crossover(arr1, arr2)` | Logical vector, TRUE where `arr1` crosses above `arr2` |
| `crossunder.R` | `crossunder(arr1, arr2)` | Logical vector, TRUE where `arr1` crosses below `arr2` |

`macd.R` loads `ema.R`, and `stoch_rsi.R` loads `rsi.R` and `sma.R`, automatically if those functions are not already defined.

## How to run

Requires R 4.x. Open a terminal in this folder (or `setwd()` to it in RStudio).

```r
# Run every assignment example plus 30 correctness checks
Rscript test_indicators.R

# Apply all indicators to a stock data frame and generate buy/sell signals
Rscript demo_indicators.R              # synthetic sample data
Rscript demo_indicators.R AAPL.csv     # your CSV: date, open, high, low, close, volume
```

Or interactively:

```r
source("sma.R"); source("ema.R"); source("macd.R")
sma(c(10, 12, 15, 20, 18, 22, 25, 24, 21), period = 3)
macd(c(100, 105, 110, 115, 120, 125, 130), 3, 5, 2)
```

## Testing

`test_indicators.R` checks each function against an independent calculation: `stats::filter()` for SMA/EMA, `sd()` for standard deviation, `lm()` for linear regression, a hand calculation for RSI, plus edge cases (too little data, mismatched lengths, invalid arguments). Current result: **30 checks passed, 0 failed**.
