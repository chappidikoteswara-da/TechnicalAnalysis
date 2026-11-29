# ------------------------------------------------------------------
# test_indicators.R - Runs the assignment examples and checks every
# indicator against an independent calculation.
# Run from this folder:   Rscript test_indicators.R
# ------------------------------------------------------------------

files <- c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
           "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")
for (f in files) source(f)

passed <- 0; failed <- 0
check <- function(name, ok) {
  if (isTRUE(ok)) { passed <<- passed + 1; cat(sprintf("  [PASS] %s\n", name)) }
  else            { failed <<- failed + 1; cat(sprintf("  [FAIL] %s\n", name)) }
}
near <- function(a, b, tol = 1e-8) isTRUE(all.equal(a, b, tolerance = tol))
throws <- function(expr) inherits(try(expr, silent = TRUE), "try-error")

data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

cat("\n== SMA ==\n")
sma_result <- sma(data, period = 3); print(sma_result)
check("matches stats::filter rolling mean",
      near(sma_result, as.numeric(stats::filter(data, rep(1/3, 3), sides = 1))[3:9]))
check("period = length gives the overall mean", near(sma(data, 9), mean(data)))
check("error when data shorter than period", throws(sma(1:2, 3)))

cat("\n== EMA ==\n")
ema_result <- ema(data, period = 3); print(ema_result)
ref <- as.numeric(stats::filter(0.5 * data[-1], 0.5, method = "recursive", init = data[1]))
check("matches recursive filter (alpha = 2/(3+1))", near(ema_result, c(data[1], ref)))
check("first value equals first data point", ema_result[1] == data[1])

cat("\n== MACD ==\n")
mdata <- c(100, 105, 110, 115, 120, 125, 130)
macd_result <- macd(mdata, short_period = 3, long_period = 5, signal_period = 2); print(macd_result)
check("macd_line = EMA(3) - EMA(5)", near(macd_result$macd_line, ema(mdata, 3) - ema(mdata, 5)))
check("histogram = macd_line - signal_line",
      near(macd_result$histogram, macd_result$macd_line - macd_result$signal_line))
check("rising prices give positive MACD", all(macd_result$macd_line[-1] > 0))

cat("\n== Standard deviation ==\n")
stdev_result <- stdev(data); print(stdev_result)
n <- length(data)
check("equals population sd: sd() * sqrt((n-1)/n)", near(stdev_result, sd(data) * sqrt((n - 1) / n)))
check("constant series gives 0", stdev(rep(5, 4)) == 0)

cat("\n== Linear regression ==\n")
lr <- linreg(data, regressionLength = 5, regressionOffset = 0); print(lr)
fit <- lm(y ~ x, data.frame(x = 1:5, y = tail(data, 5)))
check("slope matches lm()", near(lr$slope, unname(coef(fit)[2])))
check("intercept matches lm()", near(lr$intercept, unname(coef(fit)[1])))
check("predicted values match lm()", near(lr$predicted_values, unname(fitted(fit))))
lr2 <- linreg(data, 5, 2)
fit2 <- lm(y ~ x, data.frame(x = 1:5, y = data[3:7]))
check("offset 2 uses data[3:7]", near(lr2$slope, unname(coef(fit2)[2])))
check("perfect line recovered exactly", near(linreg(2 * (1:10) + 3, 10, 0)$slope, 2))
check("error when length > data", throws(linreg(data, 20, 0)))
check("error when offset >= length", throws(linreg(data, 5, 5)))

cat("\n== RSI ==\n")
rdata <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
rsi_result <- rsi(rdata, period = 5); print(round(rsi_result, 4))
# Independent hand calculation of the first RSI value
d <- diff(rdata)[1:5]; g <- mean(pmax(d, 0)); l <- mean(pmax(-d, 0))
check("first RSI value (index 6) matches hand calculation", near(rsi_result[6], 100 - 100 / (1 + g / l)))
check("first 'period' values are NA", all(is.na(rsi_result[1:5])))
check("all values within 0-100", all(rsi_result[6:10] >= 0 & rsi_result[6:10] <= 100))
check("only rising prices give RSI 100", all(tail(rsi(1:20, 5), 15) == 100))

cat("\n== Stochastic RSI ==\n")
st <- suppressWarnings(stoch_rsi(rdata, period = 14, k_period = 3, d_period = 3))
print(st)
check("too little data returns all NA (no crash)", all(is.na(st$k_line)) && all(is.na(st$d_line)))
set.seed(42)
prices <- 100 + cumsum(rnorm(120))
st2 <- stoch_rsi(prices, period = 14, k_period = 3, d_period = 3)
cat("  last 5 %K:", round(tail(st2$k_line, 5), 4), "\n")
cat("  last 5 %D:", round(tail(st2$d_line, 5), 4), "\n")
k_ok <- st2$k_line[!is.na(st2$k_line)]
check("%K stays within 0-1", all(k_ok >= 0 & k_ok <= 1))
check("output aligned to data length", length(st2$k_line) == length(prices))
i <- 60; r <- rsi(prices, 14); s <- function(j) { w <- r[(j - 13):j]; (r[j] - min(w)) / (max(w) - min(w)) }
check("%K at one point = mean of the last 3 raw StochRSI values",
      near(st2$k_line[i], mean(c(s(i - 2), s(i - 1), s(i)))))
check("%D = 3-period average of %K", near(st2$d_line[i], mean(st2$k_line[(i - 2):i])))

cat("\n== Crossover / Crossunder ==\n")
arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
crossover_signals <- crossover(arr1, arr2); print(crossover_signals)
crossunder_signals <- crossunder(arr1, arr2); print(crossunder_signals)
check("crossover detected only at index 4", identical(which(crossover_signals), 4L))
check("no crossunder in this example", !any(crossunder_signals))
check("crossunder(arr2, arr1) mirrors crossover", identical(crossunder(arr2, arr1), crossover_signals))
check("error on different lengths", throws(crossover(1:3, 1:4)) && throws(crossunder(1:3, 1:4)))

cat(sprintf("\n%d checks passed, %d failed\n", passed, failed))
