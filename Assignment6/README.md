# BDA400 – Assignment 6: Technical Analysis using R (Visualization Phase)

| | |
|---|---|
| **Student name** | Koteswara Chappidi |
| **Course** | BDA400 – Data Science Tools and Techniques |
| **Assignment** | Assignment 6 – Technical Analysis using R, Visualization Phase (15%) |
| **Repository** | https://github.com/chappidikoteswara-da/TechnicalAnalysis/tree/main/Assignment6 |

---

## Project description

An interactive **portfolio technical-analysis dashboard** built with **R Shiny**. The app pulls historical stock prices from Yahoo Finance with `quantmod` and plots them with `ggplot2` as a **candlestick, line, area or OHLC-bar** chart. You choose the date range and the time frame (**Daily / Weekly / Monthly**).

Technical indicators are drawn as layers on the price chart, and **each one can be switched on or off**: Moving Averages (SMA/EMA), Bollinger Bands, Volume, RSI and MACD. A configurable **trading strategy** produces **Buy / Sell / Hold** signals, which are **annotated on the chart's bars**. The strategy is then back-tested against buy-and-hold. A separate tab gives an equal-weighted portfolio overview.

![Dashboard](screenshots/dashboard.png)

> Screenshots were taken with the built-in *Offline demo* data source (simulated prices). With an internet connection the app uses live Yahoo Finance data.

---

## How to run

```r
# 1. Install R (>= 4.1) and, optionally, RStudio
# 2. Clone this repository, then in R:
shiny::runApp("TechnicalAnalysis/Assignment6")
# or open app.R in RStudio and click "Run App"
```

The script installs any missing packages on first run (`shiny`, `ggplot2`, `quantmod`, `TTR`, `patchwork`, `scales`, `bslib`).

Optional fall-back data sources need free API keys, set before launching:

```r
Sys.setenv(TIINGO_API_KEY = "your-key")          # https://www.tiingo.com
Sys.setenv(ALPHAVANTAGE_API_KEY = "your-key")    # https://www.alphavantage.co
```

---

## How the code maps to the assignment

`app.R` is split into commented sections that follow the assignment steps:

| Assignment step | Section in `app.R` | What was implemented |
|---|---|---|
| **Step 1 – Data Collection & Setup** | `STEP 1` | Yahoo Finance as the main source via `getSymbols()`. Packages are installed and loaded automatically. Fall-back chain: Yahoo → Tiingo → Alpha Vantage → offline demo, plus CSV upload. Error handling uses `tryCatch` and shows user notifications. Missing data is handled (NA closes dropped, OHLC forward-filled, duplicate dates removed, High/Low consistency fixed). Ticker and date inputs are validated, with optional split/dividend adjustment. |
| **Step 2 – Visualizing Stock Data** | `STEP 5 – UI`, `build_price_panel()` | Shiny `fluidPage` skeleton. Widgets: `dateRangeInput`, time-frame `selectInput` (daily data aggregated with `to.weekly()`/`to.monthly()`), ticker picker, source picker and chart-type selector. Chart types: **Candlestick, Line, Area, OHLC**. KPI cards give a quick summary. |
| **Step 3 – Overlay Technical Indicators** | `compute_indicators()`, `build_*_panel()` | Short/long MA (SMA or EMA) and Bollinger Bands are overlaid on the price. Volume, RSI (with overbought/oversold bands) and MACD (line, signal and histogram) are stacked underneath on a shared date axis with `patchwork`. **Each indicator is toggled on/off** with `checkboxGroupInput("technical_indicators")`. All periods are adjustable with sliders. |
| **Step 4 – Trading Rules & Annotations** | `generate_signals()`, `backtest()` | Four rules: **MA crossover** (the assignment's rule), **RSI overbought/oversold**, **MACD signal-line crossover**, and a **combined majority vote**. All thresholds and periods can be customised. Signals are annotated on the bars as green ▲ BUY / red ▼ SELL labels with the price, or as B/S/H letters on every bar (the assignment template's style). A signals table, CSV download and back-test (equity curve, return, Sharpe, max drawdown, win rate, transaction costs) are included. |

### Trading rules

* **MA crossover:** the short MA crossing **above** the long MA gives a **Buy**. Crossing **below** gives a **Sell**. Otherwise the signal is **Hold**.
* **RSI:** RSI rising back above the *oversold* level (default 30) gives a **Buy**. RSI falling back below the *overbought* level (default 70) gives a **Sell**.
* **MACD:** the MACD line crossing above its signal line gives a **Buy**. Crossing below gives a **Sell**.
* **Combined:** MA trend (+1/−1), MACD momentum (+1/−1) and RSI extremes (+1/−1/0) are added up. A score ≥ 2 gives a **Buy**, and a score ≤ −2 gives a **Sell**.

Indicators are calculated on extra history downloaded *before* the chosen start date, so they are already valid on the first visible bar. Signals always alternate (Buy → Sell → Buy), and back-test trades fill on the *next* bar, so there is no look-ahead bias.

---

## Screenshots

| Back-test | Portfolio overview |
|---|---|
| ![](screenshots/backtest.png) | ![](screenshots/portfolio.png) |

![Signals table](screenshots/signals.png)

---

## Repository contents

```
Assignment6/
  app.R          # complete Shiny dashboard (all assignment steps)
  README.md      # this cover page
  screenshots/   # images of the running app
```

_For educational purposes only – not investment advice._
