# Portfolio Technical Analysis Dashboard

**BDA400 | Assignment 6 — Visualization Stage | Azhar Mohyuddin**

AI Assistance Declaration: ChatGPT (GPT-6.2, December 18, 2026) assisted with code drafting, testing strategies, documentation and independent reference calculations. The assignment PDF and existing Assignment 2/5 project were used as prompt context.

## Launch in RStudio

1. Download or clone this repository. Set your working directory to its `Assignment6` folder, which contains `app.R` and `data/`.
2. Install packages, if necessary:

```r
source("install_packages.R")
```

3. Run the app:

```r
shiny::runApp(".")
```

Alternatively, open app.R and click **Run App**. To stop, close the Shiny window or press Stop in the RStudio console.

4. Choose the symbol, date range, time frame and chart type. The default settings request Yahoo Finance and fall back to the saved 2025 snapshot if the live request fails. To reproduce the reference examples without internet, explicitly choose **Saved 2025 snapshot (offline)** and the date range 2025-01-01 to 2025-12-31.

5. In a fresh R session, after stopping the app, run `source("test_dashboard.R")` to check the indicator calculations, all chart types, all overlay combinations tested, and reactive filtering. The tests are local/offline; they do not validate Yahoo's current availability.

## Features and rubric map

| Rubric | Implementation |
|---|---|
| Data collection and setup (20) | Yahoo Finance through quantmod; install script; historical date selection; fallback to saved data; CSV import for arbitrary historical data; data validation and visible source status |
| Visualizing stock data (30) | Shiny UI/server; AAPL/MSFT/KO selector; date, frequency and price-basis controls; candlestick, line and area modes; responsive UI; PNG and CSV exports |
| Overlay indicators (25) | Independent toggles for moving averages, RSI and MACD; price-overlay SMA lines; RSI and MACD aligned in the same time-axis figure with their own scales |
| Trading rules and annotations (25) | Three selectable rules (SMA, MACD, RSI crossover); configurable SMA periods, RSI period and thresholds; Buy/Sell markers, optional Hold points, counts and detailed table |

## Data and indicator choices

- The saved 2025 data are historical OHLCV/adjusted close snapshots from Assignment 2, originally sourced from Yahoo Finance. Each stock has 250 observations. Live data can differ due to provider revisions or additional prior history.
- Imported CSV files require Date (YYYY-MM-DD), Open, High, Low, Close, Volume; Adjusted is optional. Invalid/incomplete rows are rejected or removed, duplicates are resolved to the last observation, and rows are sorted.
- In adjusted mode, daily OHLC are multiplied by Adjusted/Close **before** weekly/monthly aggregation; volume remains actual share volume. If the uploaded CSV has no adjusted column, Close is used, with a visible status note.
- Weekly bars are Monday-based and monthly bars calendar-based; first open, maximum high, minimum low, last close, sum volume. Aggregates are dated at their final available trading observation. A date boundary can intersect a partial period.
- Indicator implementations retain the Assignment 5 SMA, EMA, MACD and Wilder RSI calculations. SMA starts only at a complete window; RSI begins after the initial period of changes. EMA starts at the first observation. Additional history is requested to reduce warm-up effects for the live source.
- The MA rule labels only actual transitions across the other average, not every bar above or below. MACD uses the 12/26/9 EMA combination and suppresses initial seed effects. RSI uses recovery above the lower threshold and exit below the upper threshold. Unready bars are labeled Hold, not a trading recommendation.
- SMA lines are overlaid directly on price; RSI and MACD use aligned separate-scale panels within the same plot. This prevents mixing a bounded oscillator with currency values. All indicator visibility controls are independent.
- The example labels are educational events at bar close. No investor decisions, trade execution, transaction costs, position tracking or performance backtest are implied.

## Reference examples

| Symbol | Dates | Frame | Chart | Price | SMA periods | Overlays |
|---|---|---|---|---|---|---|
| AAPL | 2025-01-01 – 2025-12-31 | Daily | Candlestick | Adjusted | 20, 50 | MA, RSI, MACD |
| MSFT | same | Weekly | Line | Raw close | 5, 12 | MA, RSI, MACD |
| KO | same | Monthly | Area | Adjusted | 2, 4 | Off |

Set the strategy to SMA crossover and RSI to 14, thresholds 30/70. For KO monthly, 14-period RSI has insufficient history, so it is not displayed in the reference example.

## Verification

The independently executed Python reference script in evidence/ completed 36 checks, including reconciliation of 693 complete SMA values with the prior R-generated Assignment 2 results. It also generated genuine historical charts and CSVs with the three rules. These are *reference outputs*, not screenshots or execution logs from RShiny. The preparation environment did not have R or Shiny installed, so the actual R/Shiny runtime, online Yahoo request and browser-level UI are not yet verified. test_dashboard.R is provided for those local/offline checks. Evidence_Reference_Report.pdf summarizes the results.

## Repository location

https://github.com/iamAMW/TechnicalAnalysis/tree/main/Assignment6
