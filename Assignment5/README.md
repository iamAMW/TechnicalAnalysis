# Technical Analysis Using R — Development Stage

**BDA400 | Assignment 5 | Azhar Mohyuddin**

AI Assistance Declaration: ChatGPT assisted with code, verification design and report drafting. See [AI_Appendix.md](AI_Appendix.md) for prompts and the verification status.

## Run in RStudio

1. Download or clone the repository and open the Assignment5 folder.
2. Set the R working directory to Assignment5 (the folder containing run_assignment5.R). On a Mac, use Session > Set Working Directory > Choose Directory.
3. In the console:

```r
source("run_assignment5.R")
```

No R add-on packages or live data access are needed. The script sources all nine indicator files, runs deterministic unit tests, loads the three saved Assignment 2 price files, computes all indicators, demonstrates filters and example rules, and writes CSVs, a chart and session information in results/. For only the tests, run source("test_indicators.R").

## Indicator functions

| File | Function | Return value |
|---|---|---|
| sma.R | sma(data, period) | Compact vector of complete window means |
| ema.R | ema(data, period) | Full-length vector, first observation seeded |
| macd.R | macd(data, short_period, long_period, signal_period) | macd_line, signal_line, histogram |
| stdev.R | stdev(data) | Population standard deviation |
| linreg.R | linreg(regressionSource, regressionLength, regressionOffset) | slope, intercept, predicted_values |
| rsi.R | rsi(data, period) | Full-length Wilder RSI; initial NA |
| stoch_rsi.R | stoch_rsi(data, period, k_period, d_period) | k_line, d_line (compact vectors) |
| crossover.R | crossover(arr1, arr2) | Up / Down / None strings |
| crossunder.R | crossunder(arr1, arr2) | Logical vector |

Use source("load_indicators.R") before calling any indicator interactively.

## Design notes

- All functions use base/recommended R core facilities, not quantmod, TTR or another technical-analysis library.
- The data folder contains saved historical OHLCV and adjusted closes from Assignment 2 (Yahoo Finance), including original SMA results for reconciliation. Each symbol contains 250 observations from 2025-01-02 through 2025-12-31.
- Daily adjusted close is the main analysis source; date filters, weekly/monthly OHLCV aggregation and alternate price columns are supported. Example: load_stock("AAPL", "2025-10-01", "2025-12-31", "weekly", "Close").
- SMA and StochRSI return compact series per the specified template; the runner pads them with NA to align with trading dates.
- Regression uses the course's inclusive start/end formula, which selects 21 observations for length 20 and offset 0 once enough observations exist.
- RSI initializes the first estimate from the initial period of changes, avoiding a duplicate update; rising/flat/falling edge cases return 100/50/0.
- StochRSI follows the course's full-series min/max rather than a rolling normalization; it excludes leading missing values and uses 0.5 for a constant RSI. This has look-ahead risk and is excluded from the example trading rules.
- The crossover returns the pseudocode strings; crossunder uses the stated logical return type, FALSE at the first row. Neither signals across missing values.
- Example screen: adjusted price above SMA20 with RSI14 below 70. Example Buy flag: confirmed MACD upward cross and screen; Sell flag: MACD crossunder or RSI above 70 (after indicator warm-up); otherwise Hold. These are descriptive educational flags, not trades, positions, returns or recommendations.

## Evidence

The independent Python reference calculation in evidence/ produced 31 passing checks, including all 693 available SMA values from the previous R run. The reference CSVs and chart are labeled as independently computed results; these are not new R execution outputs. Run the R script to verify the actual implementation and produce the corresponding R results. No R executable was available in the preparation environment.

The PDF gives the repository location, indicator explanations, selected results and methodology.
