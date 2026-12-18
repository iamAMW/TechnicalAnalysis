# Technical Analysis using R — Preliminary Stage
**BDA400 Assignment 2 | Azhar Mohyuddin**

**AI Assistance Declaration:** ChatGPT assisted with ideation, code and report drafting, and verification planning using the supplied assignment instructions. The code was executed in RStudio on macOS (R 4.6.2); the exported results were independently recomputed and matched.

## Run
1. Install R from https://cran.r-project.org/ and RStudio from https://posit.co/download/rstudio-desktop/.
2. Open RStudio; set the working directory to this Assignment2 folder (Session → Set Working Directory → Choose Directory).
3. Run in the console:
   ```r
   install.packages(c("quantmod", "TTR"), repos = "https://cloud.r-project.org")
   packageVersion("quantmod")
   packageVersion("TTR")
   source("display_analysis.R")
   ```
4. The script runs a deterministic statistics check before downloading 2025 daily data (internet required). It prints the tables and creates the `results` folder: one CSV per stock, the summary CSV, two PNG charts, and R session info.
5. The included results folder contains the actual run: 250 observations per stock, two charts, the combined summary and session information. The final Word report contains screenshots and verified results. Upload the completed report, three source files, README, and results folder to the `TechnicalAnalysis/Assignment2` repository folder.

## Design decisions
Example symbols: AAPL, MSFT and KO; chosen for the exercise, not as investment recommendations. The fixed study interval is January 1, 2025 to January 1, 2026 (end exclusive). All descriptive statistics use adjusted close in USD. SMA uses 20 trading observations, not calendar days. Mode is based on prices rounded to cents, lists ties, and says no repeated value if all prices are unique. Standard deviation is sample SD. Early SMA observations are NA. Data and prices may be revised by the provider. Historical price levels are not a measure of portfolio return.
