# BDA400 Assignment 2 - Azhar Mohyuddin
# AI Assistance Declaration: ChatGPT assisted with code drafting and layout.
# Prompts: assignment instructions supplied to ChatGPT. Source reviewed;
# local R execution and student verification are required.

# Run from the Assignment2 folder after installing quantmod and TTR.
if (!file.exists("stock_functions.R") || !file.exists("portfolio.txt"))
  stop("Set your working directory to the Assignment2 folder.")
source("stock_functions.R")
verify_statistics()

# Fixed historical study period; educational examples, not trading recommendations.
stocks <- load_stock_data("portfolio.txt", "2025-01-01", "2026-01-01")
analyses <- lapply(stocks, calculate_statistics, window = 20L)
summary <- do.call(rbind, lapply(names(analyses), function(symbol) {
  cbind(Symbol = symbol, analyses[[symbol]]$summary)
}))
rownames(summary) <- NULL

# Display selected rows of each stock data frame and all summary statistics.
display_tables <- function(analyses, summary) {
  for (symbol in names(analyses)) {
    d <- analyses[[symbol]]$data
    cat("\n", symbol, " - ", nrow(d), " trading-day observations\n", sep = "")
    print(head(d, 5), row.names = FALSE)
    cat("Latest five observations (including SMA):\n")
    print(tail(d, 5), row.names = FALSE)
  }
  cat("\nDescriptive statistics (adjusted close, USD)\n")
  print(summary, row.names = FALSE, digits = 6)
}

# Plot adjusted price and 20-observation SMA for each stock on separate axes.
plot_prices <- function(analyses) {
  old <- par(mfrow = c(length(analyses), 1), mar = c(4, 4.5, 2.5, 1))
  on.exit(par(old))
  for (symbol in names(analyses)) {
    d <- analyses[[symbol]]$data
    plot(d$Date, d$Adjusted, type = "l", col = "#264653", lwd = 1.5,
         ylim = range(c(d$Adjusted, d$SMA), na.rm = TRUE),
         xlab = "Date", ylab = "Adjusted price (USD)", main = symbol)
    grid()
    lines(d$Date, d$SMA, col = "#E76F51", lwd = 2)
    legend("topleft", legend = c("Adjusted close", "20-day SMA"),
           col = c("#264653", "#E76F51"), lty = 1, lwd = 2,
           bty = "n", cex = 0.8)
  }
}

# Compare descriptive price levels (not investment performance).
plot_summary <- function(summary) {
  vals <- rbind(summary$Mean_USD, summary$Median_USD)
  old <- par(mar = c(5, 4.5, 4, 1))
  on.exit(par(old))
  barplot(vals, beside = TRUE, names.arg = summary$Symbol,
          col = c("#264653", "#2A9D8F"), ylab = "Adjusted price (USD)",
          main = "Mean and median adjusted closing price",
          ylim = c(0, max(vals) * 1.25),
          legend.text = c("Mean", "Median"), args.legend = list(x = "topright", bty = "n"))
}

save_plot <- function(path, plot_function, height) {
  png(path, width = 1600, height = height, res = 160)
  on.exit(dev.off())
  plot_function()
}

display_tables(analyses, summary)
dir.create("results", showWarnings = FALSE)
write.csv(summary, "results/summary.csv", row.names = FALSE)
for (symbol in names(analyses)) {
  write.csv(analyses[[symbol]]$data,
            file.path("results", paste0(symbol, "_prices.csv")), row.names = FALSE)
}
save_plot("results/price_trends.png", function() plot_prices(analyses), 1800)
save_plot("results/summary_chart.png", function() plot_summary(summary), 900)

# Save environment details for reproducibility.
capture.output(sessionInfo(), file = "results/session_info.txt")
cat("\nOutputs saved in the results folder.\n")
if (interactive()) {
  plot_summary(summary)
  View(summary)
}
