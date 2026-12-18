# AI Assistance Declaration: ChatGPT (GPT-6.2, December 18, 2026) assisted
# with indicator code drafting, testing suggestions and documentation.
# See AI_Appendix.md for prompts and verification methods.

# Wilder RSI; first valid value uses exactly period price changes.
rsi <- function(data, period) {
  if (!is.numeric(data) || !is.null(dim(data)) || any(!is.finite(data)))
    stop("data must be a finite numeric vector")
  if (length(period) != 1L || !is.numeric(period) || !is.finite(period) ||
      period < 1 || period != floor(period)) stop("period must be a positive integer")
  n <- length(data)
  rsi_values <- rep(NA_real_, n)
  if (n <= period) return(rsi_values)  # No estimate without sufficient changes.
  diff_values <- diff(data)
  gains <- pmax(diff_values, 0)
  losses <- pmax(-diff_values, 0)
  avg_gain <- sum(gains[seq_len(period)]) / period
  avg_loss <- sum(losses[seq_len(period)]) / period
  rsi_from_averages <- function(gain, loss) {
    if (loss == 0 && gain == 0) return(50)
    if (loss == 0) return(100)
    100 - 100 / (1 + gain / loss)
  }
  rsi_values[period + 1L] <- rsi_from_averages(avg_gain, avg_loss)
  if (n > period + 1L) {
    for (i in (period + 2L):n) {
      avg_gain <- (avg_gain * (period - 1) + gains[i - 1L]) / period
      avg_loss <- (avg_loss * (period - 1) + losses[i - 1L]) / period
      rsi_values[i] <- rsi_from_averages(avg_gain, avg_loss)
    }
  }
  return(rsi_values)
}
