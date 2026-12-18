# AI Assistance Declaration: ChatGPT (GPT-6.2, December 18, 2026) assisted
# with indicator code drafting, testing suggestions and documentation.
# See AI_Appendix.md for prompts and verification methods.

# Course pseudocode uses full-series RSI min/max, then SMA(K) and SMA(D).
# This version is descriptive (uses the full interval); never a causal trading input.
stoch_rsi <- function(data, period, k_period, d_period) {
  periods <- c(period, k_period, d_period)
  if (length(period) != 1L || length(k_period) != 1L || length(d_period) != 1L ||
      !is.numeric(periods) || any(!is.finite(periods)) ||
      any(periods < 1 | periods != floor(periods))) stop("Periods must be positive integers")
  rsi_values <- rsi(data, period)
  k_values <- rep(NA_real_, length(rsi_values))
  valid <- is.finite(rsi_values)
  if (any(valid)) {
    min_rsi <- min(rsi_values[valid])
    max_rsi <- max(rsi_values[valid])
    if (max_rsi == min_rsi) {
      k_values[valid] <- 0.5  # Neutral when RSI has no range.
    } else {
      k_values[valid] <- (rsi_values[valid] - min_rsi) / (max_rsi - min_rsi)
    }
  }
  k_line <- if (length(k_values) >= k_period) sma(k_values, k_period) else numeric(0)
  d_line <- if (length(k_line) >= d_period) sma(k_line, d_period) else numeric(0)
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
