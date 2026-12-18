# AI Assistance Declaration: ChatGPT (GPT-6.2, December 18, 2026) assisted
# with indicator code drafting, testing suggestions and documentation.
# See AI_Appendix.md for prompts and verification methods.

# SMA returns one value per complete window (length n - period + 1).
sma <- function(data, period) {
  if (!is.numeric(data) || !is.null(dim(data))) stop("data must be a numeric vector")
  if (length(period) != 1L || !is.numeric(period) || !is.finite(period) ||
      period < 1 || period != floor(period)) stop("period must be a positive integer")
  if (length(data) < period) stop("Data length should be greater than or equal to the period")
  if (any(is.infinite(data))) stop("data cannot contain infinite values")
  sma_values <- numeric(length(data) - period + 1L)
  for (i in seq_along(sma_values)) {
    window <- data[i:(i + period - 1L)]
    sma_values[i] <- sum(window) / period  # NA propagates, preserving warm-up.
  }
  return(sma_values)
}
