# AI Assistance Declaration: ChatGPT (GPT-6.2, December 18, 2026) assisted
# with indicator code drafting, testing suggestions and documentation.
# See AI_Appendix.md for prompts and verification methods.

# Load ema.R before calling macd(); load_indicators.R does this.
macd <- function(data, short_period, long_period, signal_period) {
  periods <- c(short_period, long_period, signal_period)
  if (length(short_period) != 1L || length(long_period) != 1L ||
      length(signal_period) != 1L || !is.numeric(periods) ||
      any(!is.finite(periods)) || any(periods < 1 | periods != floor(periods)))
    stop("Periods must be positive integers")
  if (short_period >= long_period) stop("short_period must be less than long_period")
  short_ema <- ema(data, short_period)
  long_ema <- ema(data, long_period)
  macd_line <- short_ema - long_ema
  signal_line <- ema(macd_line, signal_period)
  histogram <- macd_line - signal_line
  result <- list(macd_line = macd_line, signal_line = signal_line, histogram = histogram)
  return(result)
}
