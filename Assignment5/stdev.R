# AI Assistance Declaration: ChatGPT (GPT-6.2, December 18, 2026) assisted
# with indicator code drafting, testing suggestions and documentation.
# See AI_Appendix.md for prompts and verification methods.

# Population standard deviation: denominator n, not sample denominator n-1.
stdev <- function(data) {
  if (!is.numeric(data) || !is.null(dim(data)) || !length(data) ||
      any(!is.finite(data))) stop("data must be a nonempty finite numeric vector")
  mean_value <- sum(data) / length(data)
  diff_values <- data - mean_value
  squared_diff <- diff_values * diff_values
  variance <- sum(squared_diff) / length(data)
  standard_deviation <- sqrt(variance)
  return(standard_deviation)
}
