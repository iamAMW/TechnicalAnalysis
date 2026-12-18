# AI Assistance Declaration: ChatGPT (GPT-6.2, December 18, 2026) assisted
# with indicator code drafting, testing suggestions and documentation.
# See AI_Appendix.md for prompts and verification methods.

# Use the course's exact start/end index equations (1-based and inclusive).
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  if (!is.numeric(regressionSource) || !is.null(dim(regressionSource)) ||
      any(!is.finite(regressionSource))) stop("regressionSource must be finite numeric")
  n <- length(regressionSource)
  if (length(regressionLength) != 1L || !is.numeric(regressionLength) ||
      !is.finite(regressionLength) || regressionLength < 1 ||
      regressionLength != floor(regressionLength)) stop("Invalid regressionLength")
  if (length(regressionOffset) != 1L || !is.numeric(regressionOffset) ||
      !is.finite(regressionOffset) || regressionOffset < 0 ||
      regressionOffset != floor(regressionOffset)) stop("Invalid regressionOffset")
  if (regressionLength > n) stop("regressionLength cannot be greater than the number of elements in regressionSource")
  if (regressionOffset >= regressionLength) stop("regressionOffset must be less than regressionLength")
  start_index <- max(1L, n - regressionLength + regressionOffset)
  end_index <- min(n, n - regressionOffset)
  if (end_index - start_index + 1L < 2L) stop("Regression requires at least two selected observations")
  source_subset <- regressionSource[start_index:end_index]
  index_values <- seq_along(source_subset)
  mean_index <- sum(index_values) / length(index_values)
  mean_source <- sum(source_subset) / length(source_subset)
  numerator <- sum((index_values - mean_index) * (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)
  slope <- numerator / denominator
  intercept <- mean_source - slope * mean_index
  predicted_values <- slope * index_values + intercept
  result <- list(slope = slope, intercept = intercept, predicted_values = predicted_values)
  return(result)
}
