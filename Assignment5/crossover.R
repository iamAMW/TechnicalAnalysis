# AI Assistance Declaration: ChatGPT (GPT-6.2, December 18, 2026) assisted
# with indicator code drafting, testing suggestions and documentation.
# See AI_Appendix.md for prompts and verification methods.

# Course pseudocode returns "Up", "Down", or "None", aligned to input rows.
crossover <- function(arr1, arr2) {
  if (!is.numeric(arr1) || !is.numeric(arr2) ||
      !is.null(dim(arr1)) || !is.null(dim(arr2))) stop("Both arrays must be numeric vectors")
  if (length(arr1) != length(arr2)) stop("Both arrays should have the same length")
  crossover_signals <- rep("None", length(arr1))
  if (length(arr1) < 2L) return(crossover_signals)
  for (i in 2:length(arr1)) {
    if (!all(is.finite(c(arr1[i - 1L], arr2[i - 1L], arr1[i], arr2[i])))) next
    if (arr1[i] > arr2[i] && arr1[i - 1L] <= arr2[i - 1L]) {
      crossover_signals[i] <- "Up"
    } else if (arr1[i] < arr2[i] && arr1[i - 1L] >= arr2[i - 1L]) {
      crossover_signals[i] <- "Down"
    }
  }
  return(crossover_signals)
}
