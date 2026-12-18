# BDA400 Assignment 2 - Azhar Mohyuddin
# AI Assistance Declaration: ChatGPT assisted with code drafting, documentation
# and verification planning. Prompts: assignment instructions supplied to ChatGPT.
# Source reviewed; local R execution and student verification are required.

# Import each symbol separately from Yahoo Finance and keep named data frames.
load_stock_data <- function(portfolio_file = "portfolio.txt",
                            from = "2025-01-01", to = "2026-01-01") {
  if (!requireNamespace("quantmod", quietly = TRUE))
    stop("Install quantmod before importing stock data.")
  if (!file.exists(portfolio_file)) stop("Portfolio file not found: ", portfolio_file)
  symbols <- unique(toupper(trimws(readLines(portfolio_file, warn = FALSE))))
  symbols <- symbols[nzchar(symbols)]
  if (!length(symbols)) stop("The portfolio is empty.")
  if (as.Date(from) >= as.Date(to)) stop("Start date must precede end date.")
  stocks <- setNames(vector("list", length(symbols)), symbols)
  for (symbol in symbols) {
    x <- tryCatch(
      quantmod::getSymbols(symbol, src = "yahoo", from = from, to = to,
                           auto.assign = FALSE),
      error = function(e) stop("Import failed for ", symbol, ": ",
                              conditionMessage(e), call. = FALSE)
    )
    if (!NROW(x)) stop("No observations for ", symbol)
    d <- data.frame(
      Date = as.Date(zoo::index(x)),
      Open = as.numeric(quantmod::Op(x)),
      High = as.numeric(quantmod::Hi(x)),
      Low = as.numeric(quantmod::Lo(x)),
      Close = as.numeric(quantmod::Cl(x)),
      Volume = as.numeric(quantmod::Vo(x)),
      Adjusted = as.numeric(quantmod::Ad(x))
    )
    d <- d[order(d$Date), , drop = FALSE]
    d <- d[!is.na(d$Adjusted) & is.finite(d$Adjusted), , drop = FALSE]
    if (!nrow(d)) stop("No usable adjusted closing prices for ", symbol)
    if (anyDuplicated(d$Date)) stop("Duplicate dates for ", symbol)
    rownames(d) <- NULL
    stocks[[symbol]] <- d
  }
  stocks
}

# Calculate all tied modes at cent precision; no repeated value means no mode.
price_mode <- function(values) {
  values <- round(values[is.finite(values)], 2)
  if (!length(values)) return(numeric(0))
  freq <- table(values)
  if (max(freq) == 1L) return(numeric(0))
  sort(as.numeric(names(freq)[freq == max(freq)]))
}

# Compute descriptive statistics on adjusted closing prices in USD.
calculate_statistics <- function(stock, window = 20L) {
  if (!requireNamespace("TTR", quietly = TRUE)) stop("Install TTR first.")
  if (!all(c("Date", "Adjusted") %in% names(stock)))
    stop("Stock data must contain Date and Adjusted columns.")
  if (length(window) != 1L || !is.finite(window) ||
      window < 1 || window != as.integer(window)) stop("Invalid SMA window.")
  if (nrow(stock) < max(2L, window)) stop("Not enough observations.")
  if (any(!is.finite(stock$Adjusted))) stop("Adjusted prices contain invalid values.")
  if (is.unsorted(stock$Date) || anyDuplicated(stock$Date))
    stop("Dates must be unique and in ascending order.")
  p <- stock$Adjusted
  stock$SMA <- as.numeric(TTR::SMA(p, n = window))
  modes <- price_mode(p)
  summary <- data.frame(
    Observations = length(p),
    Start_Date = min(stock$Date),
    End_Date = max(stock$Date),
    Mean_USD = mean(p),
    Mode_USD = if (length(modes)) paste(sprintf("%.2f", modes), collapse = "; ") else "No repeated value",
    Median_USD = median(p),
    SD_USD = sd(p),
    Latest_SMA_USD = tail(stock$SMA, 1),
    SMA_Window = window,
    stringsAsFactors = FALSE
  )
  list(data = stock, summary = summary)
}

# Deterministic example: verify all five statistics without downloading data.
verify_statistics <- function() {
  sample_data <- data.frame(Date = as.Date("2025-01-01") + 0:4,
                            Adjusted = c(10, 12, 12, 14, 17))
  result <- calculate_statistics(sample_data, 3L)
  s <- result$summary
  stopifnot(isTRUE(all.equal(s$Mean_USD, 13)),
            identical(s$Mode_USD, "12.00"),
            isTRUE(all.equal(s$Median_USD, 12)),
            isTRUE(all.equal(s$SD_USD, sqrt(7))),
            isTRUE(all.equal(s$Latest_SMA_USD, 43/3)),
            all(is.na(head(result$data$SMA, 2))),
            identical(price_mode(c(1, 1, 2, 2, 3)), c(1, 2)),
            length(price_mode(c(1, 2, 3))) == 0L)
  cat("Deterministic statistics checks passed.\n")
  invisible(TRUE)
}
