library(quantmod)
library(TTR)

# Helper: mode for numeric vector
calc_mode <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  ux <- unique(round(x, 2))
  ux[which.max(tabulate(match(round(x, 2), ux)))]
}

# Step 5: Load stock data from portfolio.txt
load_stock_data <- function(file_path = "portfolio.txt", from = "2024-01-01") {
  symbols <- trimws(readLines(file_path, warn = FALSE))
  symbols <- symbols[nzchar(symbols)]
  
  stock_frames <- list()
  for (sym in symbols) {
    dat <- tryCatch(
      getSymbols(sym, src = "yahoo", from = from, auto.assign = FALSE),
      error = function(e) NULL
    )
    if (!is.null(dat)) {
      stock_frames[[sym]] <- as.data.frame(dat)
    }
  }
  return(stock_frames)
}

# Step 6: Calculate statistics
calculate_statistics <- function(df, ma_n = 20) {
  close_col <- grep("Close$", names(df), value = TRUE)[1]
  prices <- as.numeric(df[[close_col]])
  prices <- prices[!is.na(prices)]
  
  sma_vals <- SMA(prices, n = min(ma_n, length(prices)))
  
  data.frame(
    Latest_SMA = tail(sma_vals[!is.na(sma_vals)], 1),
    Mean = mean(prices),
    Mode = calc_mode(prices),
    Median = median(prices),
    SD = sd(prices)
  )
}

# Step 7: Display data & statistics
display_stock_output <- function(stock_frames, stats_list) {
  for (sym in names(stock_frames)) {
    cat("\n==============================\n")
    cat("Stock:", sym, "\n")
    print(head(stock_frames[[sym]], 5))
    cat("\nStatistics:\n")
    print(stats_list[[sym]])
  }
}

# Set working directory to where portfolio.txt is saved (change path if needed)
# Example: setwd("C:/Users/YourName/Documents/Assignment2")

stocks <- load_stock_data("portfolio.txt")
stats <- lapply(stocks, calculate_statistics)
display_stock_output(stocks, stats)