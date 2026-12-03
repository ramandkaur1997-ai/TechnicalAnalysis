library(quantmod)
library(TTR)

# Helper function to compute statistical mode
calculate_mode <- function(x) {
  x <- na.omit(x)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Step 5: Function to read portfolio.txt and load each stock into separate data frames
load_stock_data <- function(file_path = "portfolio.txt", from_date = "2024-01-01") {
  symbols <- trimws(readLines(file_path, warn = FALSE))
  symbols <- symbols[symbols != ""]
  
  stock_list <- list()
  
  for (sym in symbols) {
    stock_xts <- getSymbols(sym, src = "yahoo", from = from_date, auto.assign = FALSE)
    stock_df <- data.frame(
      Date = index(stock_xts),
      coredata(stock_xts),
      row.names = NULL
    )
    colnames(stock_df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
    
    # Store as a separate data frame in the Global Environment AND in a list
    assign(paste0(sym, "_df"), stock_df, envir = .GlobalEnv)
    stock_list[[sym]] <- stock_df
  }
  
  return(stock_list)
}

# Step 6: Function to compute moving average, mean, mode, median, and standard deviation
calculate_statistics <- function(stock_df, symbol = "Stock", ma_n = 20) {
  close_prices <- stock_df$Close
  
  # Add 20-day Simple Moving Average column to the stock data frame
  stock_df$SMA_20 <- SMA(close_prices, n = ma_n)
  
  stats_summary <- data.frame(
    Symbol = symbol,
    Latest_SMA20 = round(tail(na.omit(stock_df$SMA_20), 1), 2),
    Mean_Close = round(mean(close_prices, na.rm = TRUE), 2),
    Mode_Close = round(calculate_mode(round(close_prices, 2)), 2),
    Median_Close = round(median(close_prices, na.rm = TRUE), 2),
    SD_Close = round(sd(close_prices, na.rm = TRUE), 2),
    stringsAsFactors = FALSE
  )
  
  return(list(data_with_ma = stock_df, summary = stats_summary))
}