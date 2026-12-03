library(ggplot2)
source("portfolio_functions.R")

# Step 7a: Function to display loaded stock data frames and calculated statistics
display_stock_info <- function(stock_list) {
  all_summaries <- data.frame()
  
  for (sym in names(stock_list)) {
    cat("\n========================================\n")
    cat("STOCK DATA PREVIEW:", sym, "\n")
    cat("========================================\n")
    print(head(stock_list[[sym]], 5))
    
    result <- calculate_statistics(stock_list[[sym]], symbol = sym)
    all_summaries <- rbind(all_summaries, result$summary)
  }
  
  cat("\n========================================\n")
  cat("PORTFOLIO SUMMARY STATISTICS\n")
  cat("========================================\n")
  print(all_summaries)
  
  return(all_summaries)
}

# Step 7b: Function to visualize Closing Price and 20-Day Moving Average for each stock
plot_stock_data <- function(stock_df, symbol) {
  df_ma <- calculate_statistics(stock_df, symbol = symbol)$data_with_ma
  
  p <- ggplot(df_ma, aes(x = Date)) +
    geom_line(aes(y = Close, color = "Close Price"), linewidth = 0.8) +
    geom_line(aes(y = SMA_20, color = "20-Day SMA"), linewidth = 0.8, linetype = "dashed") +
    labs(
      title = paste(symbol, "- Closing Price & 20-Day Moving Average"),
      x = "Date",
      y = "Price (USD)",
      color = "Legend"
    ) +
    theme_minimal()
  
  print(p)
}

# --- Execute Full Pipeline ---
portfolio_data <- load_stock_data("portfolio.txt")
summary_table <- display_stock_info(portfolio_data)

for (sym in names(portfolio_data)) {
  plot_stock_data(portfolio_data[[sym]], sym)
}