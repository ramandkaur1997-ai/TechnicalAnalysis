library(quantmod)
library(TTR)
library(ggplot2)
getSymbols("AAPL", src = "yahoo", from = "2024-01-01")
close_price <- Cl(AAPL)
sma20 <- SMA(close_price, n = 20)
rsi14 <- RSI(close_price, n = 14)
df <- data.frame(
  Date = index(AAPL),
  Close = as.numeric(close_price),
  SMA20 = as.numeric(sma20)
)

ggplot(df, aes(x = Date)) +
  geom_line(aes(y = Close, color = "Close Price")) +
  geom_line(aes(y = SMA20, color = "20-Day SMA")) +
  labs(
    title = "AAPL Closing Price & 20-Day SMA",
    x = "Date",
    y = "Price (USD)",
    color = "Series"
  ) +
  theme_minimal()