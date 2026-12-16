
# BDA400 Assignment 2
# Data Display and Visualization

library(ggplot2)
library(TTR)

# Function to display imported stock data
display_stock_data <- function(stocks) {
  for (symbol in names(stocks)) {
    cat("\nStock:", symbol, "\n")
    print(head(stocks[[symbol]]))
  }
}

display_stock_data(stocks)

# Display calculated statistics
print(statistics)

# Prepare data for visualization
plot_data <- do.call(rbind, lapply(names(stocks), function(symbol) {
  
  data <- stocks[[symbol]]
  close <- data[[grep("\\.Close$", names(data))]]
  valid <- !is.na(close)
  close <- close[valid]
  
  data.frame(
    Date = data$Date[valid],
    Stock = symbol,
    Close = close,
    Moving_Average = SMA(close, n = 20)
  )
}))

# Chart 1: Closing prices and moving averages
price_chart <- ggplot(plot_data, aes(x = Date)) +
  geom_line(aes(y = Close, color = "Closing Price")) +
  geom_line(aes(y = Moving_Average, color = "20-Day Moving Average"),
            na.rm = TRUE) +
  facet_wrap(~Stock, scales = "free_y") +
  labs(
    title = "Stock Prices and Moving Averages - 2025",
    x = "Date",
    y = "Price (USD)",
    color = "Indicator"
  ) +
  theme_minimal()

print(price_chart)

ggsave("stock_prices.png", price_chart,
       width = 11, height = 6, dpi = 300)

# Chart 2: Standard deviation comparison
summary_data <- data.frame(
  Stock = rownames(statistics),
  statistics
)

variation_chart <- ggplot(
  summary_data,
  aes(x = Stock, y = Standard_Deviation, fill = Stock)
) +
  geom_col() +
  geom_text(aes(label = Standard_Deviation), vjust = -0.5) +
  labs(
    title = "Standard Deviation of Closing Prices",
    x = "Stock",
    y = "Standard Deviation (USD)"
  ) +
  theme_minimal()

print(variation_chart)

ggsave("stock_variation.png", variation_chart,
       width = 8, height = 5, dpi = 300)

# Export statistical results
write.csv(statistics, "stock_statistics.csv")
