
# BDA400 Assignment 2
# Technical Analysis - Stock Data Import

library(quantmod)

# Function to import historical stock data
load_stock_data <- function(file = "portfolio.txt") {
  
  symbols <- scan(file, what = character(), quiet = TRUE)
  stock_data <- list()
  
  for (symbol in symbols) {
    
    data <- getSymbols(
      symbol,
      src = "yahoo",
      from = "2025-01-01",
      to = "2026-01-01",
      auto.assign = FALSE
    )
    
    stock_data[[symbol]] <- data.frame(
      Date = index(data),
      coredata(data)
    )
  }
  
  return(stock_data)
}

# Load the portfolio data
stocks <- load_stock_data()

# Display the first six records for each stock
head(stocks$AAPL)
head(stocks$MSFT)
head(stocks$AMZN)
