# BDA400 Assignment 5
# Technical Analysis of Portfolio Stocks

# Load custom indicators
source("sma.R")
source("ema.R")
source("macd.R")
source("stdev.R")
source("linreg.R")
source("rsi.R")
source("stoch_rsi.R")
source("crossover.R")
source("crossunder.R")

# Import stock data if not already loaded
if (!exists("stocks")) {
  source("load_stock_data.R")
}

# Store analysis results
analysis_results <- list()

for (symbol in names(stocks)) {
  
  # Extract and organize stock information
  data <- stocks[[symbol]]
  
  stock_data <- data.frame(
    Date = as.Date(data$Date),
    Open = data[[paste0(symbol, ".Open")]],
    High = data[[paste0(symbol, ".High")]],
    Low = data[[paste0(symbol, ".Low")]],
    Close = data[[paste0(symbol, ".Close")]],
    Volume = data[[paste0(symbol, ".Volume")]]
  )
  
  # Filter the analysis period
  stock_data <- stock_data[
    stock_data$Date >= as.Date("2025-01-01") &
      stock_data$Date <= as.Date("2025-12-31"), ]
  
  prices <- stock_data$Close
  
  # Calculate moving averages
  stock_data$SMA20 <- c(rep(NA, 19), sma(prices, 20))
  stock_data$EMA12 <- ema(prices, 12)
  stock_data$EMA26 <- ema(prices, 26)
  
  # Calculate MACD
  macd_result <- macd(prices, 12, 26, 9)
  
  stock_data$MACD <- macd_result$macd_line
  stock_data$Signal_Line <- macd_result$signal_line
  stock_data$Histogram <- macd_result$histogram
  
  # Calculate population standard deviation
  stock_data$Standard_Deviation <- stdev(prices)
  
  # Calculate linear regression
  regression <- linreg(prices, 20, 0)
  stock_data$Regression_Slope <- regression$slope
  
  # Calculate RSI
  stock_data$RSI14 <- rsi(prices, 14)
  
  # Calculate Stochastic RSI
  stochastic <- stoch_rsi(prices, 14, 3, 3)
  
  stock_data$StochRSI_K <- c(
    rep(NA, 2), stochastic$k_line
  )
  
  stock_data$StochRSI_D <- c(
    rep(NA, 4), stochastic$d_line
  )
  
  # Detect crossovers and crossunders
  stock_data$Crossover <- crossover(
    stock_data$EMA12, stock_data$EMA26
  )
  
  stock_data$Crossunder <- crossunder(
    stock_data$EMA12, stock_data$EMA26
  )
  
  # Generate illustrative trading signals
  stock_data$Trading_Signal <- ifelse(
    stock_data$Crossover == "Up", "Buy",
    ifelse(stock_data$Crossunder == "True",
           "Sell", "Hold")
  )
  
  # Exclude EMA initialization period from signals
  stock_data$Trading_Signal[1:26] <- "Hold"
  
  # Save results
  analysis_results[[symbol]] <- stock_data
  
  write.csv(
    stock_data,
    paste0(symbol, "_technical_analysis.csv"),
    row.names = FALSE
  )
  
  # Display results
  cat("\nStock:", symbol, "\n")
  cat("Observations:", nrow(stock_data), "\n")
  
  print(tail(stock_data[, c(
    "Date", "Close", "SMA20",
    "EMA12", "EMA26", "RSI14",
    "Trading_Signal"
  )], 5))
  
  print(table(stock_data$Trading_Signal))
}

print("PORTFOLIO ANALYSIS COMPLETED")