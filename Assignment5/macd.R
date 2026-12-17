# BDA400 Assignment 5
# Moving Average Convergence Divergence (MACD)

macd <- function(data, short_period, long_period,
                 signal_period) {
  
  # Calculate short-term and long-term EMA
  short_ema <- ema(data, short_period)
  long_ema <- ema(data, long_period)
  
  # Validate the relationship between periods
  if (short_period >= long_period) {
    stop("Short period must be less than long period")
  }
  
  # Calculate the MACD line
  macd_line <- short_ema - long_ema
  
  # Calculate the signal line
  signal_line <- ema(macd_line, signal_period)
  
  # Calculate the histogram
  histogram <- macd_line - signal_line
  
  # Return all three calculated components
  result <- list(
    macd_line = macd_line,
    signal_line = signal_line,
    histogram = histogram
  )
  
  return(result)
}