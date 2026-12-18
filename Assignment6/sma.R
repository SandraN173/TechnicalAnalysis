# BDA400 Assignment 5
# Simple Moving Average (SMA)

sma <- function(data, period) {
  
  # Validate numeric input
  if (!is.numeric(data) || !is.null(dim(data))) {
    stop("Data must be a numeric vector")
  }
  
  # Validate the period
  if (!is.numeric(period) || length(period) != 1 ||
      !is.finite(period) || period < 1 ||
      period != floor(period)) {
    stop("Period must be a positive integer")
  }
  
  # Check the data length
  if (length(data) < period) {
    stop("Data length must be greater than or equal to period")
  }
  
  # Initialize the SMA vector
  sma_values <- numeric(length(data) - period + 1)
  
  # Calculate the average for each window
  for (i in seq_along(sma_values)) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }
  
  return(sma_values)
}