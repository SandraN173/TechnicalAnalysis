# BDA400 Assignment 5
# Exponential Moving Average (EMA)

ema <- function(data, period) {
  
  # Validate the input data
  if (!is.numeric(data) || !is.null(dim(data)) ||
      length(data) == 0 || any(!is.finite(data))) {
    stop("Data must be a non-empty finite numeric vector")
  }
  
  # Validate the period
  if (!is.numeric(period) || length(period) != 1 ||
      !is.finite(period) || period < 1 ||
      period != floor(period)) {
    stop("Period must be a positive integer")
  }
  
  # Calculate the smoothing multiplier
  multiplier <- 2 / (period + 1)
  
  # Initialize the EMA vector
  ema_values <- numeric(length(data))
  
  # Calculate EMA for each data point
  for (i in seq_along(data)) {
    if (i == 1) {
      ema_values[i] <- data[i]
    } else {
      ema_values[i] <- (data[i] - ema_values[i - 1]) *
        multiplier + ema_values[i - 1]
    }
  }
  
  return(ema_values)
}