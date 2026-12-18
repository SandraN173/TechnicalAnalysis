# BDA400 Assignment 5
# Relative Strength Index (RSI)

rsi <- function(data, period) {
  
  # Validate input data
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
  
  # Initialize the RSI vector
  rsi_values <- rep(NA_real_, length(data))
  
  # Check whether sufficient data is available
  if (length(data) <= period) {
    return(rsi_values)
  }
  
  # Calculate price changes
  diff_values <- diff(data)
  
  # Separate gains and losses
  gains <- pmax(diff_values, 0)
  losses <- pmax(-diff_values, 0)
  
  # Calculate initial average gain and loss
  avg_gain <- mean(gains[1:period])
  avg_loss <- mean(losses[1:period])
  
  # Calculate RSI using Wilder's smoothing
  for (i in (period + 1):length(data)) {
    
    if (i > period + 1) {
      avg_gain <- (avg_gain * (period - 1) +
                     gains[i - 1]) / period
      
      avg_loss <- (avg_loss * (period - 1) +
                     losses[i - 1]) / period
    }
    
    # Handle zero gains and losses
    if (avg_gain == 0 && avg_loss == 0) {
      rsi_values[i] <- 50
    } else if (avg_loss == 0) {
      rsi_values[i] <- 100
    } else {
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }
  
  return(rsi_values)
}