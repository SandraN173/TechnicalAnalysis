# BDA400 Assignment 5
# Stochastic Relative Strength Index (StochRSI)

stoch_rsi <- function(data, period, k_period, d_period) {
  
  # Validate smoothing periods
  for (p in list(k_period, d_period)) {
    if (!is.numeric(p) || length(p) != 1 ||
        !is.finite(p) || p < 1 || p != floor(p)) {
      stop("Smoothing periods must be positive integers")
    }
  }
  
  # Calculate RSI using our custom function
  rsi_values <- rsi(data, period)
  
  # Initialize normalized RSI values
  k_values <- rep(NA_real_, length(rsi_values))
  
  # Identify available RSI observations
  valid <- is.finite(rsi_values)
  
  # Normalize RSI between 0 and 1
  if (any(valid)) {
    min_rsi <- min(rsi_values[valid])
    max_rsi <- max(rsi_values[valid])
    
    # Avoid division by zero
    if (max_rsi > min_rsi) {
      k_values[valid] <- (rsi_values[valid] - min_rsi) /
        (max_rsi - min_rsi)
    }
  }
  
  # Calculate the %K line
  k_line <- if (length(k_values) >= k_period) {
    sma(k_values, k_period)
  } else {
    numeric(0)
  }
  
  # Calculate the %D line
  d_line <- if (length(k_line) >= d_period) {
    sma(k_line, d_period)
  } else {
    numeric(0)
  }
  
  # Return both stochastic RSI lines
  result <- list(
    k_line = k_line,
    d_line = d_line
  )
  
  return(result)
}