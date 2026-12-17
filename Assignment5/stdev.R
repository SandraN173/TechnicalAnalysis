# BDA400 Assignment 5
# Standard Deviation (stdev)

stdev <- function(data) {
  
  # Validate the input data
  if (!is.numeric(data) || !is.null(dim(data)) ||
      length(data) == 0 || any(!is.finite(data))) {
    stop("Data must be a non-empty finite numeric vector")
  }
  
  # Calculate the mean
  mean_value <- sum(data) / length(data)
  
  # Calculate differences from the mean
  diff_values <- data - mean_value
  
  # Calculate squared differences
  squared_differences <- diff_values^2
  
  # Calculate population variance
  variance <- sum(squared_differences) / length(data)
  
  # Calculate standard deviation
  standard_deviation <- sqrt(variance)
  
  return(standard_deviation)
}