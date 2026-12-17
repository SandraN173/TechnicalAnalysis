# BDA400 Assignment 5
# Linear Regression (linreg)

linreg <- function(regressionSource,
                   regressionLength,
                   regressionOffset) {
  
  # Validate the source data
  if (!is.numeric(regressionSource) ||
      !is.null(dim(regressionSource)) ||
      any(!is.finite(regressionSource))) {
    stop("Source must be a finite numeric vector")
  }
  
  n <- length(regressionSource)
  
  # Validate the regression length
  if (!is.numeric(regressionLength) ||
      length(regressionLength) != 1 ||
      !is.finite(regressionLength) ||
      regressionLength < 2 ||
      regressionLength != floor(regressionLength) ||
      regressionLength > n) {
    stop("Invalid regression length")
  }
  
  # Validate the regression offset
  if (!is.numeric(regressionOffset) ||
      length(regressionOffset) != 1 ||
      !is.finite(regressionOffset) ||
      regressionOffset < 0 ||
      regressionOffset != floor(regressionOffset) ||
      regressionOffset >= regressionLength) {
    stop("Invalid regression offset")
  }
  
  # Calculate the starting and ending indices
  start_index <- max(1, n - regressionLength +
                       regressionOffset)
  end_index <- min(n, n - regressionOffset)
  
  # Ensure sufficient data points for regression
  if (end_index - start_index + 1 < 2) {
    stop("Regression requires at least two data points")
  }
  
  # Extract the relevant data
  source_subset <- regressionSource[start_index:end_index]
  index_values <- seq_along(source_subset)
  
  # Calculate the mean values
  mean_index <- mean(index_values)
  mean_source <- mean(source_subset)
  
  # Calculate the slope
  numerator <- sum((index_values - mean_index) *
                     (source_subset - mean_source))
  
  denominator <- sum((index_values - mean_index)^2)
  
  slope <- numerator / denominator
  
  # Calculate the intercept
  intercept <- mean_source - slope * mean_index
  
  # Calculate predicted values
  predicted_values <- slope * index_values + intercept
  
  # Return the regression results
  result <- list(
    slope = slope,
    intercept = intercept,
    predicted_values = predicted_values
  )
  
  return(result)
}