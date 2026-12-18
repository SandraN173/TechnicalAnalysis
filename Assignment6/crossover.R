# BDA400 Assignment 5
# Crossover Function

crossover <- function(arr1, arr2) {
  
  # Validate numeric inputs
  if (!is.numeric(arr1) || !is.numeric(arr2) ||
      !is.null(dim(arr1)) || !is.null(dim(arr2))) {
    stop("Both arrays must be numeric vectors")
  }
  
  # Check that both arrays have equal lengths
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }
  
  # Initialize crossover signals
  crossover_signals <- rep("None", length(arr1))
  
  # Check whether sufficient observations exist
  if (length(arr1) < 2) {
    return(crossover_signals)
  }
  
  # Detect upward and downward crossovers
  for (i in 2:length(arr1)) {
    
    # Skip unavailable indicator values
    if (any(!is.finite(c(arr1[i], arr2[i],
                         arr1[i - 1], arr2[i - 1])))) {
      next
    }
    
    if (arr1[i] > arr2[i] &&
        arr1[i - 1] <= arr2[i - 1]) {
      
      crossover_signals[i] <- "Up"
      
    } else if (arr1[i] < arr2[i] &&
               arr1[i - 1] >= arr2[i - 1]) {
      
      crossover_signals[i] <- "Down"
    }
  }
  
  return(crossover_signals)
}