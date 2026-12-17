# BDA400 Assignment 5
# Crossunder Function

crossunder <- function(arr1, arr2) {
  
  # Validate numeric inputs
  if (!is.numeric(arr1) || !is.numeric(arr2) ||
      !is.null(dim(arr1)) || !is.null(dim(arr2))) {
    stop("Both arrays must be numeric vectors")
  }
  
  # Check that both arrays have equal lengths
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }
  
  # Initialize crossunder signals
  crossunder_signals <- rep("False", length(arr1))
  
  if (length(arr1) == 0) {
    return(crossunder_signals)
  }
  
  crossunder_signals[1] <- "None"
  
  # Check for sufficient observations
  if (length(arr1) < 2) {
    return(crossunder_signals)
  }
  
  # Detect crossunder signals
  for (i in 2:length(arr1)) {
    
    # Skip unavailable indicator values
    if (any(!is.finite(c(arr1[i], arr2[i],
                         arr1[i - 1], arr2[i - 1])))) {
      next
    }
    
    if (arr1[i] < arr2[i] &&
        arr1[i - 1] >= arr2[i - 1]) {
      
      crossunder_signals[i] <- "True"
    }
  }
  
  return(crossunder_signals)
}