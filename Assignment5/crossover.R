
# ============================================
# BDA400 - Assignment 5
# Technical Analysis using R
# Function 8: Crossover
# ============================================

crossover <- function(arr1, arr2) {
  
  # Validate input data
  if (!is.numeric(arr1) ||
      !is.numeric(arr2) ||
      any(!is.finite(arr1)) ||
      any(!is.finite(arr2))) {
    
    stop("Both arrays must contain valid numeric values")
  }
  
  # Check array lengths
  if (length(arr1) != length(arr2)) {
    
    stop("Both arrays must have the same length")
  }
  
  # Check minimum length
  if (length(arr1) < 2) {
    
    stop("Arrays must contain at least two values")
  }
  
  # Initialize signals
  signals <- rep("None", length(arr1))
  
  # Detect crossover signals
  for (i in 2:length(arr1)) {
    
    if (arr1[i] > arr2[i] &&
        arr1[i - 1] <= arr2[i - 1]) {
      
      signals[i] <- "Up"
      
    } else if (arr1[i] < arr2[i] &&
               arr1[i - 1] >= arr2[i - 1]) {
      
      signals[i] <- "Down"
      
    } else {
      
      signals[i] <- "None"
    }
  }
  
  return(signals)
}
