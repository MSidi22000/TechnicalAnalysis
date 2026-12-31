
# ============================================
# BDA400 - Assignment 5
# Technical Analysis using R
# Function 9: Crossunder
# ============================================

crossunder <- function(arr1, arr2) {
  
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
  signals <- rep("False", length(arr1))
  
  # First observation has no previous comparison
  signals[1] <- "False"
  
  # Detect crossunder signals
  for (i in 2:length(arr1)) {
    
    if (arr1[i] < arr2[i] &&
        arr1[i - 1] >= arr2[i - 1]) {
      
      signals[i] <- "True"
      
    } else {
      
      signals[i] <- "False"
    }
  }
  
  return(signals)
}
