
# ============================================
# BDA400 - Assignment 5
# Technical Analysis using R
# Function 4: Standard Deviation
# ============================================

stdev <- function(data) {
  
  # Validate data
  if (!is.numeric(data) ||
      length(data) == 0 ||
      any(!is.finite(data))) {
    
    stop("Data must contain valid numeric values")
  }
  
  # Calculate the mean
  mean_value <- sum(data) / length(data)
  
  # Calculate squared differences from the mean
  squared_differences <- (data - mean_value)^2
  
  # Calculate population variance
  variance <- sum(squared_differences) / length(data)
  
  # Calculate standard deviation
  standard_deviation <- sqrt(variance)
  
  return(standard_deviation)
}
