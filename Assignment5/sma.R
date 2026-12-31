# ============================================
# BDA400 - Assignment 5
# Technical Analysis using R
# Function 1: Simple Moving Average (SMA)
# ============================================

sma <- function(data, period) {
  
  # Validate period
  if (!is.numeric(period) ||
      length(period) != 1 ||
      is.na(period) ||
      !is.finite(period) ||
      period <= 0 ||
      period != floor(period)) {
    
    stop("Period must be a positive integer")
  }
  
  # Validate data
  if (!is.numeric(data) ||
      any(!is.finite(data))) {
    
    stop("Data must contain valid numeric values")
  }
  
  # Check data length
  if (length(data) < period) {
    
    stop("Data length should be greater than or equal to the period")
  }
  
  # Initialize result vector
  sma_values <- numeric(length(data) - period + 1)
  
  # Calculate SMA
  for (i in seq_along(sma_values)) {
    
    current_window <- data[i:(i + period - 1)]
    
    sma_values[i] <- sum(current_window) / period
  }
  
  return(sma_values)
}