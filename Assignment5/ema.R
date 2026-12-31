
# ============================================
# BDA400 - Assignment 5
# Technical Analysis using R
# Function 2: Exponential Moving Average (EMA)
# ============================================

ema <- function(data, period) {
  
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
  
  # Calculate multiplier
  multiplier <- 2 / (period + 1)
  
  # Initialize EMA result vector
  ema_values <- numeric(length(data))
  
  # Set first EMA value equal to first data point
  ema_values[1] <- data[1]
  
  # Calculate remaining EMA values
  for (i in 2:length(data)) {
    
    ema_values[i] <-
      (data[i] - ema_values[i - 1]) * multiplier +
      ema_values[i - 1]
  }
  
  return(ema_values)
}
