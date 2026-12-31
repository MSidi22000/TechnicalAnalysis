
# ============================================
# BDA400 - Assignment 5
# Technical Analysis using R
# Function 6: Relative Strength Index (RSI)
# ============================================

rsi <- function(data, period = 14) {
  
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
  if (length(data) <= period) {
    
    stop("Data length must be greater than the period")
  }
  
  # Calculate price changes
  changes <- diff(data)
  
  # Separate gains and losses
  gains <- pmax(changes, 0)
  losses <- abs(pmin(changes, 0))
  
  # Calculate initial average gain and loss
  avg_gain <- mean(gains[1:period])
  avg_loss <- mean(losses[1:period])
  
  # Initialize RSI output
  rsi_values <- rep(NA_real_, length(data))
  
  # Calculate RSI using Wilder smoothing
  for (i in (period + 1):length(data)) {
    
    avg_gain <- (
      avg_gain * (period - 1) + gains[i - 1]
    ) / period
    
    avg_loss <- (
      avg_loss * (period - 1) + losses[i - 1]
    ) / period
    
    # Handle zero gains and losses
    if (avg_loss == 0 && avg_gain == 0) {
      
      rsi_values[i] <- 50
      
    } else if (avg_loss == 0) {
      
      rsi_values[i] <- 100
      
    } else if (avg_gain == 0) {
      
      rsi_values[i] <- 0
      
    } else {
      
      rs <- avg_gain / avg_loss
      
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }
  
  return(rsi_values)
}
