
# ============================================
# Stochastic RSI (StochRSI) Function
# ============================================

stoch_rsi <- function(data, period, k_period, d_period) {
  
  # Validate periods
  periods <- c(period, k_period, d_period)
  
  if (any(!is.finite(periods)) ||
      any(periods <= 0) ||
      any(periods != floor(periods))) {
    stop("All periods must be positive integers")
  }
  
  # Validate data
  if (!is.numeric(data) || any(!is.finite(data))) {
    stop("Data must contain valid numeric values")
  }
  
  # Check required functions
  if (!exists("rsi") || !exists("sma")) {
    stop("Please source rsi.R and sma.R first")
  }
  
  # Calculate RSI
  rsi_values <- rsi(data, period)
  
  # Remove initial NA values
  valid_rsi <- rsi_values[!is.na(rsi_values)]
  
  if (length(valid_rsi) < k_period + d_period - 1) {
    stop("Not enough RSI values for the requested periods")
  }
  
  # Calculate global minimum and maximum RSI
  min_rsi <- min(valid_rsi)
  max_rsi <- max(valid_rsi)
  
  # Calculate StochRSI values
  if (max_rsi == min_rsi) {
    k_values <- rep(0, length(valid_rsi))
  } else {
    k_values <- (valid_rsi - min_rsi) /
      (max_rsi - min_rsi)
  }
  
  # Calculate %K line
  k_line <- sma(k_values, k_period)
  
  # Calculate %D line
  d_line <- sma(k_line, d_period)
  
  # Return results
  result <- list(
    k_line = k_line,
    d_line = d_line
  )
  
  return(result)
}
