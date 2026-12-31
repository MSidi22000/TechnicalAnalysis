
# ============================================
# BDA400 - Assignment 5
# Technical Analysis using R
# Function 3: Moving Average Convergence
# Divergence (MACD)
# ============================================

macd <- function(data,
                 short_period = 12,
                 long_period = 26,
                 signal_period = 9) {
  
  # Validate periods
  periods <- c(short_period, long_period, signal_period)
  
  if (!is.numeric(periods) ||
      any(is.na(periods)) ||
      any(!is.finite(periods)) ||
      any(periods <= 0) ||
      any(periods != floor(periods))) {
    
    stop("All periods must be positive integers")
  }
  
  # Validate data
  if (!is.numeric(data) ||
      any(!is.finite(data))) {
    
    stop("Data must contain valid numeric values")
  }
  
  # Check data length
  if (length(data) < long_period) {
    
    stop("Data length should be greater than or equal to the long period")
  }
  
  # Check short and long periods
  if (short_period >= long_period) {
    
    stop("Short period must be less than long period")
  }
  
  # Load EMA function
  if (!exists("ema", mode = "function")) {
    stop("Please source ema.R before running macd()")
  }
  
  # Calculate short-period EMA
  short_ema <- ema(data, short_period)
  
  # Calculate long-period EMA
  long_ema <- ema(data, long_period)
  
  # Calculate MACD line
  macd_line <- short_ema - long_ema
  
  # Calculate signal line
  signal_line <- ema(macd_line, signal_period)
  
  # Calculate histogram
  histogram <- macd_line - signal_line
  
  # Return results
  return(list(
    macd_line = macd_line,
    signal_line = signal_line,
    histogram = histogram
  ))
}
