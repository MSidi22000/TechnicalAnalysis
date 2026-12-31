
# ============================================
# BDA400 - Assignment 5
# Test Function 3: MACD
# ============================================

# Load required functions
source("ema.R")
source("macd.R")

# Example stock prices
prices <- c(
  10, 12, 15, 20, 18,
  22, 25, 24, 21, 23,
  26, 28, 27, 30, 32,
  31, 34, 36, 35, 38,
  40, 39, 42, 44, 43,
  46, 48, 47, 50, 52
)

# Calculate MACD
result <- macd(
  data = prices,
  short_period = 12,
  long_period = 26,
  signal_period = 9
)

# Display MACD line
cat("\nMACD Line:\n")
print(result$macd_line)

# Display Signal line
cat("\nSignal Line:\n")
print(result$signal_line)

# Display Histogram
cat("\nHistogram:\n")
print(result$histogram)

# Check output lengths
cat("\nOutput lengths:\n")
print(length(result$macd_line))
print(length(result$signal_line))
print(length(result$histogram))

# Check all outputs are numeric and finite
cat("\nValidation:\n")
print(
  all(is.finite(result$macd_line)) &&
    all(is.finite(result$signal_line)) &&
    all(is.finite(result$histogram))
)
