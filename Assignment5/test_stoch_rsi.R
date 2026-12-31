
# ============================================
# BDA400 - Assignment 5
# Test Function 7: Stochastic RSI
# ============================================

# Load required functions
source("sma.R")
source("rsi.R")
source("stoch_rsi.R")

# Example stock prices
prices <- c(
  10, 12, 15, 20, 18,
  22, 25, 24, 21, 23,
  26, 28, 27, 30, 32,
  31, 34, 36, 35, 38,
  40, 39, 42, 44, 43,
  46, 48, 47, 50, 52,
  54, 53, 56, 58, 57,
  60, 62, 61, 64, 66
)

# Calculate Stochastic RSI
result <- stoch_rsi(
  data = prices,
  period = 5,
  k_period = 3,
  d_period = 3
)

# Display K line
cat("K Line:\n")
print(result$k_line)

# Display D line
cat("\nD Line:\n")
print(result$d_line)

# Validate K and D values
cat("\nValidation:\n")

print(
  all(is.finite(result$k_line)) &&
    all(is.finite(result$d_line)) &&
    all(result$k_line >= 0 & result$k_line <= 1) &&
    all(result$d_line >= 0 & result$d_line <= 1)
)
