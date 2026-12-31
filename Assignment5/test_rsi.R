
# ============================================
# BDA400 - Assignment 5
# Test Function 6: RSI
# ============================================

# Load RSI function
source("rsi.R")

# Example stock prices
prices <- c(
  10, 12, 15, 20, 18,
  22, 25, 24, 21, 23,
  26, 28, 27, 30, 32,
  31, 34, 36, 35, 38
)

# Calculate RSI using period 5
result <- rsi(prices, period = 5)

# Display RSI values
cat("RSI Values:\n")
print(result)

# Check output length
cat("\nOutput length:\n")
print(length(result))

# Check RSI values are within 0 and 100
valid_values <- result[!is.na(result)]

cat("\nRSI Range Validation:\n")
print(all(valid_values >= 0 & valid_values <= 100))

# Check number of initial NA values
cat("\nInitial NA Values:\n")
print(sum(is.na(result)))
