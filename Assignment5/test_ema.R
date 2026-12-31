
# ============================================
# BDA400 - Assignment 5
# Test Function 2: EMA
# ============================================

# Load EMA function
source("ema.R")

# Example stock prices
prices <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# Calculate 3-day EMA
result <- ema(prices, period = 3)

# Display results
print(result)

# Check output length
print(length(result))

# Check whether output contains valid numbers
print(all(is.finite(result)))
