# Load SMA function
source("sma.R")

# Example stock prices
prices <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# Calculate 3-day SMA
result <- sma(prices, period = 3)

# Display result
print(result)