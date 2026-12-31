
# ============================================
# BDA400 - Assignment 5
# Test Function 4: Standard Deviation
# ============================================

# Load standard deviation function
source("stdev.R")

# Example dataset
prices <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# Calculate population standard deviation
result <- stdev(prices)

# Display result
cat("Population Standard Deviation:\n")
print(result)

# Compare with manual population calculation
expected <- sqrt(
  sum((prices - mean(prices))^2) / length(prices)
)

cat("\nExpected result:\n")
print(expected)

# Check whether results match
cat("\nValidation:\n")
print(isTRUE(all.equal(result, expected)))
