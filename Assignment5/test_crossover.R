
# ============================================
# BDA400 - Assignment 5
# Test Function 8: Crossover
# ============================================

# Load crossover function
source("crossover.R")

# Example data
arr1 <- c(10, 11, 13, 15, 12, 9, 8, 12)
arr2 <- c(12, 12, 12, 13, 13, 10, 9, 11)

# Calculate crossover signals
result <- crossover(arr1, arr2)

# Display signals
cat("Crossover Signals:\n")
print(result)

# Count signal types
cat("\nUp signals:\n")
print(sum(result == "Up"))

cat("\nDown signals:\n")
print(sum(result == "Down"))

# Validation
cat("\nValidation:\n")
print(
  length(result) == length(arr1) &&
    all(result %in% c("Up", "Down", "None"))
)
