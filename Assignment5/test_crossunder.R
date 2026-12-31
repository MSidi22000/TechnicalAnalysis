
# ============================================
# BDA400 - Assignment 5
# Test Function 9: Crossunder
# ============================================

# Load crossunder function
source("crossunder.R")

# Example data
arr1 <- c(15, 14, 13, 10, 12, 15, 16, 10)
arr2 <- c(12, 12, 12, 13, 13, 13, 15, 11)

# Calculate crossunder signals
result <- crossunder(arr1, arr2)

# Display signals
cat("Crossunder Signals:\n")
print(result)

# Count true signals
cat("\nNumber of Crossunder Signals:\n")
print(sum(result == "True"))

# Validation
cat("\nValidation:\n")
print(
  length(result) == length(arr1) &&
    all(result %in% c("True", "False"))
)
