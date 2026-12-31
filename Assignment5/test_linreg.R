
# ============================================
# BDA400 - Assignment 5
# Test Function 5: Linear Regression
# ============================================

# Load function
source("linreg.R")

# Example stock prices
prices <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# Calculate linear regression
result <- linreg(
  regressionSource = prices,
  regressionLength = 5,
  regressionOffset = 0
)

# Display slope
cat("Slope:\n")
print(result$slope)

# Display intercept
cat("\nIntercept:\n")
print(result$intercept)

# Display predicted values
cat("\nPredicted Values:\n")
print(result$predicted_values)

# Check output length
cat("\nNumber of predicted values:\n")
print(length(result$predicted_values))

# Check all results are valid
cat("\nValidation:\n")
print(
  is.finite(result$slope) &&
    is.finite(result$intercept) &&
    all(is.finite(result$predicted_values))
)
