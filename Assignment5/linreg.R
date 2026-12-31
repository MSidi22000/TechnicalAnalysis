
# ============================================
# BDA400 - Assignment 5
# Technical Analysis using R
# Function 5: Linear Regression
# ============================================

linreg <- function(regressionSource,
                   regressionLength,
                   regressionOffset = 0) {
  
  # Validate regression length
  if (!is.numeric(regressionLength) ||
      length(regressionLength) != 1 ||
      is.na(regressionLength) ||
      !is.finite(regressionLength) ||
      regressionLength <= 0 ||
      regressionLength != floor(regressionLength)) {
    
    stop("Regression length must be a positive integer")
  }
  
  # Validate regression offset
  if (!is.numeric(regressionOffset) ||
      length(regressionOffset) != 1 ||
      is.na(regressionOffset) ||
      !is.finite(regressionOffset) ||
      regressionOffset < 0 ||
      regressionOffset != floor(regressionOffset)) {
    
    stop("Regression offset must be a non-negative integer")
  }
  
  # Validate source data
  if (!is.numeric(regressionSource) ||
      length(regressionSource) == 0 ||
      any(!is.finite(regressionSource))) {
    
    stop("Regression source must contain valid numeric values")
  }
  
  # Check regression length
  if (regressionLength > length(regressionSource)) {
    
    stop("Regression length cannot exceed data length")
  }
  
  # Check regression offset
  if (regressionOffset >= regressionLength) {
    
    stop("Regression offset must be less than regression length")
  }
  
  # Calculate start and end indexes
  start_index <- max(
    1,
    length(regressionSource) -
      regressionLength +
      regressionOffset
  )
  
  end_index <- min(
    length(regressionSource),
    length(regressionSource) -
      regressionOffset
  )
  
  # Extract selected data
  subset_data <- regressionSource[
    start_index:end_index
  ]
  
  # Create index values
  index_values <- seq_along(subset_data)
  
  # Calculate means
  mean_x <- sum(index_values) / length(index_values)
  mean_y <- sum(subset_data) / length(subset_data)
  
  # Calculate slope
  numerator <- sum(
    (index_values - mean_x) *
      (subset_data - mean_y)
  )
  
  denominator <- sum(
    (index_values - mean_x)^2
  )
  
  slope <- numerator / denominator
  
  # Calculate intercept
  intercept <- mean_y - slope * mean_x
  
  # Calculate predicted values
  predicted_values <- slope * index_values + intercept
  
  # Return results
  return(list(
    slope = slope,
    intercept = intercept,
    predicted_values = predicted_values
  ))
}
