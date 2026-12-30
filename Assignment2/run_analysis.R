
# ============================================
# BDA400 - Assignment 2
# Technical Analysis using R
# Main Analysis Script
# ============================================


# Step 1: Load the functions

source("stock_functions.R")


# Step 2: Download stock market data

cat("\nLoading Stock Market Data...\n")

stock_data <- load_stock_data(
  file_name = "portfolio.txt",
  from = "2024-01-01"
)


# Step 3: Check downloaded data

if (length(stock_data) == 0) {
  stop("No stock data was downloaded. Check your internet connection and stock symbols.")
}


# Step 4: Display imported stock data

display_stock_data(stock_data)


# Step 5: Calculate statistics

cat("\nCalculating Stock Statistics...\n")

all_statistics <- calculate_all_statistics(stock_data)


# Step 6: Display statistics

statistics_summary <- display_statistics(
  all_statistics
)


# Step 7: Display stock symbols

cat("\nNumber of stocks downloaded:",
    length(stock_data), "\n")

cat("\nStock symbols:\n")

print(names(stock_data))


# ============================================
# Step 8: Combined Stock Price Chart
# ============================================

# Extract adjusted closing prices

adjusted_prices <- lapply(
  stock_data,
  function(x) {
    data.frame(
      Date = x$Date,
      Price = x$Adjusted
    )
  }
)


# Find common dates

common_dates <- Reduce(
  intersect,
  lapply(adjusted_prices, function(x) x$Date)
)


if (length(common_dates) > 0) {
  
  # Create price table
  
  price_table <- data.frame(Date = common_dates)
  
  for (symbol in names(adjusted_prices)) {
    
    price_table[[symbol]] <-
      adjusted_prices[[symbol]]$Price[
        match(common_dates, adjusted_prices[[symbol]]$Date)
      ]
  }
  
  
  # Plot combined stock prices
  
  matplot(
    price_table$Date,
    price_table[, -1],
    type = "l",
    lty = 1,
    col = 1:length(stock_data),
    main = "Adjusted Closing Prices of Selected Stocks",
    xlab = "Date",
    ylab = "Adjusted Closing Price"
  )
  
  
  legend(
    "topleft",
    legend = names(stock_data),
    col = 1:length(stock_data),
    lty = 1,
    cex = 0.8
  )
  
} else {
  
  cat("No common trading dates available for combined chart.\n")
  
}


# ============================================
# Step 9: Individual Stock Charts
# ============================================

for (symbol in names(stock_data)) {
  
  current_stock <- stock_data[[symbol]]
  
  # Calculate 20-day moving average
  
  moving_average <- SMA(
    current_stock$Adjusted,
    n = 20
  )
  
  
  # Plot adjusted closing price
  
  plot(
    current_stock$Date,
    current_stock$Adjusted,
    type = "l",
    col = "blue",
    lwd = 1.5,
    main = paste(
      symbol,
      "Stock Price and 20-Day Moving Average"
    ),
    xlab = "Date",
    ylab = "Adjusted Closing Price"
  )
  
  
  # Add moving average line
  
  lines(
    current_stock$Date,
    moving_average,
    col = "red",
    lwd = 2
  )
  
  
  # Add legend
  
  legend(
    "topleft",
    legend = c(
      "Adjusted Closing Price",
      "20-Day Moving Average"
    ),
    col = c("blue", "red"),
    lty = 1,
    cex = 0.8
  )
  
}


# ============================================
# Step 10: Save Statistics to CSV
# ============================================

write.csv(
  statistics_summary,
  "stock_statistics.csv",
  row.names = FALSE
)


# ============================================
# Step 11: Save Individual Stock Data
# ============================================

for (symbol in names(stock_data)) {
  
  write.csv(
    stock_data[[symbol]],
    paste0(symbol, "_stock_data.csv"),
    row.names = FALSE
  )
  
}


# ============================================
# Step 12: Completion Message
# ============================================

cat("\n====================================\n")

cat("TECHNICAL ANALYSIS COMPLETED\n")

cat("====================================\n")

cat("Stock data downloaded successfully.\n")

cat("Statistics calculated successfully.\n")

cat("Charts generated successfully.\n")

cat("CSV files saved successfully.\n")
