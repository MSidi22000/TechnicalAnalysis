
# BDA400 - Assignment 2
# Display Stock Data and Visualizations

# Step 1: Load the stock functions
source("output/stock_functions.R")

# Step 2: Create the output folder if it does not exist
if (!dir.exists("output")) {
  dir.create("output")
}

# Step 3: Load stock data from portfolio.txt
stock_data <- load_stock_data("portfolio.txt")

# Step 4: Display the downloaded stock data
cat("\n========== STOCK DATA ==========\n")

for (symbol in names(stock_data)) {

  cat("\nStock Symbol:", symbol, "\n")

  if (!is.null(stock_data[[symbol]])) {
    print(head(stock_data[[symbol]], 10))
  } else {
    cat("No data available for this stock.\n")
  }
}

# Step 5: Calculate statistics for all stocks
statistics_table <- calculate_all_statistics(stock_data)

# Step 6: Display calculated statistics
cat("\n========== STOCK STATISTICS ==========\n")

print(statistics_table)

# Step 7: Save statistics to a CSV file
write.csv(
  statistics_table,
  "output/stock_statistics.csv",
  row.names = FALSE
)

# Step 8: Save individual stock data to CSV files
for (symbol in names(stock_data)) {

  if (!is.null(stock_data[[symbol]])) {

    filename <- paste0(
      "output/",
      symbol,
      "_stock_data.csv"
    )

    write.csv(
      stock_data[[symbol]],
      filename,
      row.names = FALSE
    )
  }
}

# Step 9: Display stock price charts
valid_stocks <- stock_data[
  !sapply(stock_data, is.null)
]

if (length(valid_stocks) > 0) {

  for (symbol in names(valid_stocks)) {

    stock_df <- valid_stocks[[symbol]]

    plot(
      stock_df$Date,
      stock_df$Adjusted_Close,
      type = "l",
      col = "blue",
      lwd = 2,
      main = paste(symbol, "Stock Price History"),
      xlab = "Date",
      ylab = "Adjusted Closing Price"
    )
  }

} else {

  cat("No stock charts available.\n")
}

# Step 10: Display completion message
cat("\n========== ANALYSIS COMPLETED ==========\n")
cat("Stock data and statistics have been processed.\n")
cat("CSV files have been saved in the output folder.\n")
