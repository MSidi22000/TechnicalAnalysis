
# ============================================
# BDA400 - Assignment 2
# Technical Analysis using R
# Stock Data and Statistics Functions
# ============================================

# Load required packages
library(quantmod)
library(TTR)
library(xts)
library(zoo)


# ============================================
# Function 1: Load Stock Data
# ============================================

load_stock_data <- function(file_name = "portfolio.txt",
                            from = "2024-01-01",
                            to = Sys.Date()) {
  
  # Read stock symbols
  stock_symbols <- readLines(file_name)
  
  # Remove empty lines and extra spaces
  stock_symbols <- trimws(stock_symbols)
  stock_symbols <- stock_symbols[stock_symbols != ""]
  
  # Create an empty list
  stock_data <- list()
  
  # Download data for each stock
  for (symbol in stock_symbols) {
    
    cat("Downloading data for:", symbol, "\n")
    
    tryCatch({
      
      # Download data from Yahoo Finance
      data <- getSymbols(
        symbol,
        src = "yahoo",
        from = from,
        to = to,
        auto.assign = FALSE
      )
      
      # Convert data into a data frame
      stock_df <- data.frame(
        Date = as.Date(index(data)),
        coredata(data)
      )
      
      # Rename columns
      colnames(stock_df) <- c(
        "Date",
        "Open",
        "High",
        "Low",
        "Close",
        "Volume",
        "Adjusted"
      )
      
      # Store data using stock symbol
      stock_data[[symbol]] <- stock_df
      
      cat("Successfully downloaded:", symbol, "\n")
      
    }, error = function(e) {
      
      cat("Error downloading", symbol, ":",
          conditionMessage(e), "\n")
      
    })
  }
  
  return(stock_data)
}


# ============================================
# Function 2: Calculate Mode
# ============================================

calculate_mode <- function(x) {
  
  x <- na.omit(x)
  
  x <- round(x, 2)
  
  frequencies <- table(x)
  
  if (length(frequencies) == 0) {
    return(NA_real_)
  }
  
  mode_value <- names(frequencies)[
    frequencies == max(frequencies)
  ]
  
  return(as.numeric(mode_value[1]))
}


# ============================================
# Function 3: Calculate Statistics
# ============================================

calculate_statistics <- function(stock_df,
                                 moving_average_period = 20) {
  
  # Get adjusted closing prices
  prices <- stock_df$Adjusted
  
  # Remove missing values
  prices <- na.omit(prices)
  
  # Calculate 20-day moving average
  moving_average <- SMA(
    prices,
    n = moving_average_period
  )
  
  # Calculate basic statistics
  stock_mean <- mean(prices)
  stock_mode <- calculate_mode(prices)
  stock_median <- median(prices)
  stock_sd <- sd(prices)
  
  # Get latest moving average
  latest_ma <- tail(na.omit(moving_average), 1)
  
  if (length(latest_ma) == 0) {
    latest_ma <- NA_real_
  }
  
  # Create statistics data frame
  statistics <- data.frame(
    Moving_Average_20 = as.numeric(latest_ma),
    Mean = stock_mean,
    Mode = stock_mode,
    Median = stock_median,
    Standard_Deviation = stock_sd
  )
  
  return(statistics)
}


# ============================================
# Function 4: Calculate Statistics for All Stocks
# ============================================

calculate_all_statistics <- function(stock_data) {
  
  all_statistics <- list()
  
  for (symbol in names(stock_data)) {
    
    all_statistics[[symbol]] <-
      calculate_statistics(stock_data[[symbol]])
  }
  
  return(all_statistics)
}


# ============================================
# Function 5: Display Stock Data
# ============================================

display_stock_data <- function(stock_data) {
  
  for (symbol in names(stock_data)) {
    
    cat("\n====================================\n")
    cat("Stock Symbol:", symbol, "\n")
    cat("====================================\n")
    
    # Display first six rows
    print(head(stock_data[[symbol]]))
    
    # Display latest five rows
    cat("\nLatest Stock Information:\n")
    
    print(tail(stock_data[[symbol]], 5))
  }
}


# ============================================
# Function 6: Display Statistics
# ============================================

display_statistics <- function(all_statistics) {
  
  cat("\n====================================\n")
  cat("STOCK STATISTICS SUMMARY\n")
  cat("====================================\n")
  
  summary_table <- do.call(
    rbind,
    all_statistics
  )
  
  summary_table <- data.frame(
    Stock = names(all_statistics),
    summary_table,
    row.names = NULL
  )
  
  print(summary_table)
  
  return(summary_table)
}


# ============================================
# End of Functions
# ============================================
