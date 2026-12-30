
# BDA400 - Assignment 2
# Stock Data Loading and Statistics Functions

# Load required packages
library(quantmod)
library(TTR)

# Function 1: Load stock data from portfolio.txt
load_stock_data <- function(portfolio_file = NULL) {

  # Find the portfolio file
  if (is.null(portfolio_file)) {
    possible_files <- c("portfolio.txt", "../portfolio.txt")
    portfolio_file <- possible_files[file.exists(possible_files)][1]
  }

  if (is.na(portfolio_file) || !file.exists(portfolio_file)) {
    stop("portfolio.txt was not found. Check its location.")
  }

  # Read stock symbols
  symbols <- readLines(portfolio_file)
  symbols <- trimws(symbols)
  symbols <- symbols[symbols != ""]

  # Create a list to store stock data
  stock_data <- list()

  # Download data for each stock
  for (symbol in symbols) {

    cat("Downloading data for:", symbol, "\n")

    stock_data[[symbol]] <- tryCatch({

      # Download stock data from Yahoo Finance
      data <- getSymbols(
        symbol,
        src = "yahoo",
        auto.assign = FALSE
      )

      # Convert adjusted closing prices into a data frame
      stock_df <- data.frame(
        Date = as.Date(index(data)),
        Adjusted_Close = as.numeric(Ad(data))
      )

      return(stock_df)

    }, error = function(e) {

      message("Could not download ", symbol, ": ", e$message)
      return(NULL)

    })
  }

  # Return all downloaded stock data
  return(stock_data)
}


# Function 2: Calculate statistics for one stock
calculate_statistics <- function(stock_df, symbol = "Unknown") {

  # Get adjusted closing prices
  prices <- stock_df$Adjusted_Close
  prices <- prices[!is.na(prices)]

  if (length(prices) == 0) {
    stop("No valid stock prices available.")
  }

  # Calculate the mode
  # Prices are rounded to two decimal places
  price_frequency <- table(round(prices, 2))
  mode_value <- as.numeric(
    names(price_frequency)[which.max(price_frequency)]
  )

  # Calculate the 20-day moving average
  moving_average <- if (length(prices) >= 20) {
    mean(tail(prices, 20))
  } else {
    NA_real_
  }

  # Calculate statistics
  statistics <- data.frame(
    Symbol = symbol,
    Moving_Average_20_Day = moving_average,
    Mean = mean(prices),
    Mode = mode_value,
    Median = median(prices),
    Standard_Deviation = sd(prices)
  )

  return(statistics)
}


# Function 3: Calculate statistics for all stocks
calculate_all_statistics <- function(stock_data) {

  results <- list()

  for (symbol in names(stock_data)) {

    if (!is.null(stock_data[[symbol]])) {

      results[[symbol]] <- calculate_statistics(
        stock_data[[symbol]],
        symbol
      )
    }
  }

  # Combine results into one data frame
  statistics_table <- do.call(rbind, results)

  return(statistics_table)
}

