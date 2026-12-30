
# BDA400 - Assignment 2
# Stock Data Loading and Statistics Functions

library(quantmod)
library(TTR)

# Function 1: Load stock data from portfolio.txt

load_stock_data <- function(portfolio_file = "portfolio.txt") {

  if (!file.exists(portfolio_file)) {
    stop("portfolio.txt was not found.")
  }

  # Read stock symbols
  symbols <- readLines(portfolio_file)
  symbols <- trimws(symbols)
  symbols <- symbols[symbols != ""]

  # Create a list for stock data
  stock_data <- list()

  # Download data for each stock
  for (symbol in symbols) {

    cat("Downloading stock:", symbol, "\n")

    stock_df <- tryCatch({

      # Download stock information from Yahoo Finance
      data <- quantmod::getSymbols(
        symbol,
        src = "yahoo",
        auto.assign = FALSE
      )

      # Convert downloaded data into a data frame
      stock_df <- data.frame(
        Date = as.Date(zoo::index(data)),
        Open = as.numeric(quantmod::Op(data)),
        High = as.numeric(quantmod::Hi(data)),
        Low = as.numeric(quantmod::Lo(data)),
        Close = as.numeric(quantmod::Cl(data)),
        Volume = as.numeric(quantmod::Vo(data)),
        Adjusted_Close = as.numeric(quantmod::Ad(data))
      )

      cat("Successfully downloaded:", symbol, "\n")

      stock_df

    }, error = function(e) {

      cat("Download failed for:", symbol, "\n")
      cat("Reason:", e$message, "\n")

      NULL
    })

    stock_data[[symbol]] <- stock_df
  }

  return(stock_data)
}


# Function 2: Calculate statistics for one stock

calculate_statistics <- function(stock_df, symbol = "Unknown") {

  prices <- stock_df$Adjusted_Close
  prices <- prices[!is.na(prices)]

  if (length(prices) == 0) {
    stop("No valid stock prices available.")
  }

  # Calculate mode
  frequencies <- table(round(prices, 2))

  mode_value <- as.numeric(
    names(frequencies)[which.max(frequencies)]
  )

  # Calculate 20-day moving average
  moving_average <- if (length(prices) >= 20) {

    as.numeric(
      tail(TTR::SMA(prices, n = 20), 1)
    )

  } else {
    NA_real_
  }

  # Calculate basic statistics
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

    stock_df <- stock_data[[symbol]]

    if (!is.null(stock_df)) {

      results[[symbol]] <- calculate_statistics(
        stock_df,
        symbol
      )
    }
  }

  if (length(results) == 0) {
    return(data.frame())
  }

  statistics_table <- do.call(rbind, results)

  return(statistics_table)
}
