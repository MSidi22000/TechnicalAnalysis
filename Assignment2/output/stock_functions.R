
# BDA400 - Assignment 2
# Stock Data Loading and Statistics Functions

library(quantmod)
library(TTR)

# Function 1: Load stock data
load_stock_data <- function(portfolio_file = NULL) {

  if (is.null(portfolio_file)) {
    possible_files <- c("portfolio.txt", "../portfolio.txt")
    existing_files <- possible_files[file.exists(possible_files)]

    if (length(existing_files) == 0) {
      stop("portfolio.txt was not found.")
    }

    portfolio_file <- existing_files[1]
  }

  symbols <- readLines(portfolio_file)
  symbols <- trimws(symbols)
  symbols <- symbols[symbols != ""]

  stock_data <- list()

  for (symbol in symbols) {

    cat("Downloading:", symbol, "\n")

    stock_data[[symbol]] <- tryCatch({

      data <- quantmod::getSymbols(
        symbol,
        src = "yahoo",
        auto.assign = FALSE
      )

      stock_df <- data.frame(
        Date = as.Date(quantmod::index(data)),
        Adjusted_Close = as.numeric(quantmod::Ad(data))
      )

      stock_df

    }, error = function(e) {

      message("Error downloading ", symbol, ": ", e$message)
      NULL
    })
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
    as.numeric(tail(TTR::SMA(prices, n = 20), 1))
  } else {
    NA_real_
  }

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

  if (length(results) == 0) {
    return(data.frame())
  }

  statistics_table <- do.call(rbind, results)

  return(statistics_table)
}
