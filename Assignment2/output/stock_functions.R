# stock_functions.R
# Functions to import stock data with quantmod and compute basic statistics

library(quantmod)
library(TTR)

load_stock_data <- function(file_path = "portfolio.txt",
                            from_date = "2024-01-01",
                            to_date = Sys.Date()) {
  if (!file.exists(file_path)) {
    stop(paste("Portfolio file not found:", file_path))
  }

  # Read symbols, remove blank lines and whitespace
  lines <- readLines(file_path, warn = FALSE)
  symbols <- trimws(lines)
  symbols <- symbols[symbols != ""]

  stock_list <- list()

  for (sym in symbols) {
    message("Downloading data for: ", sym)
    tryCatch({
      # auto.assign = FALSE returns the xts object directly instead of global env
      raw_data <- getSymbols(
        Symbols = sym,
        src = "yahoo",
        from = from_date,
        to = to_date,
        auto.assign = FALSE
      )

      df <- data.frame(
        Date = index(raw_data),
        coredata(raw_data),
        stringsAsFactors = FALSE
      )

      # Standardize column names to Open, High, Low, Close, Volume, Adjusted
      names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
      df <- na.omit(df)

      stock_list[[sym]] <- df
    }, error = function(e) {
      warning(paste("Failed to load", sym, ":", e$message))
    })
  }

  return(stock_list)
}

# Helper function for statistical mode (numeric vectors)
calc_mode <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_real_)
  # Round slightly for continuous stock prices so ties are meaningful
  x_rounded <- round(x, 2)
  freq_table <- table(x_rounded)
  mode_val <- names(freq_table)[which.max(freq_table)]
  as.numeric(mode_val)
}

calculate_statistics <- function(stock_df, ma_window = 20) {
  if (!is.data.frame(stock_df) || nrow(stock_df) == 0) {
    stop("Input must be a non-empty data frame.")
  }

  close_prices <- stock_df$Close
  sma_vec <- TTR::SMA(close_prices, n = ma_window)
  latest_sma <- tail(na.omit(sma_vec), 1)
  if (length(latest_sma) == 0) latest_sma <- NA_real_

  stats_df <- data.frame(
    Observations = length(close_prices),
    Latest_Close = tail(close_prices, 1),
    Moving_Avg_20 = as.numeric(latest_sma),
    Mean = mean(close_prices, na.rm = TRUE),
    Mode = calc_mode(close_prices),
    Median = median(close_prices, na.rm = TRUE),
    Std_Dev = sd(close_prices, na.rm = TRUE),
    Min_Close = min(close_prices, na.rm = TRUE),
    Max_Close = max(close_prices, na.rm = TRUE),
    stringsAsFactors = FALSE
  )

  return(list(
    summary = stats_df,
    sma_series = sma_vec
  ))
}
