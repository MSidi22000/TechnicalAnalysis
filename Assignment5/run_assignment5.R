
# ============================================
# BDA400 - Assignment 5
# Technical Analysis using R
# Main Execution Script
# ============================================

# Clear environment
rm(list = ls())

# ============================================
# 1. Load Required Packages
# ============================================

library(quantmod)
library(xts)
library(zoo)

# ============================================
# 2. Load Assignment 2 Stock Data Function
# ============================================

source("../Assignment2/stock_functions.R")

# ============================================
# 3. Load Assignment 5 Indicator Functions
# ============================================

source("sma.R")
source("ema.R")
source("macd.R")
source("stdev.R")
source("linreg.R")
source("rsi.R")
source("stoch_rsi.R")
source("crossover.R")
source("crossunder.R")

# ============================================
# 4. Load Stock Market Data
# ============================================

cat("\nLoading Stock Market Data...\n")

stock_data <- load_stock_data(
  file_name = "../Assignment2/portfolio.txt",
  from = "2024-01-01"
)

# ============================================
# 5. Calculate and Display Indicators
# ============================================

for (stock_name in names(stock_data)) {
  
  cat("\n====================================\n")
  cat("Stock:", stock_name, "\n")
  cat("====================================\n")
  
  prices <- as.numeric(stock_data[[stock_name]]$Adjusted)
  prices <- prices[is.finite(prices)]
  
  if (length(prices) < 30) {
    cat("Not enough price data for all indicators.\n")
    next
  }
  
  # Simple Moving Average
  sma_values <- sma(prices, 20)
  
  # Exponential Moving Average
  ema_values <- ema(prices, 20)
  
  # MACD
  macd_values <- macd(prices, 12, 26, 9)
  
  # Population Standard Deviation
  sd_value <- stdev(prices)
  
  # Linear Regression
  regression_values <- linreg(prices, 20, 0)
  
  # RSI
  rsi_values <- rsi(prices, 14)
  
  # Stochastic RSI
  stoch_values <- stoch_rsi(prices, 14, 3, 3)
  
  # Align SMA and EMA for crossover calculations
  aligned_ema <- ema_values[20:length(ema_values)]
  
  # Crossover
  crossover_values <- crossover(
    sma_values,
    aligned_ema
  )
  
  # Crossunder
  crossunder_values <- crossunder(
    sma_values,
    aligned_ema
  )
  
  # Display latest results
  cat("\nLatest SMA:", tail(sma_values, 1), "\n")
  cat("Latest EMA:", tail(ema_values, 1), "\n")
  cat("Latest MACD:", tail(macd_values$macd_line, 1), "\n")
  cat("Latest Signal:", tail(macd_values$signal_line, 1), "\n")
  cat("Latest Histogram:", tail(macd_values$histogram, 1), "\n")
  cat("Population Standard Deviation:", sd_value, "\n")
  cat("Regression Slope:", regression_values$slope, "\n")
  cat("Latest RSI:", tail(rsi_values, 1), "\n")
  cat("Latest StochRSI K:", tail(stoch_values$k_line, 1), "\n")
  cat("Latest StochRSI D:", tail(stoch_values$d_line, 1), "\n")
  
  cat("\nCrossover Signals:\n")
  print(tail(crossover_values, 5))
  
  cat("\nCrossunder Signals:\n")
  print(tail(crossunder_values, 5))
}

# ============================================
# 6. Create Output Folder
# ============================================

if (!dir.exists("output")) {
  dir.create("output")
}

# ============================================
# 7. Export All Nine Indicators and Charts
# ============================================

for (stock_name in names(stock_data)) {
  
  prices <- as.numeric(stock_data[[stock_name]]$Adjusted)
  dates <- as.Date(stock_data[[stock_name]]$Date)
  
  # Remove invalid prices and matching dates
  valid <- is.finite(prices)
  
  prices <- prices[valid]
  dates <- dates[valid]
  
  n <- length(prices)
  
  if (n < 30) {
    cat("\nSkipping:", stock_name,
        "- insufficient data.\n")
    next
  }
  
  # ------------------------------------------
  # Calculate all indicators
  # ------------------------------------------
  
  sma_values <- sma(prices, 20)
  ema_values <- ema(prices, 20)
  macd_values <- macd(prices, 12, 26, 9)
  sd_value <- stdev(prices)
  regression_values <- linreg(prices, 20, 0)
  rsi_values <- rsi(prices, 14)
  stoch_values <- stoch_rsi(prices, 14, 3, 3)
  
  # ------------------------------------------
  # Align SMA with original dates
  # ------------------------------------------
  
  sma_column <- c(rep(NA_real_, 19), sma_values)
  
  # ------------------------------------------
  # Align StochRSI with original dates
  # RSI period = 14
  # K period = 3
  # D period = 3
  # ------------------------------------------
  
  stoch_k_column <- c(
    rep(NA_real_, 16),
    stoch_values$k_line
  )
  
  stoch_d_column <- c(
    rep(NA_real_, 18),
    stoch_values$d_line
  )
  
  # ------------------------------------------
  # Align regression results with dates
  # ------------------------------------------
  
  regression_column <- rep(NA_real_, n)
  regression_slope_column <- rep(NA_real_, n)
  regression_intercept_column <- rep(NA_real_, n)
  
  regression_length <- 20
  regression_offset <- 0
  
  start_index <- max(
    1,
    n - regression_length + regression_offset
  )
  
  end_index <- min(
    n,
    n - regression_offset
  )
  
  regression_column[start_index:end_index] <-
    regression_values$predicted_values
  
  regression_slope_column[start_index:end_index] <-
    regression_values$slope
  
  regression_intercept_column[start_index:end_index] <-
    regression_values$intercept
  
  # ------------------------------------------
  # Align crossover and crossunder results
  # ------------------------------------------
  
  aligned_ema <- ema_values[20:n]
  
  crossover_values <- crossover(
    sma_values,
    aligned_ema
  )
  
  crossunder_values <- crossunder(
    sma_values,
    aligned_ema
  )
  
  crossover_column <- c(
    rep(NA_character_, 19),
    crossover_values
  )
  
  crossunder_column <- c(
    rep(NA_character_, 19),
    crossunder_values
  )
  
  # ------------------------------------------
  # Build complete results table
  # ------------------------------------------
  
  result_table <- data.frame(
    Date = dates,
    Adjusted_Close = prices,
    SMA_20 = sma_column,
    EMA_20 = ema_values,
    MACD = macd_values$macd_line,
    MACD_Signal = macd_values$signal_line,
    MACD_Histogram = macd_values$histogram,
    Population_Standard_Deviation = rep(sd_value, n),
    Regression_Slope = regression_slope_column,
    Regression_Intercept = regression_intercept_column,
    Regression_Predicted = regression_column,
    RSI_14 = rsi_values,
    StochRSI_K = stoch_k_column,
    StochRSI_D = stoch_d_column,
    Crossover = crossover_column,
    Crossunder = crossunder_column
  )
  
  # ------------------------------------------
  # Export CSV file
  # ------------------------------------------
  
  csv_file <- paste0(
    "output/",
    stock_name,
    "_indicators.csv"
  )
  
  write.csv(
    result_table,
    file = csv_file,
    row.names = FALSE
  )
  
  # ------------------------------------------
  # Generate price and SMA chart
  # ------------------------------------------
  
  png(
    filename = paste0(
      "output/",
      stock_name,
      "_price_chart.png"
    ),
    width = 1200,
    height = 700
  )
  
  plot(
    dates,
    prices,
    type = "l",
    col = "blue",
    lwd = 2,
    main = paste(
      stock_name,
      "Adjusted Price and SMA"
    ),
    xlab = "Date",
    ylab = "Adjusted Price"
  )
  
  lines(
    dates[20:n],
    sma_values,
    col = "red",
    lwd = 2
  )
  
  legend(
    "topleft",
    legend = c(
      "Adjusted Close",
      "SMA 20"
    ),
    col = c("blue", "red"),
    lty = 1,
    lwd = 2
  )
  
  dev.off()
  
  cat("\nExported all indicators for:", stock_name, "\n")
}

# ============================================
# 8. Final Completion Message
# ============================================

cat("\nAll indicator CSV files and charts saved!\n")
cat("Assignment 5 Analysis Completed!\n")
