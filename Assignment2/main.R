# main.R
# Preliminary technical analysis pipeline for BDA400 Assignment 2

source("stock_functions.R")
source("display_analysis.R")

# Set working directory to this script's folder if running in RStudio
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  script_path <- rstudioapi::getActiveDocumentContext()$path
  if (!is.null(script_path) && nzchar(script_path)) {
    setwd(dirname(script_path))
  }
}

# 1. Load stock data from portfolio.txt
portfolio_data <- load_stock_data(
  file_path = "portfolio.txt",
  from_date = "2024-01-01",
  to_date = Sys.Date()
)

# 2. Compute statistics for each stock
portfolio_stats <- lapply(portfolio_data, calculate_statistics, ma_window = 20)

# 3. Display imported data and summary table
display_stock_data(portfolio_data, n_rows = 5)
stats_summary_df <- display_statistics_table(portfolio_stats)

# 4. Generate plots (save to PNGs in Assignment2 for easy report insertion)
for (sym in names(portfolio_data)) {
  png(filename = paste0(sym, "_analysis.png"), width = 900, height = 500)
  plot_stock_analysis(
    stock_list = setNames(list(portfolio_data[[sym]]), sym),
    stats_list = setNames(list(portfolio_stats[[sym]]), sym),
    ma_window = 20
  )
  dev.off()
}

# Also show the first plot in the RStudio Plots pane
if (length(portfolio_data) > 0) {
  first_sym <- names(portfolio_data)[1]
  plot_stock_analysis(
    stock_list = setNames(list(portfolio_data[[first_sym]]), first_sym),
    stats_list = setNames(list(portfolio_stats[[first_sym]]), first_sym),
    ma_window = 20
  )
}
