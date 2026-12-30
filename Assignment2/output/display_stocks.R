# display_analysis.R
# Utilities to print stock tables, statistics summaries, and plots

display_stock_data <- function(stock_list, n_rows = 5) {
  for (sym in names(stock_list)) {
    cat("\n========================================\n")
    cat("Stock Symbol:", sym, "\n")
    cat("========================================\n")
    df <- stock_list[[sym]]
    print(head(df, n_rows))
    cat("Total rows:", nrow(df), "| Date range:",
        as.character(min(df$Date)), "to", as.character(max(df$Date)), "\n")
  }
}

display_statistics_table <- function(stats_list) {
  combined <- do.call(rbind, lapply(names(stats_list), function(sym) {
    row <- stats_list[[sym]]$summary
    cbind(Symbol = sym, row)
  }))
  rownames(combined) <- NULL
  cat("\n--- Portfolio Statistics Summary ---\n")
  print(combined, row.names = FALSE)
  return(combined)
}

plot_stock_analysis <- function(stock_list, stats_list, ma_window = 20) {
  for (sym in names(stock_list)) {
    df <- stock_list[[sym]]
    sma_vec <- stats_list[[sym]]$sma_series

    y_range <- range(c(df$Close, sma_vec), na.rm = TRUE)

    plot(
      df$Date, df$Close,
      type = "l",
      col = "steelblue",
      lwd = 2,
      ylim = y_range,
      main = paste(sym, "- Closing Price &", ma_window, "-Day SMA"),
      xlab = "Date",
      ylab = "Price (USD)"
    )

    lines(df$Date, sma_vec, col = "darkorange", lwd = 2, lty = 2)
    abline(h = mean(df$Close, na.rm = TRUE), col = "gray40", lty = 3)

    legend(
      "topleft",
      legend = c("Close Price", paste0(ma_window, "-Day SMA"), "Mean Close"),
      col = c("steelblue", "darkorange", "gray40"),
      lty = c(1, 2, 3),
      lwd = 2,
      bty = "n",
      cex = 0.85
    )
  }
}
