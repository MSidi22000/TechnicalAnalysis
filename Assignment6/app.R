
# ============================================================
# BDA400 - Assignment 6
# Technical Analysis using R - Visualization Phase
# Interactive Stock Portfolio Dashboard
# ============================================================


# ============================================================
# 1. LOAD REQUIRED PACKAGES
# ============================================================

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)
library(xts)
library(zoo)
library(plotly)


# ============================================================
# 2. LOAD ASSIGNMENT 2 AND ASSIGNMENT 5 FUNCTIONS
# ============================================================

# Assignment 2 functions
source("../Assignment2/stock_functions.R")

# Assignment 5 technical analysis functions
source("../Assignment5/sma.R")
source("../Assignment5/ema.R")
source("../Assignment5/macd.R")
source("../Assignment5/stdev.R")
source("../Assignment5/linreg.R")
source("../Assignment5/rsi.R")
source("../Assignment5/stoch_rsi.R")
source("../Assignment5/crossover.R")
source("../Assignment5/crossunder.R")


# ============================================================
# 3. LOAD STOCK PORTFOLIO DATA
# ============================================================

stock_data <- load_stock_data(
  file_name = "../Assignment2/portfolio.txt",
  from = "2024-01-01"
)

stock_names <- names(stock_data)

if (is.null(stock_names) || length(stock_names) == 0) {
  stop("No stock data was loaded. Please check the portfolio file.")
}


# ============================================================
# 4. SHINY USER INTERFACE
# ============================================================

ui <- fluidPage(
  
  titlePanel(
    "BDA400 - Technical Analysis Stock Portfolio Dashboard"
  ),
  
  sidebarLayout(
    
    sidebarPanel(
      
      h4("Stock Selection"),
      
      selectInput(
        inputId = "stock",
        label = "Select Stock:",
        choices = stock_names,
        selected = stock_names[1]
      ),
      
      dateRangeInput(
        inputId = "date_range",
        label = "Select Date Range:",
        start = min(stock_data[[1]]$Date, na.rm = TRUE),
        end = max(stock_data[[1]]$Date, na.rm = TRUE)
      ),
      
      selectInput(
        inputId = "timeframe",
        label = "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),
      
      selectInput(
        inputId = "chart_type",
        label = "Select Chart Type:",
        choices = c("Line", "Area", "Candlestick"),
        selected = "Line"
      ),
      
      hr(),
      
      h4("Technical Indicators"),
      
      checkboxGroupInput(
        inputId = "indicators",
        label = "Display Indicators:",
        choices = c(
          "SMA",
          "EMA",
          "RSI",
          "MACD"
        ),
        selected = c("SMA", "EMA", "RSI", "MACD")
      ),
      
      numericInput(
        inputId = "short_period",
        label = "Short Moving Average Period:",
        value = 20,
        min = 2,
        max = 200
      ),
      
      numericInput(
        inputId = "long_period",
        label = "Long Moving Average Period:",
        value = 50,
        min = 2,
        max = 300
      ),
      
      actionButton(
        inputId = "reset",
        label = "Reset Settings"
      ),
      
      hr(),
      
      helpText(
        "Buy signals occur when the short moving average crosses above the long moving average."
      ),
      
      helpText(
        "Sell signals occur when the short moving average crosses below the long moving average."
      )
    ),
    
    mainPanel(
      
      h3("Stock Price Chart"),
      
      plotlyOutput(
        outputId = "stock_chart",
        height = "500px"
      ),
      
      hr(),
      
      h3("Technical Indicator Analysis"),
      
      plotOutput(
        outputId = "indicator_chart",
        height = "750px"
      ),
      
      hr(),
      
      h3("Trading Signals"),
      
      tableOutput(
        outputId = "signal_table"
      )
    )
  )
)


# ============================================================
# 5. SHINY SERVER
# ============================================================

server <- function(input, output, session) {
  
  
  # ==========================================================
  # 5.1 RESET DASHBOARD SETTINGS
  # ==========================================================
  
  observeEvent(input$reset, {
    
    updateSelectInput(
      session,
      "stock",
      selected = stock_names[1]
    )
    
    updateDateRangeInput(
      session,
      "date_range",
      start = min(stock_data[[1]]$Date, na.rm = TRUE),
      end = max(stock_data[[1]]$Date, na.rm = TRUE)
    )
    
    updateSelectInput(
      session,
      "timeframe",
      selected = "Daily"
    )
    
    updateSelectInput(
      session,
      "chart_type",
      selected = "Line"
    )
    
    updateCheckboxGroupInput(
      session,
      "indicators",
      selected = c("SMA", "EMA", "RSI", "MACD")
    )
    
    updateNumericInput(
      session,
      "short_period",
      value = 20
    )
    
    updateNumericInput(
      session,
      "long_period",
      value = 50
    )
    
  })
  
  
  # ==========================================================
  # 5.2 FILTER AND AGGREGATE STOCK DATA
  # ==========================================================
  
  filtered_data <- reactive({
    
    req(input$stock)
    req(input$date_range)
    
    data <- stock_data[[input$stock]]
    
    # Filter selected date range
    data <- data[
      data$Date >= input$date_range[1] &
        data$Date <= input$date_range[2],
    ]
    
    validate(
      need(nrow(data) > 0, "No stock data available for this date range.")
    )
    
    # Convert data frame to xts
    stock_xts <- xts::xts(
      data[, c(
        "Open",
        "High",
        "Low",
        "Close",
        "Volume",
        "Adjusted"
      )],
      order.by = data$Date
    )
    
    # Weekly aggregation
    if (input$timeframe == "Weekly") {
      
      stock_xts <- xts::apply.weekly(
        stock_xts,
        function(x) {
          
          c(
            Open = as.numeric(x[1, "Open"]),
            High = max(x[, "High"], na.rm = TRUE),
            Low = min(x[, "Low"], na.rm = TRUE),
            Close = as.numeric(x[NROW(x), "Close"]),
            Volume = sum(x[, "Volume"], na.rm = TRUE),
            Adjusted = as.numeric(x[NROW(x), "Adjusted"])
          )
          
        }
      )
      
    }
    
    # Monthly aggregation
    if (input$timeframe == "Monthly") {
      
      stock_xts <- xts::apply.monthly(
        stock_xts,
        function(x) {
          
          c(
            Open = as.numeric(x[1, "Open"]),
            High = max(x[, "High"], na.rm = TRUE),
            Low = min(x[, "Low"], na.rm = TRUE),
            Close = as.numeric(x[NROW(x), "Close"]),
            Volume = sum(x[, "Volume"], na.rm = TRUE),
            Adjusted = as.numeric(x[NROW(x), "Adjusted"])
          )
          
        }
      )
      
    }
    
    # Convert back to data frame
    result <- data.frame(
      Date = as.Date(zoo::index(stock_xts)),
      zoo::coredata(stock_xts)
    )
    
    result
    
  })
  
  
  # ==========================================================
  # 5.3 CALCULATE TRADING SIGNALS
  # ==========================================================
  
  trading_signals <- reactive({
    
    data <- filtered_data()
    
    short_period <- input$short_period
    long_period <- input$long_period
    
    validate(
      need(
        short_period >= 2 && long_period >= 2,
        "Moving average periods must be at least 2."
      ),
      need(
        short_period < long_period,
        "The short moving average period must be smaller than the long period."
      )
    )
    
    if (nrow(data) < long_period) {
      
      return(data.frame(
        Date = as.Date(character()),
        SMA_Short = numeric(),
        SMA_Long = numeric(),
        Signal = character()
      ))
      
    }
    
    price <- as.numeric(data$Adjusted)
    
    # Calculate moving averages
    short_ma <- as.numeric(
      sma(price, short_period)
    )
    
    long_ma <- as.numeric(
      sma(price, long_period)
    )
    
    # IMPORTANT:
    # SMA outputs have different lengths because each
    # moving average starts after its own initial period.
    # Align both moving averages to the same dates.
    
    start_position <- long_period - short_period + 1
    
    aligned_short <- short_ma[
      start_position:length(short_ma)
    ]
    
    aligned_long <- long_ma
    
    aligned_dates <- data$Date[
      long_period:nrow(data)
    ]
    
    # Verify alignment
    if (
      length(aligned_short) != length(aligned_long) ||
      length(aligned_short) != length(aligned_dates)
    ) {
      
      stop(
        "Moving averages could not be aligned correctly."
      )
      
    }
    
    # Identify valid numeric values
    valid_indices <- which(
      is.finite(aligned_short) &
        is.finite(aligned_long)
    )
    
    if (length(valid_indices) < 2) {
      
      return(data.frame(
        Date = as.Date(character()),
        SMA_Short = numeric(),
        SMA_Long = numeric(),
        Signal = character()
      ))
      
    }
    
    valid_short <- aligned_short[valid_indices]
    valid_long <- aligned_long[valid_indices]
    
    # Detect upward and downward crossovers
    upward_cross <- crossover(
      valid_short,
      valid_long
    )
    
    downward_cross <- crossunder(
      valid_short,
      valid_long
    )
    
    # Generate Buy, Sell, and Hold signals
    signals <- ifelse(
      upward_cross == "Up",
      "Buy",
      ifelse(
        downward_cross == "True",
        "Sell",
        "Hold"
      )
    )
    
    # Create trading signals data frame
    signal_data <- data.frame(
      Date = aligned_dates[valid_indices],
      SMA_Short = valid_short,
      SMA_Long = valid_long,
      Signal = signals
    )
    
    signal_data
    
  })
  
  
  # ==========================================================
  # 5.4 STOCK PRICE CHART
  # ==========================================================
  
  output$stock_chart <- renderPlotly({
    
    data <- filtered_data()
    
    signals <- trading_signals()
    
    req(nrow(data) > 0)
    
    # Match signal dates with stock price dates
    if (nrow(signals) > 0) {
      
      data$Signal <- signals$Signal[
        match(data$Date, signals$Date)
      ]
      
    } else {
      
      data$Signal <- NA_character_
      
    }
    
    # Line chart
    if (input$chart_type == "Line") {
      
      p <- plot_ly(
        data,
        x = ~Date,
        y = ~Adjusted,
        type = "scatter",
        mode = "lines",
        name = "Adjusted Price"
      )
      
    }
    
    # Area chart
    else if (input$chart_type == "Area") {
      
      p <- plot_ly(
        data,
        x = ~Date,
        y = ~Adjusted,
        type = "scatter",
        mode = "lines",
        fill = "tozeroy",
        name = "Adjusted Price"
      )
      
    }
    
    # Candlestick chart
    else {
      
      p <- plot_ly(
        data,
        x = ~Date,
        type = "candlestick",
        open = ~Open,
        high = ~High,
        low = ~Low,
        close = ~Close,
        name = "Stock Price"
      )
      
    }
    
    # Add Buy markers
    buy_data <- data[
      !is.na(data$Signal) &
        data$Signal == "Buy",
    ]
    
    if (nrow(buy_data) > 0) {
      
      buy_price <- if (input$chart_type == "Candlestick") {
        buy_data$Close
      } else {
        buy_data$Adjusted
      }
      
      p <- p %>%
        add_trace(
          data = buy_data,
          x = ~Date,
          y = buy_price,
          type = "scatter",
          mode = "markers",
          name = "Buy Signal",
          marker = list(
            symbol = "triangle-up",
            color = "green",
            size = 12
          )
        )
      
    }
    
    # Add Sell markers
    sell_data <- data[
      !is.na(data$Signal) &
        data$Signal == "Sell",
    ]
    
    if (nrow(sell_data) > 0) {
      
      sell_price <- if (input$chart_type == "Candlestick") {
        sell_data$Close
      } else {
        sell_data$Adjusted
      }
      
      p <- p %>%
        add_trace(
          data = sell_data,
          x = ~Date,
          y = sell_price,
          type = "scatter",
          mode = "markers",
          name = "Sell Signal",
          marker = list(
            symbol = "triangle-down",
            color = "red",
            size = 12
          )
        )
      
    }
    
    p %>%
      layout(
        title = paste(
          input$stock,
          "-",
          input$timeframe,
          "Stock Price"
        ),
        xaxis = list(
          title = "Date"
        ),
        yaxis = list(
          title = "Price"
        ),
        legend = list(
          orientation = "h",
          x = 0,
          y = -0.2
        )
      )
    
  })
  
  
  # ==========================================================
  # 5.5 TECHNICAL INDICATOR CHARTS
  # ==========================================================
  
  output$indicator_chart <- renderPlot({
    
    data <- filtered_data()
    
    req(nrow(data) > 0)
    
    price <- as.numeric(data$Adjusted)
    
    selected_indicators <- input$indicators
    
    short_period <- input$short_period
    long_period <- input$long_period
    
    validate(
      need(
        short_period >= 2 && long_period >= 2,
        "Moving average periods must be at least 2."
      ),
      need(
        short_period < long_period,
        "The short moving average period must be smaller than the long period."
      )
    )
    
    # Set up three indicator panels
    par(
      mfrow = c(3, 1),
      mar = c(3, 4, 3, 2)
    )
    
    # --------------------------------------------------------
    # PANEL 1: STOCK PRICE, SMA AND EMA
    # --------------------------------------------------------
    
    plot(
      data$Date,
      price,
      type = "l",
      col = "black",
      lwd = 2,
      main = paste(input$stock, "Price and Moving Averages"),
      xlab = "Date",
      ylab = "Adjusted Price"
    )
    
    if ("SMA" %in% selected_indicators) {
      
      short_sma <- as.numeric(
        sma(price, short_period)
      )
      
      long_sma <- as.numeric(
        sma(price, long_period)
      )
      
      # Align SMA values with their corresponding dates
      lines(
        tail(data$Date, length(short_sma)),
        short_sma,
        col = "blue",
        lwd = 2
      )
      
      lines(
        tail(data$Date, length(long_sma)),
        long_sma,
        col = "red",
        lwd = 2
      )
      
    }
    
    if ("EMA" %in% selected_indicators) {
      
      short_ema <- as.numeric(
        ema(price, short_period)
      )
      
      long_ema <- as.numeric(
        ema(price, long_period)
      )
      
      lines(
        tail(data$Date, length(short_ema)),
        short_ema,
        col = "darkgreen",
        lwd = 2,
        lty = 2
      )
      
      lines(
        tail(data$Date, length(long_ema)),
        long_ema,
        col = "orange",
        lwd = 2,
        lty = 2
      )
      
    }
    
    legend_labels <- "Adjusted Price"
    legend_colors <- "black"
    legend_types <- 1
    
    if ("SMA" %in% selected_indicators) {
      
      legend_labels <- c(
        legend_labels,
        paste("SMA", short_period),
        paste("SMA", long_period)
      )
      
      legend_colors <- c(
        legend_colors,
        "blue",
        "red"
      )
      
      legend_types <- c(
        legend_types,
        1,
        1
      )
      
    }
    
    if ("EMA" %in% selected_indicators) {
      
      legend_labels <- c(
        legend_labels,
        paste("EMA", short_period),
        paste("EMA", long_period)
      )
      
      legend_colors <- c(
        legend_colors,
        "darkgreen",
        "orange"
      )
      
      legend_types <- c(
        legend_types,
        2,
        2
      )
      
    }
    
    legend(
      "topleft",
      legend = legend_labels,
      col = legend_colors,
      lty = legend_types,
      cex = 0.7,
      bty = "n"
    )
    
    
    # --------------------------------------------------------
    # PANEL 2: RSI
    # --------------------------------------------------------
    
    if ("RSI" %in% selected_indicators) {
      
      rsi_values <- as.numeric(
        rsi(price, 14)
      )
      
      rsi_dates <- tail(
        data$Date,
        length(rsi_values)
      )
      
      plot(
        rsi_dates,
        rsi_values,
        type = "l",
        col = "purple",
        lwd = 2,
        ylim = c(0, 100),
        main = "Relative Strength Index (RSI)",
        xlab = "Date",
        ylab = "RSI"
      )
      
      abline(
        h = 70,
        col = "red",
        lty = 2
      )
      
      abline(
        h = 30,
        col = "green",
        lty = 2
      )
      
      legend(
        "topleft",
        legend = c(
          "RSI",
          "Overbought (70)",
          "Oversold (30)"
        ),
        col = c(
          "purple",
          "red",
          "green"
        ),
        lty = c(1, 2, 2),
        cex = 0.7,
        bty = "n"
      )
      
    } else {
      
      plot.new()
      
      title(
        main = "RSI Indicator Disabled"
      )
      
    }
    
    
    # --------------------------------------------------------
    # PANEL 3: MACD
    # --------------------------------------------------------
    
    if ("MACD" %in% selected_indicators) {
      
      macd_result <- macd(
        price,
        12,
        26,
        9
      )
      
      macd_line <- as.numeric(
        macd_result$macd_line
      )
      
      signal_line <- as.numeric(
        macd_result$signal_line
      )
      
      macd_dates <- tail(
        data$Date,
        length(macd_line)
      )
      
      signal_dates <- tail(
        data$Date,
        length(signal_line)
      )
      
      plot(
        macd_dates,
        macd_line,
        type = "l",
        col = "blue",
        lwd = 2,
        main = "Moving Average Convergence Divergence (MACD)",
        xlab = "Date",
        ylab = "MACD"
      )
      
      lines(
        signal_dates,
        signal_line,
        col = "red",
        lwd = 2
      )
      
      abline(
        h = 0,
        col = "gray",
        lty = 2
      )
      
      legend(
        "topleft",
        legend = c(
          "MACD Line",
          "Signal Line"
        ),
        col = c(
          "blue",
          "red"
        ),
        lty = 1,
        cex = 0.7,
        bty = "n"
      )
      
    } else {
      
      plot.new()
      
      title(
        main = "MACD Indicator Disabled"
      )
      
    }
    
  })
  
  
  # ==========================================================
  # 5.6 TRADING SIGNAL TABLE
  # ==========================================================
  
  output$signal_table <- renderTable({
    
    data <- filtered_data()
    
    signals <- trading_signals()
    
    if (nrow(signals) == 0) {
      
      return(
        data.frame(
          Message = "Not enough data to calculate trading signals."
        )
      )
      
    }
    
    # Get the latest available signal
    latest_signal <- tail(signals, 1)
    
    latest_date <- latest_signal$Date
    
    latest_price <- data$Adjusted[
      match(latest_date, data$Date)
    ]
    
    result <- data.frame(
      Date = format(latest_signal$Date, "%Y-%m-%d"),
      Adjusted_Price = round(latest_price, 2),
      Short_SMA = round(latest_signal$SMA_Short, 2),
      Long_SMA = round(latest_signal$SMA_Long, 2),
      Trading_Signal = latest_signal$Signal
    )
    
    result
    
  })
  
}


# ============================================================
# 6. RUN SHINY APPLICATION
# ============================================================

shinyApp(
  ui = ui,
  server = server
)
