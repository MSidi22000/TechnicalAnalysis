# BDA400 – Assignment 6: Technical Analysis Using R

## Project Overview

This project develops an interactive stock portfolio dashboard using R and Shiny. It applies technical analysis indicators to stock market data retrieved from Yahoo Finance and presents the results through interactive visualizations.

## Objectives

- Retrieve stock market data from Yahoo Finance.
- Visualize stock prices using Line, Area, and Candlestick charts.
- Support Daily, Weekly, and Monthly timeframes.
- Calculate and display technical indicators.
- Allow users to dynamically enable or disable indicators.
- Generate Buy, Sell, and Hold trading signals.
- Annotate trading signals on stock price charts.

## Stocks Included

The dashboard supports the following five stocks:

- Apple (AAPL)
- Microsoft (MSFT)
- Alphabet (GOOGL)
- Amazon (AMZN)
- NVIDIA (NVDA)

## Technical Indicators

The dashboard includes:

- Simple Moving Average (SMA)
- Exponential Moving Average (EMA)
- Relative Strength Index (RSI)
- Moving Average Convergence Divergence (MACD)

## Trading Strategy

The dashboard uses moving-average crossovers to identify potential trading signals:

- **Buy:** The short-term SMA crosses above the long-term SMA.
- **Sell:** The short-term SMA crosses below the long-term SMA.
- **Hold:** No new crossover signal is detected.

Green upward triangles represent Buy signals, while red downward triangles represent Sell signals.

## Project Structure

```text
Assignment6/
├── app.R
├── README.md
├── screenshots/
└── output/
```

The application also uses custom functions developed in the earlier assignments.

## Required R Packages

- shiny
- ggplot2
- quantmod
- TTR
- xts
- zoo
- plotly

## How to Run the Application

1. Open the project in RStudio.
2. Set the working directory to the `Assignment6` folder.
3. Ensure the Assignment 2 and Assignment 5 function files are available in their expected folders.
4. Install any missing R packages.
5. Open `app.R`.
6. Click **Run App**.

## Dashboard Features

Users can:

1. Select a stock from the portfolio.
2. Choose a date range.
3. Select a Daily, Weekly, or Monthly timeframe.
4. Choose Line, Area, or Candlestick visualization.
5. Enable or disable technical indicators.
6. Change short-term and long-term moving-average periods.
7. View Buy, Sell, and Hold signals.

## Testing

The dashboard was tested using all five supported stocks:

- AAPL
- MSFT
- GOOGL
- AMZN
- NVDA

Line, Area, and Candlestick chart types were tested. Technical indicators, trading signals, and chart annotations were also tested.

## Author

**Mohamed Ould Sidi**

Course: BDA400 – Data Science Tools and Techniques

Assignment: 6 – Technical Analysis Using R, Visualization Phase

## GitHub Repository

[TechnicalAnalysis – GitHub](https://github.com/MSidi22000/TechnicalAnalysis)