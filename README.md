# Technical Analysis Using R

**Course:** BDA400 – Data Science Tools and Techniques  
**Assignment:** Assignment 5 – Technical Analysis Using R, Development Phase

## 1. Project Overview

This project implements nine technical analysis indicators using R programming. The indicators are commonly used in financial markets to analyze stock prices, identify trends, measure volatility, and generate trading signals.

The project analyzes five stocks:

- Apple (AAPL)
- Microsoft (MSFT)
- Alphabet (GOOGL)
- Amazon (AMZN)
- NVIDIA (NVDA)

Stock market data is downloaded using the `quantmod` package. The nine technical indicators are implemented using custom R functions rather than relying on pre-built technical indicator functions from the TTR package.

## 2. Technical Indicators

The project implements the following nine indicators:

| No. | Indicator | Description |
|---|---|---|
| 1 | Simple Moving Average (SMA) | Calculates the average price over a specified period. |
| 2 | Exponential Moving Average (EMA) | Calculates a moving average that gives more weight to recent prices. |
| 3 | Moving Average Convergence Divergence (MACD) | Measures momentum using short-term and long-term EMAs. |
| 4 | Standard Deviation | Measures price variability using population standard deviation. |
| 5 | Linear Regression | Calculates regression slope, intercept, and predicted values. |
| 6 | Relative Strength Index (RSI) | Measures the speed and magnitude of price movements. |
| 7 | Stochastic RSI (StochRSI) | Measures the position of RSI values relative to their minimum and maximum. |
| 8 | Crossover | Identifies upward and downward crossings between two data series. |
| 9 | Crossunder | Identifies downward crossings between two data series. |

## 3. Project Structure

```text
TechnicalAnalysis/
│
├── Assignment2/
│   ├── run_analysis.R
│   ├── stock_functions.R
│   └── portfolio.txt
│
├── Assignment5/
│   ├── sma.R
│   ├── test_sma.R
│   ├── ema.R
│   ├── test_ema.R
│   ├── macd.R
│   ├── test_macd.R
│   ├── stdev.R
│   ├── test_stdev.R
│   ├── linreg.R
│   ├── test_linreg.R
│   ├── rsi.R
│   ├── test_rsi.R
│   ├── stoch_rsi.R
│   ├── test_stoch_rsi.R
│   ├── crossover.R
│   ├── test_crossover.R
│   ├── crossunder.R
│   ├── test_crossunder.R
│   ├── run_assignment5.R
│   ├── portfolio.txt
│   │
│   └── output/
│       ├── AAPL_indicators.csv
│       ├── AAPL_price_chart.png
│       ├── MSFT_indicators.csv
│       ├── MSFT_price_chart.png
│       ├── GOOGL_indicators.csv
│       ├── GOOGL_price_chart.png
│       ├── AMZN_indicators.csv
│       ├── AMZN_price_chart.png
│       ├── NVDA_indicators.csv
│       └── NVDA_price_chart.png
│
└── README.md
```

## 4. Required R Packages

Install the required packages in RStudio:

```r
install.packages("quantmod")
install.packages("TTR")
install.packages("xts")
install.packages("zoo")
```

Load the packages when running the analysis:

```r
library(quantmod)
library(xts)
library(zoo)
```

The Assignment 2 stock-data functions also use TTR. The nine Assignment 5 indicators are implemented separately.

## 5. How to Run the Project

1. Clone or download this GitHub repository.
2. Open the `TechnicalAnalysis` project folder in RStudio.
3. Open the `Assignment5` folder.
4. Set `Assignment5` as the working directory using the RStudio Files panel.
5. Open `run_assignment5.R`.
6. Click **Source** to execute the complete analysis.

Alternatively, run the following command from the `Assignment5` working directory:

```r
source("run_assignment5.R")
```

The script loads stock market data, calculates all nine technical indicators, displays results in the Console, and generates CSV files and charts.

## 6. Output Files

The analysis generates two output files for each stock.

**CSV files**

Each CSV contains:

- Date
- Adjusted closing price
- SMA and EMA
- MACD, MACD signal, and histogram
- Population standard deviation
- Regression slope, intercept, and predicted values
- RSI
- StochRSI %K and %D
- Crossover signals
- Crossunder signals

**Charts**

Each stock chart displays its adjusted closing price and 20-day Simple Moving Average.

All generated files are saved in:

```text
Assignment5/output/
```

## 7. Testing and Validation

Each technical indicator has a separate R test script.

The functions were tested using sample numeric data and validation checks. The tests verify calculations, output lengths, signal generation, and relevant numerical conditions.

The main execution script was also run successfully for all five selected stocks.

## 8. Data Source

Historical stock market data is downloaded using the `quantmod` R package, which retrieves financial data from Yahoo Finance.

The analysis uses data beginning on January 1, 2024.

## 9. Author

**Student:** Mohamed Ould Sidi  
**Course:** BDA400 – Data Science Tools and Techniques  
**Project:** Assignment 5 – Technical Analysis Using R

## 10. GitHub Repository

[TechnicalAnalysis – GitHub Repository](https://github.com/MSidi22000/TechnicalAnalysis)

---

*This project was developed for academic purposes as part of the BDA400 course.*