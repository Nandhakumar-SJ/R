# Load necessary libraries
library(dplyr)        # For data manipulation
library(ggplot2)      # For data visualization
library(quantmod)     # For financial data and candlestick plotting
library(TTR)          # For technical indicators
library(forecast)     # For forecasting
library(tidyr)        # For data handling
library(lubridate)    # For date-time manipulation

# 1. Load the dataset and create OHLC (Open, High, Low, Close) summaries.
# Create a sequence for time intervals over multiple days
start_time <- as.POSIXct("2023-01-01 09:15")
end_time <- as.POSIXct("2023-01-03 15:30")  # Extend to 3 days
date_seq <- seq.POSIXt(from = start_time, to = end_time, by = "5 min")

# Generate random stock data to match the number of rows in date_seq
n <- length(date_seq)
data <- data.frame(
  DateTime = date_seq,
  Open = rnorm(n, mean = 100, sd = 1),
  High = rnorm(n, mean = 101, sd = 1),
  Low = rnorm(n, mean = 99, sd = 1),
  Close = rnorm(n, mean = 100, sd = 1)
)

# Create OHLC summaries (in this case, it's automatically OHLC due to 5-min intervals)
data_summary <- data

# 2. Plot candlestick charts for selected stocks using quantmod
chartSeries(xts(data_summary[, -1], order.by = data_summary$DateTime), type = "candlestick", name = "Nifty 100 Stock Data")

# 3. Compute technical indicators (SMA, EMA, RSI)
data_summary <- data_summary %>%
  mutate(SMA = SMA(Close, n = 20),               # Simple Moving Average
         EMA = EMA(Close, n = 20),               # Exponential Moving Average
         RSI = RSI(Close, n = 14))                # Relative Strength Index

# Remove rows with NA values caused by technical indicator calculations
data_summary <- na.omit(data_summary)

# Plot technical indicators (SMA, EMA, RSI)
ggplot(data_summary, aes(x = DateTime)) +
  geom_line(aes(y = Close, color = "Close Price")) +
  geom_line(aes(y = SMA, color = "SMA (20)")) +
  geom_line(aes(y = EMA, color = "EMA (20)")) +
  labs(title = "Technical Indicators for Nifty 100",
       x = "DateTime",
       y = "Price",
       color = "Legend") +
  theme_minimal()

# Plot RSI
ggplot(data_summary, aes(x = DateTime, y = RSI)) +
  geom_line(color = "blue") +
  labs(title = "Relative Strength Index (RSI)",
       x = "DateTime",
       y = "RSI") +
  theme_minimal()

# 4. Identify intraday volatility patterns across different stocks
data_summary <- data_summary %>%
  mutate(Volatility = (High - Low) / Open)

ggplot(data_summary, aes(x = DateTime, y = Volatility)) +
  geom_line(color = "red") +
  labs(title = "Intraday Volatility Patterns",
       x = "DateTime",
       y = "Volatility (%)") +
  theme_minimal()

# 5. Time-series decomposition to identify trend, seasonality, and noise
# Make sure we have enough data points for a valid decomposition
ts_data <- ts(data_summary$Close, frequency = 288)  # 288 (5-min intervals) per day

# Check if there are enough periods for decomposition
if (length(ts_data) > 1) {
  decomp <- decompose(ts_data)
  plot(decomp)
} else {
  print("Not enough data for time-series decomposition.")
}

# 6. Build ARIMA model to forecast short-term stock movement
if (length(ts_data) > 20) {  # Check if there are enough data points for ARIMA
  model <- auto.arima(ts_data)
  
  # Forecasting the next 10 time periods (50 minutes if each interval is 5 minutes)
  forecasted <- forecast(model, h = 10)
  
  # Plotting forecast results
  autoplot(forecasted) +
    labs(title = "ARIMA Forecast for Nifty 100 Stock",
         x = "Time",
         y = "Forecasted Close Price") +
    theme_minimal()
} else {
  print("Not enough data for ARIMA modeling.")
}

# 7. Interpret findings and discuss risks
# Note: In a real situation, you would interpret your findings here:
# You may consider the volatility seen in the stock, how technical indicators 
# like SMA and EMA can guide trading decisions, and the limitations of using highly 
# volatile data for decision-making as follows:

# Key Takeaways & Risks:
# - High-frequency trading data can provide valuable insights but also includes a lot of noise.
# - Technical indicators can help identify trends but may lag behind actual price movements.
# - Significant intraday volatility may indicate market reactions but can also result in misleading signals.
# - Forecasting with ARIMA models can be informative, but relies heavily on the quality and frequency of the data.
# - Investing based on high-frequency data may expose investors to higher risks, especially in unpredictable market conditions.

# Print the cleaned and summarized dataset
print(head(data_summary))
