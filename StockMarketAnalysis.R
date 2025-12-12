# Load necessary libraries
library(dplyr)      # For data manipulation
library(ggplot2)    # For data visualization
library(tidyr)      # For handling NA values
library(quantmod)   # For financial data and candlestick plotting

# Simulating some example high-frequency trading data
# In practice, you would load your dataset here.
set.seed(123)
date_seq <- seq.POSIXt(from = as.POSIXct("2025-12-12 09:00"), 
                       to = as.POSIXct("2025-12-12 16:00"), by = "1 min")
data <- data.frame(DateTime = date_seq,
                   Open = rnorm(length(date_seq), mean = 100, sd = 2),
                   High = rnorm(length(date_seq), mean = 102, sd = 2),
                   Low = rnorm(length(date_seq), mean = 98, sd = 2),
                   Close = rnorm(length(date_seq), mean = 100, sd = 2),
                   Volume = sample(100:1000, length(date_seq), replace = TRUE))

# 1. Filter only trading hours (9:15 AM – 3:30 PM)
data <- data %>%
  filter(format(DateTime, "%H:%M") >= "09:15" & format(DateTime, "%H:%M") <= "15:30")

# 2. Remove rows with NA values in Open, High, Low, Close columns
data <- na.omit(data)

# 3. Use IQR to remove abnormal spikes in high-frequency prices
# Calculating IQR for 'Open', 'High', 'Low', 'Close'
for (column in c("Open", "High", "Low", "Close")) {
  Q1 <- quantile(data[[column]], 0.25)
  Q3 <- quantile(data[[column]], 0.75)
  IQR_value <- IQR(data[[column]])
  
  # Filtering out outliers that are beyond 1.5 * IQR
  data <- data %>%
    filter(data[[column]] >= (Q1 - 1.5 * IQR_value) & 
             data[[column]] <= (Q3 + 1.5 * IQR_value))
}

# 4. Select only key variables (Open, Close, Volume) for trend analysis
data <- data %>%
  select(DateTime, Open, Close, Volume)

# 5. Plot candlestick charts before and after outlier removal

# For the original data (with outliers)
original_data <- data.frame(DateTime = date_seq,
                            Open = rnorm(length(date_seq), mean = 100, sd = 2),
                            High = rnorm(length(date_seq), mean = 102, sd = 2),
                            Low = rnorm(length(date_seq), mean = 98, sd = 2),
                            Close = rnorm(length(date_seq), mean = 100, sd = 2))

# Filter original data as before to get initial trading hours
original_data <- original_data %>%
  filter(format(DateTime, "%H:%M") >= "09:15" & format(DateTime, "%H:%M") <= "15:30")

# Create candlestick charts
par(mfrow = c(1, 2)) # Setting up the plotting area

# Before outlier removal
plot.xts(as.xts(original_data[, -1], order.by = original_data$DateTime),
         main = "Candlestick Chart: Original Data")

# After outlier removal
plot.xts(as.xts(data[, -1], order.by = data$DateTime),
         main = "Candlestick Chart: After Outlier Removal")

# Reset plot area
par(mfrow = c(1, 1))

# 6. Create a multi-line plot comparing open and close price trends
ggplot(data, aes(x = DateTime)) +
  geom_line(aes(y = Open, color = "Open Price")) +
  geom_line(aes(y = Close, color = "Close Price")) +
  labs(title = "Open and Close Price Trends",
       x = "Time",
       y = "Price") +
  scale_color_manual(values = c("Open Price" = "blue", "Close Price" = "red")) +
  theme_minimal()

# Print a summary of the cleaned dataset
print(head(data))
