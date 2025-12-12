# Load necessary libraries
library(dplyr)        # For data manipulation
library(ggplot2)      # For data visualization
library(tidyr)        # For handling NA values

# Simulate example air quality dataset
# In practice, you would load your dataset here.
set.seed(123)
date_seq <- seq.Date(from = as.Date("2015-01-01"), to = as.Date("2020-12-31"), by = "1 day")
n <- length(date_seq)

data <- data.frame(
  Date = date_seq,
  PM2.5 = rnorm(n, mean = 50, sd = 30),
  PM10 = rnorm(n, mean = 80, sd = 40),
  Station_Address = sample(c("Station A", "Station B", "Station C"), size = n, replace = TRUE)
)

# Introduce some invalid values
data$PM2.5[c(1, 5, 10)] <- c(-20, NA, 2200)  # Negative, NA, and high value
data$PM10[c(3, 7)] <- c(-50, NA)

# 1. Filter rows with invalid pollutant values (negative, NA, or > 2000)
data <- data %>%
  filter(PM2.5 >= 0 & PM2.5 <= 2000, 
         PM10 >= 0 & PM10 <= 2000) %>%
  na.omit()  # Remove rows with NA values

# 2. Remove variables not relevant to analysis (e.g., station address strings)
data <- data %>%
  select(Date, PM2.5, PM10)  # Keep only relevant columns

# 3. Extract only polluted days (PM2.5 > 60 and PM10 > 100)
polluted_days <- data %>%
  filter(PM2.5 > 60, PM10 > 100)

# 4. Detect outliers for PM2.5 using boxplot stats and quantile-based trimming
# Using Boxplot stats approach
boxplot_stats <- boxplot(data$PM2.5, plot = FALSE)
outlier_values <- boxplot_stats$out

# Quantile-based trimming
Q1 <- quantile(data$PM2.5, 0.25)
Q3 <- quantile(data$PM2.5, 0.75)
IQR_value <- IQR(data$PM2.5)

data_trimmed <- data %>%
  filter(PM2.5 >= (Q1 - 1.5 * IQR_value) & PM2.5 <= (Q3 + 1.5 * IQR_value))

# 5. Plot daily mean PM2.5 levels using a smooth line plot
daily_mean <- data %>%
  group_by(Date) %>%
  summarise(Daily_Mean_PM2.5 = mean(PM2.5))

ggplot(daily_mean, aes(x = Date, y = Daily_Mean_PM2.5)) +
  geom_smooth(method = "loess", se = FALSE) +
  labs(title = "Daily Mean PM2.5 Levels (2015-2020)",
       x = "Date",
       y = "Mean PM2.5 (µg/m³)") +
  theme_minimal()

# 6. Simulate city data after filtering to match row counts
data$City <- sample(c("City A", "City B", "City C"), size = nrow(data), replace = TRUE)

# Visualization of PM2.5 patterns across cities
ggplot(data, aes(x = Date, y = PM2.5)) +
  geom_line() +
  facet_grid(~ City) +
  labs(title = "PM2.5 Levels Across Different Cities",
       x = "Date",
       y = "PM2.5 (µg/m³)") +
  theme_minimal()

# Print the cleaned and trimmed dataset summary
print(head(data_trimmed))
