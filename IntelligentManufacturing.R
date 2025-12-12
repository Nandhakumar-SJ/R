# ------------ WITH DATASET ----------------#
# Load necessary libraries
library(dplyr)  # for data manipulation
library(ggplot2) # for visualization
library(readr) # for reading CSV files

# Step 1: Import the dataset
# Replace 'path_to_your_file.csv' with the actual file path
sensor_data <- read_csv('path_to_your_file.csv')

# Filter rows where any sensor value is missing
initial_dimensions <- dim(sensor_data)  # Store initial dimensions
cleaned_data <- sensor_data %>% 
  filter(complete.cases(.))

# Compare dimensions before and after cleaning
cleaned_dimensions <- dim(cleaned_data)
print(paste("Initial Dimensions: ", paste(initial_dimensions, collapse = " x ")))
print(paste("Cleaned Dimensions: ", paste(cleaned_dimensions, collapse = " x ")))

# Step 2: Remove columns with more than 20% missing values
threshold <- 0.2 * nrow(sensor_data)  # 20% of total rows

# Identify columns to remove
columns_to_remove <- colnames(sensor_data)[colSums(is.na(sensor_data)) > threshold]
cleaned_data <- cleaned_data %>%
  select(-all_of(columns_to_remove))

# Justification for removing columns:
# Columns with excessive missing data (over 20%) can introduce bias and reduce the reliability of analyses.

# Step 3: Filter for products with high error rates or abnormal sensor readings
# Assuming we have a predefined error threshold for sensor values
error_threshold <- 100  # Example error threshold (adjust as needed)

abnormal_products <- cleaned_data %>%
  filter(rowSums(. > error_threshold) > 0)

# Step 4: Outlier detection using Z-score and IQR method
# Calculate Z-scores
z_scores <- scale(cleaned_data[, sapply(cleaned_data, is.numeric)])  # Scale only numeric columns

# Define outliers based on Z-score (threshold generally set to 3)
z_outliers <- cleaned_data[rowSums(abs(z_scores) > 3) > 0, ]

# IQR method for outlier detection
Q1 <- apply(cleaned_data[, sapply(cleaned_data, is.numeric)], 2, quantile, 0.25, na.rm = TRUE)
Q3 <- apply(cleaned_data[, sapply(cleaned_data, is.numeric)], 2, quantile, 0.75, na.rm = TRUE)
IQR <- Q3 - Q1

# Define upper and lower bounds for IQR
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR

# Identify outliers based on IQR
iqr_outliers <- cleaned_data[rowSums(cleaned_data[, sapply(cleaned_data, is.numeric)] < lower_bound |
                                       cleaned_data[, sapply(cleaned_data, is.numeric)] > upper_bound) > 0, ]

# Step 5: Visualize outliers using boxplots for each sensor
numeric_cols <- cleaned_data[, sapply(cleaned_data, is.numeric)]
boxplot_data <- tidyr::pivot_longer(as.data.frame(numeric_cols), everything(), names_to = "Sensor", values_to = "Value")

ggplot(boxplot_data, aes(x = Sensor, y = Value)) +
  geom_boxplot() +
  ggtitle("Boxplots for Each Sensor") +
  xlab("Sensors") +
  ylab("Values") +
  theme_minimal()

# Step 6: Cleaned scatterplot of two key sensors
# Replace Sensor1 and Sensor2 with actual sensor names
ggplot(cleaned_data, aes(x = Sensor1, y = Sensor2)) + 
  geom_point() + 
  ggtitle("Scatterplot of Key Sensors") +
  xlab("Sensor 1") +
  ylab("Sensor 2") +
  theme_minimal()



# ------------- SYNTHETIC DATASET -------------- #
# Load necessary libraries
library(dplyr)  # for data manipulation
library(ggplot2) # for visualization
library(tidyr)  # for reshaping data
library(readr)  # for reading CSV files

# Step 1: Create a synthetic dataset
set.seed(123)  # for reproducibility
n <- 1000  # number of sensor readings

sensor_data <- data.frame(
  Sensor_ID = 1:n,
  Temperature = rnorm(n, mean = 75, sd = 10),  # Normally distributed temperature data
  Pressure = rnorm(n, mean = 30, sd = 5),      # Normally distributed pressure data
  Vibration = rnorm(n, mean = 0.5, sd = 0.1),  # Normally distributed vibration data
  Status = sample(c("Operational", "Error"), n, replace = TRUE),
  Time_Stamp = seq(from = as.POSIXct('2025-01-01 00:00'), 
                   to = as.POSIXct('2025-12-31 23:59'), 
                   length.out = n)
)

# Introduce some NA values for testing
sensor_data[sample(1:n, 100), "Temperature"] <- NA
sensor_data[sample(1:n, 50), "Pressure"] <- NA
sensor_data[sample(1:n, 150), "Vibration"] <- NA

# Step 2: Filter rows where any sensor value is missing
initial_dimensions <- dim(sensor_data)  # Store initial dimensions
cleaned_data <- sensor_data %>% 
  filter(complete.cases(.))

# Compare dimensions before and after cleaning
cleaned_dimensions <- dim(cleaned_data)
print(paste("Initial Dimensions: ", paste(initial_dimensions, collapse = " x ")))
print(paste("Cleaned Dimensions: ", paste(cleaned_dimensions, collapse = " x ")))

# Step 3: Remove columns with more than 20% missing values
threshold <- 0.2 * nrow(sensor_data)  # 20% of total rows

# Identify columns to remove
columns_to_remove <- colnames(sensor_data)[colSums(is.na(sensor_data)) > threshold]
cleaned_data <- cleaned_data %>%
  select(-all_of(columns_to_remove))

# Justification for removing columns:
# Keeping variables with excessive missing data (over 20%) could skew the analysis.

# Step 4: Filter for products with high error rates or abnormal sensor readings
# Assume high error reading threshold for temperature and pressure
temperature_threshold <- 90  # Example error threshold for temperature
pressure_threshold <- 35      # Example error threshold for pressure

abnormal_products <- cleaned_data %>%
  filter(Temperature > temperature_threshold | Pressure > pressure_threshold)

# Step 5: Outlier detection using Z-score and IQR method
# Calculate Z-scores
z_scores <- scale(cleaned_data[, sapply(cleaned_data, is.numeric)])  # Scale only numeric columns

# Define outliers based on Z-score (threshold generally set to 3)
z_outliers <- cleaned_data[rowSums(abs(z_scores) > 3) > 0, ]

# IQR method for outlier detection
Q1 <- apply(cleaned_data[, sapply(cleaned_data, is.numeric)], 2, quantile, 0.25, na.rm = TRUE)
Q3 <- apply(cleaned_data[, sapply(cleaned_data, is.numeric)], 2, quantile, 0.75, na.rm = TRUE)
IQR <- Q3 - Q1

# Define upper and lower bounds for IQR
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR

# Identify outliers based on IQR
iqr_outliers <- cleaned_data[rowSums(cleaned_data[, sapply(cleaned_data, is.numeric)] < lower_bound |
                                       cleaned_data[, sapply(cleaned_data, is.numeric)] > upper_bound) > 0, ]

# Summary of removed outliers
print(paste("Number of outliers removed using Z-score method: ", nrow(z_outliers)))
print(paste("Number of outliers removed using IQR method: ", nrow(iqr_outliers)))

# Step 6: Visualize outliers using boxplots for each sensor
numeric_cols <- cleaned_data[, sapply(cleaned_data, is.numeric)]
boxplot_data <- tidyr::pivot_longer(as.data.frame(numeric_cols), everything(), names_to = "Sensor", values_to = "Value")

ggplot(boxplot_data, aes(x = Sensor, y = Value)) +
  geom_boxplot() +
  ggtitle("Boxplots for Each Sensor") +
  xlab("Sensors") +
  ylab("Values") +
  theme_minimal()

# Step 7: Plot a cleaned scatterplot of two key sensors
# Let's use Temperature and Pressure as the key sensors for this example
ggplot(cleaned_data, aes(x = Temperature, y = Pressure)) + 
  geom_point(color = "blue", alpha = 0.5) +
  ggtitle("Scatterplot of Temperature vs. Pressure") +
  xlab("Temperature") +
  ylab("Pressure") +
  theme_minimal()
