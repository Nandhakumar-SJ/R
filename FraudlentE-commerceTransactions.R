# Load necessary libraries
library(dplyr)  # for data manipulation
library(ggplot2) # for visualization
library(lubridate) # for handling date-time objects

# Step 1: Create a sample e-commerce transaction dataset
set.seed(123)  # for reproducibility
n <- 1000  # number of transactions

# Sample dataset creation
transaction_data <- data.frame(
  Transaction_ID = 1:n,
  Age = sample(18:70, n, replace = TRUE),
  Transaction_Amount = rnorm(n, mean = 200, sd = 50),  # Normally distributed amounts
  Device = sample(c("Mobile", "Desktop", "Tablet"), n, replace = TRUE),
  Date_Time = as.POSIXct(sample(seq(from = as.POSIXct('2025-01-01 00:00'), 
                                    to = as.POSIXct('2025-12-31 23:59'), 
                                    by = "min"), n))
)

# Introduce some NA values for testing
transaction_data[sample(1:n, 50), "Age"] <- NA
transaction_data[sample(1:n, 50), "Transaction_Amount"] <- NA
transaction_data[sample(1:n, 50), "Device"] <- NA

# Step 2: Filter for potential fraud - transactions above the 95th percentile
threshold <- quantile(transaction_data$Transaction_Amount, 0.95, na.rm = TRUE)
potential_fraud <- transaction_data %>%
  filter(Transaction_Amount > threshold)

# View potential fraud transactions
print(potential_fraud)

# Step 3: Remove rows with missing values in Age, Transaction_Amount, or Device
cleaned_data <- transaction_data %>%
  filter(!is.na(Age) & !is.na(Transaction_Amount) & !is.na(Device))

# Step 4: Extract transactions occurring during night hours (1 AM–5 AM)
night_transactions <- cleaned_data %>%
  filter(hour(Date_Time) >= 1 & hour(Date_Time) < 5)

# Visualize frequency of night transactions
ggplot(night_transactions, aes(x = Date_Time)) +
  geom_histogram(binwidth = 3600, fill = "blue", color = "white") +
  ggtitle("Frequency of Transactions Occurring During Night Hours (1 AM - 5 AM)") +
  xlab("Time") +
  ylab("Frequency") +
  theme_minimal()

# Step 5: Use IQR to detect unusually high-value purchases
Q1 <- quantile(cleaned_data$Transaction_Amount, 0.25)
Q3 <- quantile(cleaned_data$Transaction_Amount, 0.75)
IQR <- Q3 - Q1

# Define upper bound for outliers
upper_bound <- Q3 + 1.5 * IQR

# Remove high-value purchases (outliers)
high_value_outliers <- cleaned_data %>%
  filter(Transaction_Amount > upper_bound)

# Visualize using a boxplot
ggplot(cleaned_data, aes(x = "", y = Transaction_Amount)) +
  geom_boxplot() +
  ggtitle("Boxplot of Transaction Amounts") +
  ylab("Transaction Amount") +
  theme_minimal()

# Step 6: Create bar charts comparing fraud cases across device types
fraud_cases <- potential_fraud %>%
  group_by(Device) %>%
  summarise(Fraud_Count = n(), .groups = "drop")

ggplot(fraud_cases, aes(x = Device, y = Fraud_Count, fill = Device)) +
  geom_bar(stat = "identity") +
  ggtitle("Fraud Cases Across Device Types") +
  xlab("Device Type") +
  ylab("Number of Fraud Cases") +
  theme_minimal()

# Step 7: Generate a density plot for transaction amounts (clean vs. unclean data)
# Filter out non-finite values for the density plot
transaction_data_cleaned <- transaction_data %>% 
  filter(is.finite(Transaction_Amount))

cleaned_data_filtered <- cleaned_data %>% 
  filter(is.finite(Transaction_Amount))

ggplot() +
  geom_density(data = transaction_data_cleaned, aes(x = Transaction_Amount, fill = "Unclean Data"), alpha = 0.5) +
  geom_density(data = cleaned_data_filtered, aes(x = Transaction_Amount, fill = "Clean Data"), alpha = 0.5) +
  ggtitle("Density Plot for Transaction Amounts (Clean vs. Unclean Data)") +
  xlab("Transaction Amount") +
  ylab("Density") +
  scale_fill_manual(name = "Data Type", values = c("Unclean Data" = "red", "Clean Data" = "green")) +
  theme_minimal()

