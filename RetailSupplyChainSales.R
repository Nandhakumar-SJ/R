# Load necessary libraries
library(dplyr)  # for data manipulation
library(ggplot2) # for visualization

# Step 1: Create a sample retail dataset (Retained for context)
set.seed(123)
n <- 100

# Sample dataset creation
retail_data <- data.frame(
  Product = sample(c("Product A", "Product B", "Product C"), n, replace = TRUE),
  Region = sample(c("North", "South", "East", "West"), n, replace = TRUE),
  Month = sample(month.name, n, replace = TRUE),
  Sales = rnorm(n, mean = 1000, sd = 200)
)

# Introduce negative and NA sales for errors
retail_data$Sales[c(5, 15, 25)] <- c(-500, NA, -300)

# Step 2: Filter out irrelevant variables using select()
filtered_data <- retail_data %>%
  select(Product, Region, Month, Sales)

# Step 3: Filter out rows where sales are negative or NA
cleaned_data <- filtered_data %>%
  filter(!is.na(Sales) & Sales >= 0)

# Step 4: Detecting outliers using IQR method
Q1 <- quantile(cleaned_data$Sales, 0.25)
Q3 <- quantile(cleaned_data$Sales, 0.75)
IQR <- Q3 - Q1

# Define upper and lower bounds
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR

# Remove outliers
final_data <- cleaned_data %>%
  filter(Sales >= lower_bound & Sales <= upper_bound)

# Step 5: Draw a line chart of monthly sales before and after removing outliers
monthly_sales <- cleaned_data %>%
  group_by(Month) %>%
  summarise(Total_Sales = sum(Sales), .groups = "drop")

monthly_sales_no_outliers <- final_data %>%
  group_by(Month) %>%
  summarise(Total_Sales = sum(Sales), .groups = "drop")

# Line chart before removing outliers
ggplot(monthly_sales, aes(x = Month, y = Total_Sales)) +
  geom_line(color = "blue", linewidth = 1) + # use linewidth instead of size
  geom_point() +
  ggtitle("Monthly Sales (Including Outliers)") +
  xlab("Month") +
  ylab("Total Sales") +
  theme_minimal()

# Line chart after removing outliers
ggplot(monthly_sales_no_outliers, aes(x = Month, y = Total_Sales)) +
  geom_line(color = "red", linewidth = 1) + # use linewidth instead of size
  geom_point() +
  ggtitle("Monthly Sales (After Removing Outliers)") +
  xlab("Month") +
  ylab("Total Sales") +
  theme_minimal()

# Step 6: Visualizing regional sales trends by product category using facet_wrap()
region_product_sales <- final_data %>%
  group_by(Product, Region) %>%
  summarise(Total_Sales = sum(Sales), .groups = "drop")

ggplot(region_product_sales, aes(x = Region, y = Total_Sales, fill = Product)) +
  geom_bar(stat = "identity", position = "dodge") +
  facet_wrap(~ Product) +
  ggtitle("Regional Sales Trends by Product Category") +
  xlab("Region") +
  ylab("Total Sales") +
  theme_minimal()
