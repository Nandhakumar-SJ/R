# Load necessary libraries
library(dplyr)        # For data manipulation
library(ggplot2)      # For data visualization
library(GGally)       # For scatterplot matrix
library(tidyr)        # For handling NA values

# Simulate example agricultural dataset ensuring equal lengths for all columns
set.seed(123)
n <- 100  # Number of samples
data <- data.frame(
  Yield = rnorm(n, mean = 20, sd = 5),
  Nitrogen = c(rnorm(n / 2, mean = 50, sd = 10), runif(n / 2, min = 0, max = 600)), # No NA values introduced
  Phosphorus = rnorm(n, mean = 30, sd = 5),
  OrganicMatter = c(rnorm(n / 2, mean = 5, sd = 1), rnorm(n / 2, mean = 0, sd = 1)), # To eliminate NA
  Rainfall = rnorm(n, mean = 100, sd = 20),
  Temperature = rnorm(n, mean = 25, sd = 4)
)

# Introduce random NA values in Nitrogen and Organic Matter
na_indices <- sample(1:n, size = 10)  # Randomly select indices for NA
data$Nitrogen[na_indices] <- NA
na_indices <- sample(1:n, size = 10)  # Randomly select different indices for NA
data$OrganicMatter[na_indices] <- NA

# 1. Remove rows where soil nitrogen (N), phosphorus (P), or organic matter values are NA.
data <- data %>%
  filter(!is.na(Nitrogen) & !is.na(Phosphorus) & !is.na(OrganicMatter))

# 2. Filter only crops with yield greater than zero
data <- data %>%
  filter(Yield > 0)

# 3. Detect unrealistic soil values (e.g., Nitrogen > 500) and remove them.
data <- data %>%
  filter(Nitrogen <= 500)

# 4. Using IQR to find outliers in rainfall and temperature
for (column in c("Rainfall", "Temperature")) {
  Q1 <- quantile(data[[column]], 0.25)
  Q3 <- quantile(data[[column]], 0.75)
  IQR_value <- IQR(data[[column]])
  
  # Filtering out outliers
  data <- data %>%
    filter(data[[column]] >= (Q1 - 1.5 * IQR_value) & 
             data[[column]] <= (Q3 + 1.5 * IQR_value))
}

# 5. Draw a scatterplot matrix to visualize relationships
ggpairs(data)

# 6. Use color-based scatterplots to study the effect of rainfall on yield
ggplot(data, aes(x = Rainfall, y = Yield, color = Rainfall)) +
  geom_point() +
  labs(title = "Effect of Rainfall on Crop Yield",
       x = "Rainfall (mm)",
       y = "Crop Yield (kg/ha)") +
  theme_minimal() +
  scale_color_gradient(low = "blue", high = "red")  # Color gradient for rainfall

# Print the cleaned dataset summary
print(head(data))
