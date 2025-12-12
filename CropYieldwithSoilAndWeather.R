# Load necessary libraries
library(dplyr)        # For data manipulation
library(ggplot2)      # For data visualization
library(corrplot)     # For correlation plots
library(randomForest)  # For random forest modeling
library(reshape2)     # For reshaping data for heatmaps
library(gridExtra)    # For arranging multiple plots

# 1. Load the dataset (replace with actual dataset path)
# data <- read.csv("path/to/your/crop_yield_data.csv")

# For now, let's create a synthetic dataset
set.seed(123)
n <- 100  # Number of samples
data <- data.frame(
  Rainfall = rnorm(n, mean = 100, sd = 20),      # Rainfall in mm
  Temperature = rnorm(n, mean = 25, sd = 5),      # Temperature in °C
  Nitrogen = rnorm(n, mean = 30, sd = 10),        # Nitrogen in kg/ha
  Phosphorus = rnorm(n, mean = 20, sd = 5),       # Phosphorus in kg/ha
  potassium = rnorm(n, mean = 15, sd = 5),        # Potassium in kg/ha
  Yield = rnorm(n, mean = 250, sd = 50)           # Crop yield in kg/ha
)

# Summarize soil properties, weather patterns, and crop yields
summary(data)

# 2. Visualize the impact of rainfall and temperature on yield
ggplot(data, aes(x = Rainfall, y = Yield)) +
  geom_point() +
  geom_smooth(method = "lm", color = "blue", se = FALSE) +
  labs(title = "Impact of Rainfall on Crop Yield",
       x = "Rainfall (mm)",
       y = "Crop Yield (kg/ha)") +
  theme_minimal()

ggplot(data, aes(x = Temperature, y = Yield)) +
  geom_point() +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(title = "Impact of Temperature on Crop Yield",
       x = "Temperature (°C)",
       y = "Crop Yield (kg/ha)") +
  theme_minimal()

# 3. Use correlation analysis
correlation_matrix <- cor(data)
corrplot(correlation_matrix, method = "circle", type = "upper", tl.cex = 0.7,
         title = "Correlation Matrix", mar = c(0.5, 0.5, 2, 0.5))

# 4. Build a multiple regression model to predict crop yield
model <- lm(Yield ~ Rainfall + Temperature + Nitrogen + Phosphorus + potassium, data = data)
summary(model)

# Predict the yield and calculate accuracy metrics
predictions <- predict(model, data)
residuals <- data$Yield - predictions
rmse <- sqrt(mean(residuals^2))
cat("Root Mean Squared Error (RMSE):", rmse, "\n") # RMSE value

# 5. Create a heatmap showing interaction effects
# Prepare data for heatmap
interaction_data <- data %>%
  group_by(Nitrogen, Phosphorus) %>%
  summarise(Yield = mean(Yield), .groups = 'drop') 

# Check that interaction_data is valid
if(nrow(interaction_data) > 0) {
  heatmap_data <- interaction_data %>%
    dcast(Nitrogen ~ Phosphorus, value.var = "Yield")
  
  # Ensure there are no missing values
  if(any(is.na(heatmap_data))) {
    heatmap_data[is.na(heatmap_data)] <- 0  # Replace NA with 0 for heatmap
  }
  
  # Convert to matrix
  heatmap_matrix <- as.matrix(heatmap_data[,-1])
  rownames(heatmap_matrix) <- heatmap_data$Nitrogen
  
  # Plot heatmap
  heatmap(heatmap_matrix, main = "Heatmap of Interaction Effects",
          xlab = "Phosphorus (kg/ha)", ylab = "Nitrogen (kg/ha)",
          Colv = NA, Rowv = NA, scale = "column", margins = c(5, 5))
} else {
  print("No data available for heatmap.")
}


# 6. Feature importance analysis using random forest
rf_model <- randomForest(Yield ~ Rainfall + Temperature + Nitrogen + Phosphorus + potassium, data = data, importance = TRUE)
importance_values <- importance(rf_model)

# Visualize variable contribution
varImpPlot(rf_model, main = "Variable Importance from Random Forest")

# 7. Recommend farming strategies based on EDA
# Note: Here, you would provide insights based on your analysis:
# - Increase nitrogen and phosphorus input where yields are low.
# - Optimize irrigation practices based on rainfall data to improve yield.
# - Monitor temperature variations closely since they are influential on yield effectiveness.

