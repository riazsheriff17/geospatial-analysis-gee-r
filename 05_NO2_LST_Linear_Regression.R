# =============================================================================
# Script   : 05 - Relationship between NO2 and land surface temperature
# Author   : Riaz Sheriff (georiaz17@gmail.com)
# Affil.   : Ecoinformatics Lab, Ashoka Trust for Research in Ecology and the Environment (ATREE), India
# Language : R (ggplot2)
# Project  : Engineering Reports (2025), https://doi.org/10.1002/eng2.70436
# 
# Purpose  : Tests how strongly nitrogen dioxide levels are related to land surface
#            temperature across Chennai, using values extracted from the
#            satellite layers (script 04).
# Input    : CSV with two columns: mean NO2 and mean LST for one year
# Output   : Scatter plot with a linear trend line and R-squared value
# Steps    : 1) read the data and remove missing values
#            2) calculate R-squared  3) plot points with a fitted linear trend
# =============================================================================

# Load necessary library
library(ggplot2)

# Read the CSV file
data <- read.csv("E:/Chennai Pollution/Chennai/Scatterplots/No2 with LST/2019.csv")

# Check for missing values
missing_values <- sum(!complete.cases(data))

if(missing_values > 0) {
  # Handle missing values
  data <- na.omit(data)  # Remove rows with missing values
}

# Rename columns for convenience (only 2 columns)
colnames(data) <- c("Mean_No2_2019", "Mean_LST_2019")

# Calculate correlation coefficient
correlation <- cor(data$Mean_No2_2019, data$Mean_LST_2019)^2

# Set limits for the plot
x_limits <- c(min(data$Mean_No2_2019), max(data$Mean_No2_2019))  # Set based on your data range
y_limits <- c(min(data$Mean_LST_2019), max(data$Mean_LST_2019))  # Set based on your data range

# Create scatter plot with limits
p <- ggplot(data, aes(x = Mean_No2_2019, y = Mean_LST_2019)) +
  geom_point() +  # Add points
  geom_smooth(method = "lm", se = FALSE, color = "blue") +  # Add linear trendline
  labs(x = "Mean NO2 2019 (mol/m^2)", y = "Mean LST 2019", 
       title = paste("Scatter Plot with Linear Trendline", "\n", "R² =", round(correlation, 5))) +
  xlim(x_limits) +  # Set x-axis limits
  ylim(y_limits) +  # Set y-axis limits
  theme_minimal(base_size = 15) +  # Minimal theme
  theme(
    text = element_text(face = "bold")  # Bold text
  )

# Print the plot
print(p)
