# Load required libraries
library(olsrr)
library(ggplot2)

# Load the Diamonds dataset
data("diamonds")
head(diamonds)

# Subset the dataset for demonstration (e.g., first 1000 rows)
diamonds_subset <- diamonds[1:1000, ]

# Add synthetic outliers for demonstration
outliers <- data.frame(carat = c(5, 5.5, 6),
                       price = c(30000, 35000, 40000),
                       cut = c("Ideal", "Premium", "Good"),
                       color = c("E", "F", "G"),
                       clarity = c("VS1", "VS2", "SI1"),
                       depth = c(60, 61, 59),
                       table = c(58, 56, 57),
                       x = c(10, 11, 12),
                       y = c(10, 11, 12),
                       z = c(6, 6.5, 6.8))
diamonds_with_outliers <- rbind(diamonds_subset, outliers)


# Boxplots to detect outliers
par(mfrow = c(2, 2))
# Numerical columns for analysis
numeric_cols <- sapply(diamonds_with_outliers, is.numeric)

for (col in names(diamonds_with_outliers)[numeric_cols]) {
  boxplot(diamonds_with_outliers[[col]], 
          main = paste("Boxplot of", col), 
          ylab = col, col = "lightblue")
}

# Create regression model with outliers
model_with_outliers <- lm(price ~ carat + depth, data = diamonds_with_outliers)
summary(model_with_outliers)

# Scatterplot with regression line
par(mfrow = c(1, 2))
plot(diamonds_with_outliers$carat, diamonds_with_outliers$price,
     main = "Carat vs Price (With Outliers)",
     xlab = "Carat", ylab = "Price", col = "blue", pch = 19)
abline(lm(price ~ carat, data = diamonds_with_outliers), col = "red", lwd = 2)

# Remove outliers (using Cook's Distance)
cooksd <- cooks.distance(model_with_outliers)

threshold <- 4 / nrow(diamonds_with_outliers)
influential_points <- which(cooksd > threshold)

diamonds_cleaned <- diamonds_with_outliers[-influential_points, ]

# Refit regression model after outlier removal
model_cleaned <- lm(price ~ carat + depth, data = diamonds_cleaned)
summary(model_cleaned)

# Scatterplot WITHOUT outliers
plot(diamonds_cleaned$carat, diamonds_cleaned$price,
     main = "Carat vs Price (Without Outliers)",
     xlab = "Carat", ylab = "Price",
     col = "darkgreen", pch = 19)
abline(lm(price ~ carat, data = diamonds_cleaned), col = "red", lwd = 2)

# Recalculate Cook's Distance on cleaned data
cooksd_cleaned <- cooks.distance(model_cleaned)

# Define the threshold for cleaned data
threshold_cleaned <- 4 / nrow(diamonds_cleaned)

# Bar Plot of Cook's Distance WITHOUT Outliers
ggplot(data = data.frame(Obs = 1:length(cooksd_cleaned), CookD = cooksd_cleaned), 
       aes(x = Obs, y = CookD)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  geom_hline(yintercept = threshold_cleaned, linetype = "dashed", color = "blue") +
  labs(title = "Cook's Distance Bar Plot (Without Outliers)", 
       x = "Observation", y = "Cook's Distance") +
  theme_minimal()

# Residuals diagnostics
par(mfrow = c(2, 2))
std_residuals <- rstandard(model_with_outliers)  # Standardized residuals
stud_residuals <- rstudent(model_with_outliers)  # Studentized residuals

# Boxplot of residuals
boxplot(model_with_outliers$residuals, 
        main = "Boxplot of Residuals (With Outliers)", 
        ylab = "Residuals")
# Histogram of studentized residuals
hist(stud_residuals, 
     main = "Histogram of Studentized Residuals", 
     xlab = "Studentized Residuals", breaks = 20, col = "lightblue")
# Density plot
plot(density(stud_residuals), 
     main = "Density of Studentized Residuals", 
     xlab = "Studentized Residuals")
# QQ Plot
qqnorm(stud_residuals, main = "QQ Plot of Studentized Residuals")
qqline(stud_residuals, col = "red")

# Cook's Distance
ols_plot_cooksd_bar(model_with_outliers)
ols_plot_cooksd_chart(model_with_outliers)

# DFBETAS
ols_plot_dfbetas(model_with_outliers)

# DFFITS
ols_plot_dffits(model_with_outliers)

# Leverage values
leverage <- hatvalues(model_with_outliers)
plot(leverage, type = "h", 
     main = "Leverage Values", 
     xlab = "Observation", ylab = "Leverage")
abline(h = 2 * mean(leverage), col = "red", lty = 2)

# Influence measures
influence_measures <- influence.measures(model_with_outliers)
summary(influence_measures)

# Reset plotting layout
dev.off()

