library(readxl)
getwd()
setwd("C:/Users/indsa/Documents/")
install.packages('reshape2')
install.packages('ggplot2')
install.packages("readxl")
library(reshape2)
library(ggplot2)
library(readxl)


# Random Sampling - we selected a random sample of 100 from the original dataset from Kaggle
random_sample <- read_excel("random sample encoded.xlsx", sheet = "random sample")

# Box plots for categorical variables - using original dataset
eda_data = read_excel("EDA.xlsx", sheet = "EDA")

# Boxplot for season
boxplot(cnt ~ season, 
        data = eda_data, 
        main = "Bikeshare Rentals by Season",
        at = c(1,2,3,4),
        names = c("Winter", "Spring", "Summer", "Fall"),
        col = c("lightblue", "lightgreen", "khaki", "lightcoral"))

# Boxplot for month
boxplot(cnt ~ mnth, 
        data = eda_data, 
        main = "Bikeshare Rentals by Month",
        col = rep("lightblue", 12))

# Boxplot for holiday
boxplot(cnt ~ holiday, 
        data = eda_data, 
        main = "Bikeshare Rentals by Holiday",
        col = c("lightblue", "coral"),
        names = c("Not a Holiday", "Holiday"))

# Boxplot for weekday
boxplot(cnt ~ weekday, 
        data = eda_data, 
        main = "Bikeshare Rentals by Day of Week",
        at = c(1,2,3,4,5,6,7),
        names = c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"),
        col = rep("lightblue", 7))

# Boxplot for workingday
boxplot(cnt ~ workingday, 
        data = eda_data, 
        main = "Bikeshare Rentals by Working Day",
        names = c("Working Day", "Not a Working Day"),
        col = c("lightblue", "coral"))

# Boxplot for weather situation
boxplot(cnt ~ weathersit, 
        data = eda_data, 
        main = "Bikeshare Rentals by Weather Situation",
        at = c(1,2,3),
        names = c("Clear", "Cloudy", "Light Snow/Rain"),
        col = c("lightblue", "coral","grey"))

# Distribution plot for numeric features using the random sample
# Distribution plot for variable temp
hist(random_sample$temp, 
     col="lightblue",
     border="black",
     prob = TRUE,
     xlab = "temp",
     main = "Distribution for Variable Temperature")

lines(density(random_sample$temp),
      lwd = 2,
      col = "red")

# Distribution plot for variable temp
hist(random_sample$atemp, 
     col="lightblue",
     border="black",
     prob = TRUE,
     xlab = "Feels Like Temperature (atemp)",
     ylim = c(0, 0.35),
     main = "Distribution for Variable 'Feels Like' Temperature")

lines(density(random_sample$atemp),
      lwd = 2,
      col = "red")

# Distribution plot for variable hum
hist(random_sample$hum, 
     col="lightblue",
     border="black",
     prob = TRUE,
     xlab = "hum",
     main = "Distribution for Variable Humidity")

lines(density(random_sample$hum),
      lwd = 2,
      col = "red")

# Distribution plot for variable windspeed
hist(random_sample$windspeed, 
     col="lightblue",
     border="black",
     prob = TRUE,
     xlab = "windspeed",
     main = "Distribution for Variable Windspeed")

lines(density(random_sample$windspeed),
      lwd = 2,
      col = "red")

# Distribution plot for target variable cnt (count)
hist(random_sample$cnt, 
     col = "lightblue",
     border = "black",
     prob = TRUE,
     breaks = 20,  # <–– increases the number of bins
     xlab = "Count",
     main = "Distribution for Number of Bikeshare Rentals")

lines(density(random_sample$cnt),
      lwd = 2,
      col = "red")



install.packages("car")
library(car)
# Running Regression
model <- lm(cnt ~ ., data = random_sample)
summary(model)

# Calculate the VIF for each predictor variable in the model to detect multicollinearity
alias(model)
model_clean <- update(model, . ~ . - weekdayFri)
vif(model_clean)

# Create vector of VIF values
vif_values <- vif(model_clean) 
vif_values

# Create horizontal bar chart to display each VIF value
barplot(vif_values, main = "VIF Values", col = "lightblue", las = 2)

# Add vertical line at 5 as after 5 there is severe correlation 
abline(h = 5, lwd = 3, lty = 2)

# Extract the residuals
residuals <- residuals(model)

# Create the Normal QQ plot
qqnorm(residuals)
qqline(residuals, col = "lightblue")  # Add a reference line

# Extract the predicted values
predicted <- fitted(model)

# Create the plot
plot(predicted, residuals,
     xlab = "Predicted Values",
     ylab = "Residuals",
     main = "Predicted vs. Residuals Plot",
     pch = 16, col = "blue")
abline(h = 0, col = "coral")  # Add a horizontal line at y = 0

# Stepwise Selection 
library(olsrr)

ols_step_both_p(model, details = TRUE, pent = 0.1, prem = 0.1)


# Based on Stepwise selection: retain 8 Regressors

model8 <- lm(cnt ~  yr + seasonfall + weathersitC + weathersitB + seasonspring + 
                    mnthSept + seasonsummer + windspeed + hum + mnthOct + 
                    holiday + mnthJul + temp + mnthMar + mnthMay + 
                    weekdaySat + workingday + weekdayMon, 
                  data = random_sample)
summary(model8)

# Calculate the VIF for each predictor variable in the model to detect multicollinearity
vif(model8)

# Create vector of VIF values
vif_values <- vif(model8) 
vif_values

# Create horizontal bar chart to display each VIF value
barplot(vif_values, main = "VIF Values", col = "lightblue", las = 2)

# Extract the residuals
residuals8 <- residuals(model8)

# Create the Normal QQ plot
qqnorm(residuals8)
qqline(residuals8, col = "lightblue")  # Add a reference line

# Extract the predicted values
predicted <- fitted(model8)

# Create the plot
plot(predicted, residuals8,
     xlab = "Predicted Values",
     ylab = "Residuals",
     main = "Predicted vs. Residuals Plot",
     pch = 16, col = "blue")
abline(h = 0, col = "coral")  # Add a horizontal line at y = 0

# Studentize the residuals
studentized_residuals <- rstudent(model8)
# Extract the predicted values
fitted_values <- fitted(model8)

# Produce residual vs. fitted plot 
plot(fitted(model8), studentized_residuals, 
     xlab = "Predicted", ylab = "Residuals",
     main = "Predicted vs. R-student",
     col = "blue", pch = 16)
abline(h = 0, col = "red", lty = 2)  # Add a horizontal line at y = 0


# Cook’s D Bar Plot
ols_plot_cooksd_bar(model8)
cooksD <- cooks.distance(model8)
influential <- cooksD[(cooksD > (3 * mean(cooksD, na.rm = TRUE)))]
influential

# DFFITS
ols_plot_dffits(model8)
dffits_values <- dffits(model8)

n <- nrow(model8$model)
p <- length(coef(model8))

# Threshold
dffits_threshold <- 2 * sqrt(p / n)

# Identify influential points
influential_dffits <- which(abs(dffits_values) > dffits_threshold)

# Print influential observation indices
print(influential_dffits)

# Standardized Residual Chart
ols_plot_resid_stand(model8)

# Studentized Residuals vs Leverage Plot
ols_plot_resid_lev(model8)


# Calculate leverage (hat values) and studentized residuals
influence <- influence.measures(model8)
leverage <- influence$infmat[, "hat"]
student_resid <- rstudent(model8)

# Define thresholds

leverage_threshold <- 2 * p / n
outlier_threshold <- 2  # often used for studentized residuals

# Identify leverage points
leverage_points <- which(leverage > leverage_threshold)

# Identify outlier points
outlier_points <- which(abs(student_resid) > outlier_threshold)

# Identify both leverage & outlier points
both_points <- intersect(leverage_points, outlier_points)

# Output the indices
cat("Leverage points (index):\n")
print(leverage_points)

cat("\nOutlier points (index):\n")
print(outlier_points)

cat("\nPoints that are both leverage and outlier (index):\n")
print(both_points)


# LEVERAGE
hats <- as.data.frame(hatvalues(model8))
hats

# Refit the model after deleting the outliers and high leverage points
library(dplyr)

data3 <- random_sample %>%  filter(!row_number() %in% c(17, 26, 52, 69, 90, 105, 106, 150, 151, 185, 197, 203, 204, 239, 248, 249, 250, 251, 266, 283, 285, 286, 292, 302, 315, 320, 325, 326, 328, 340, 341, 360, 367, 381, 407, 416, 442, 443, 448, 449, 472, 478, 500, 514, 518, 519, 538, 546, 547, 551, 554, 555, 568, 569, 612, 618, 624, 627, 641, 646, 647, 666, 668, 669, 682, 692, 693, 694, 695, 722, 723, 724, 725, 726, 729))


model_final <- lm(cnt ~ yr + seasonfall + weathersitC + weathersitB + seasonspring + 
                    mnthSept + seasonsummer + windspeed + hum + mnthOct + 
                    holiday + mnthJul + temp + mnthMar + mnthMay + 
                    weekdaySat + workingday + weekdayMon, data = data3)
summary(model_final)

# Residual Analysis of the Final Model
plot(model_final)
par(mfrow = c(2, 2))
plot(model_final, which = 1)
plot(model_final, which = 2)
plot(model_final, which = 3)
plot(model_final, which = 5)

# Goodness of Fit Tests

library(nortest)
library(tseries)

ad.test(model_final$residuals)
jarque.bera.test(model_final$residuals)
# H0 - the model follows normal distribution. 
# High p-value, thus we fail to reject H0
# The model follows normal distribution according to these tests

# Define F-value, degrees of freedom, and probability level
df1 <- 16
df2 <- 639
alpha <- 0.05
f_value <- round(qf(1 - alpha, df1, df2),3)

# Define range of F-values
f_values <- seq(0, 5, length.out = 1000)

# Calculate F-distribution values
f_distribution <- df(f_values, df1, df2)

# Set plot window parameters to adjust the size
par(mar = c(5, 5, 4, 2))

# Plot F-distribution curve
plot(f_values, f_distribution, type = "l", xlab = "F-value", ylab = "Density", 
     main = "F-distribution with Rejection Region", ylim = c(0, 1.5))

# Add rejection region
abline(h = 0, col = "black", lwd = 2)
abline(v = f_value, col = "red", lwd = 2)
text(f_value + 0.1, 0.4, paste("F-value =", f_value), pos = 4, col = "red")
text(4, 0.2, paste("Rejection Region\n(α =", alpha, ")"), pos = 4, col = "blue")
polygon(c(f_values[f_values >= f_value], f_value, f_value), 
        c(f_distribution[f_values >= f_value], 0, f_distribution[1]), 
        col = rgb(0, 0, 1, alpha = 0.3))

# Add legend
legend("topright", legend = c("F-distribution", "Rejection Region", paste("F-value =", f_value)), 
       col = c("black", "blue", "red"), lty = c(1, NA, NA), lwd = c(1, NA, NA))
