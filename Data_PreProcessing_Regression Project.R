

#SETTING WORK DIRECTORY

setwd("/Users/kushal/Desktop/Assignments/Applied Regression/project_bike/")


install.packages("readxl")
install.packages("dplyr")     # Run this only once if not already installed
install.packages("tidyverse") # (Optional) includes dplyr and tidyr
# Install if not already installed
install.packages("writexl")
install.packages("openxlsx")  # Run only once


library(readxl)
library(dplyr)
library(tidyr)

# Step 1: Load the data
lstc <- read_excel("day.xlsx", sheet = "day")

# Step 2: Convert variables to proper factor with correct levels and labels
lstc <- lstc %>%
  mutate(
    season = factor(season, levels = 1:4, labels = c("season_winter", "season_spring", "season_summer", "season_fall")),
    mnth = factor(mnth, levels = 1:12, labels = c("mnth_Jan", "mnth_Feb", "mnth_Mar", "mnth_Apr", "mnth_May", "mnth_Jun", "mnth_Jul", "mnth_Aug", "mnth_Sept", "mnth_Oct", "mnth_Nov", "mnth_Dec")),
    weekday = factor(weekday, levels = 0:6, labels = c("weekday_Sun", "weekday_Mon", "weekday_Tues", "weekday_Wed", "weekday_Thurs", "weekday_Fri", "weekday_Sat")),
    weathersit = factor(weathersit, levels = 1:3, labels = c("weathersit_A", "weathersit_B", "weathersit_C"))
  )

# Step 3: Select numeric and binary variables
lstc_numeric <- lstc %>%
  select(-instant, -dteday, -casual, -registered, -season, -mnth, -weekday, -weathersit)

# Step 4: Create dummy variables (drops first level automatically)
dummies <- model.matrix(~ season + mnth + weekday + weathersit, data = lstc)
dummies <- dummies[, -1]  # drop intercept

# Step 5: Combine numeric + dummy variables
lstc_encoded <- cbind(lstc_numeric, dummies)

# Load the package
library(writexl)



cols_to_scale <- c("temp", "atemp", "hum", "windspeed")

lstc_scaled <- lstc_encoded
lstc_scaled[cols_to_scale] <- scale(lstc_scaled[cols_to_scale])

# Install and load openxlsx
library(openxlsx)

# Create a new workbook
wb <- createWorkbook()

# Add a sheet named "random sample"
addWorksheet(wb, "random sample")

# Write the sample data to that sheet
writeData(wb, "random sample", lstc_scaled)

# Save the workbook
saveWorkbook(wb, "random sample encoded.xlsx", overwrite = TRUE)

########################################################################

lstc1 <- read_excel("day.xlsx", sheet = "day")
head(lstc1)
# Filter the specified columns from the original lstc
eda_data <- lstc1 %>%
  select(season, yr, mnth, holiday, weekday, workingday, weathersit, temp, atemp, hum, windspeed, cnt)


# Create workbook
wb <- createWorkbook()

# Add EDA sheet
addWorksheet(wb, "EDA")

# Write filtered data
writeData(wb, sheet = "EDA", eda_data)

# Save to file
saveWorkbook(wb, "EDA.xlsx", overwrite = TRUE)


