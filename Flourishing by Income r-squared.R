# Flourishing by Income r-squared
# 'Flourishing'(dependent) for 'Income'(independent)

# install.packages("readxl")
library(readxl)
data.frame <- read_excel("C:/Users/veles/Desktop/Practice_Excel_4_.xlsx")

library(dplyr) # For data manipulation

data <- data.frame

# Fit the linear model for Flourishing by Income
model <- lm(Flourishing ~ Income, data = data)

# Extract the R-squared value
r_squared_value <- summary(model)$r.squared
print(r_squared_value)
