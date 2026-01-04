# Flourishing by Income regression with 
# Income to midpoints recoding & Missing values
# 'Flourishing'(dependent) for 'Income'(independent)
# Practice_Excel_5_.xlsx has rows with "Prefer not to answer" & "Don't know"

# install.packages("ggplot2")
# install.packages("readxl")

library(readxl)
data.frame <- read_excel("C:/Users/veles/Desktop/Practice_Excel_5_.xlsx")

library(dplyr) # For data manipulation

df <- data.frame

# Recode Income into numeric midpoints with missing values
df <- df %>%
  mutate(Income_midpoint = recode(df$Income,
                           "$19,999 or less" = 10000,
                           "$20,000 to $39,999" = 30000,
                           "$40,000 to $59,999" = 50000,
                           "$60,000 to $79,999" = 70000,
                           "$80,000 to $99,999" = 90000,
                           "$100,000 to $149,999" = 125000,
                           "$150,000 and over" = 200000,
                           "Prefer not to answer" = 98,
                           "Don’t know" = 99
                           ))

# Create new dataset with excluded rows where Income_midpoint is 98 or 99
df_no_98_or_99 <- df %>%
  filter(df$Income_midpoint != 98, df$Income_midpoint != 99)

# View(df_no_98_or_99)

# Fit the linear model for Flourishing by Income
model <- lm(Flourishing ~ Income_midpoint, data = df_no_98_or_99)

# Summarize the model
summary(model)

library(ggplot2)

# Create a Scatter Plot
plot(df_no_98_or_99$Income_midpoint, df_no_98_or_99$Flourishing,
     main = "Scatter Plot with Linear Regression Line",
     xlab = "Income($)",
     ylab = "Flourishing",
     pch = 16,
     col = "blue")

# Add the Regression Line
abline(model, col = "red", lwd = 2)

