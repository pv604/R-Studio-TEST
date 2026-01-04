# Income and Ethnicity relatinship with 95% confidence interval
# 'Income'(dependent) for 'Ethnicity'(independent)

# install.packages("ggplot2")
# install.packages("readxl")

library(readxl)
data.frame <- read_excel("C:/Users/veles/Desktop/Practice_Excel_6_.xlsx")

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

library(ggplot2)

# Calculate Income mean values for Ethnicity groups.
df %>%
  group_by(Ethnicity) %>%
  summarise(Income_means = mean(Income_midpoint, na.rm = TRUE))

# Calculate Income_midpoint means and confidence intervals for each Ethnicity group.
summary_df <- df %>%
  group_by(Ethnicity) %>%
  summarise(
    mean_value = mean(Income_midpoint),
    lower_ci = t.test(Income_midpoint)$conf.int[1],
    upper_ci = t.test(Income_midpoint)$conf.int[2]
  )

# Generate the boxplot plot.
boxplot(Income_midpoint ~ Ethnicity, data = df,
        xlab = "Ethnicity", ylab = "Income mean($)",
        main = "Income by Ethnicity")

# Generate the interval plot showing the Income_midpoint mean of each Ethnicity group as a point,
# with vertical error bars representing the 95% confidence interval around each mean.
ggplot(summary_df, aes(x = Ethnicity, y = mean_value, color = Ethnicity)) +
  geom_point(size = 4) + # Plot the means as points
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.2) + # Add confidence intervals as error bars
  labs(
    title = "Income by Ethnicity with 95% confidence intervals",
    x = "Ethnicity",
    y = "Income Means($)" ) + theme_minimal() # Apply a clean theme

