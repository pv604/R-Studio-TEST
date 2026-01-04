# EconConstraints and Ethnicity relationship with 95% confidence intervals
# 'EconConstraints'(dependent) for 'Ethnicity'(independent)

# install.packages("ggplot2")
# install.packages("readxl")

library(readxl)
data.frame <- read_excel("C:/Users/veles/Desktop/Practice_Excel_7_.xlsx")

library(dplyr) # For data manipulation

df <- data.frame

library(ggplot2)

# Calculate EconConstraints mean values for Ethnicity groups.
df %>%
  group_by(Ethnicity) %>%
  summarise(EconConstraints_means = mean(EconConstraints, na.rm = TRUE))

# Calculate EconConstraints means and confidence intervals for each Ethnicity group.
summary_df <- df %>%
  group_by(Ethnicity) %>%
  summarise(
    mean_value = mean(EconConstraints),
    lower_ci = t.test(EconConstraints)$conf.int[1],
    upper_ci = t.test(EconConstraints)$conf.int[2]
  )

# Generate the boxplot plot.
boxplot(EconConstraints ~ Ethnicity, data = df,
        xlab = "Ethnicity", ylab = "EconConstraints",
        main = "EconConstraints by Ethnicity")

# Generate the interval plot showing the EconConstraints mean of each Ethnicity group as a point,
# with vertical error bars representing the 95% confidence intervals around each mean.
ggplot(summary_df, aes(x = Ethnicity, y = mean_value, color = Ethnicity)) +
  geom_point(size = 4) + # Plot the means as points
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.2) + # Add confidence intervals as error bars
  labs(
    title = "EconConstraints by Ethnicity with 95% confidence intervals",
    x = "Ethnicity",
    y = "EconConstraints" ) + theme_minimal() # Apply a clean theme
