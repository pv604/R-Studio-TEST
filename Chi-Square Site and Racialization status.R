# Chi-Square Test of Independence for Site and Racialization status
# This test determines if there is a significant association 
# between two categorical variables 'Site' and 'Racialization'.

library(readxl)
data.frame <- read_excel("C:/Users/veles/Desktop/Practice_Excel_7_.xlsx")

# Create a new data frame with only the 'Site' and 'Racialization' columns
dat <- data.frame[, c("Site", "Racialization")]
print(dat)

# Create a contingency table of the two variables Site and Racialization
# with the table() function: 
table(dat$Site, dat$Racialization)

library(ggplot2)

# Draw a barplot to visually represent the data:
ggplot(dat) +
  aes(x = Site, fill = Racialization) +
  geom_bar()

# If you prefer to visualize it in terms of proportions 
# (so that bars all have a height of 1, or 100%).
# This second barplot is particularly useful if there are 
# a different number of observations in each level of the variable 
# drawn on the x-axis because it allows to compare the two variables
# on the same ground:

ggplot(dat) +
  aes(x = Site, fill = Racialization) +
  geom_bar(position = "fill")

# If you prefer to have the bars next to each other:

ggplot(dat) +
  aes(x = Site, fill = Racialization) +
  geom_bar(position = "dodge")

# Perform the chi-square test of independence for a relationship 
# between the variables Site and Racialization. For this, 
# the chisq.test() function is used:

test <- chisq.test(table(dat$Site, dat$Racialization))
test

# Everything you need appeared in this output on the console:
  
# the title of the test,
# which variables have been used,
# the chi-square test statistic,
# the degrees of freedom and
# the p-value of the test.

# Use test$expected to find the expected frequencies:
test$expected

# NOTE: If the warning message such as
# "In chisq.test(table(dat$Site, dat$Racialization))
#  Chi-squared approximation may be incorrect"
# appears, it means that the smallest expected frequencies is 
# lower than 5. To avoid this issue, you can either gather 
# some levels (especially those with a small number of 
# observations) to increase the number of observations in 
# the subgroups, or use the Fisher’s exact test.
# The Fisher’s exact test does not require the assumption of 
# a minimum of 5 expected counts in the contingency table. 
# It can be applied in R thanks to the function fisher.test(). 
# This test is similar to the Chi-square test in terms of 
# hypothesis and interpretation of the results. 

