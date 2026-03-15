earnings <- read.csv("data/BEPUF-2020-earnings.csv")
benefits <- read.csv("data/BEPUF-2020-benefits.csv")

# Preview data sets
head(earnings)
str(earnings)
summary(earnings)

head(benefits)
str(benefits)
summary(benefits)

length(unique(benefits$ID))-length(unique(earnings$ID))

# Why does benefits data set have 88,653 more IDs than earnings?
benefits_only <- benefits$ID[!benefits$ID %in% earnings$ID] # Confirm
no_earnings <- benefits[!benefits$ID %in% earnings$ID,]
table(no_earnings$BT) # No worker benefits

# Benefit type, age, sex distribution
install.packages("ggplot2")
install.packages("dplyr")
library("dplyr")
library("ggplot2")

table(benefits$BT)
prop.table(table(benefits$BT))

hist(2020-benefits$BY)
prop.table(table(benefits$SEX))
agesex <- benefits %>%
  mutate