# Created folders
# folders <- c("scripts", "output")
# lapply(folders, dir.create)
# file.create("scripts/01_data_exploration.R")
# file.edit("scripts/01_data_exploration.R")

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
install.packages("rlang")
install.packages("ggplot2")
install.packages("dplyr")
library("dplyr")
library("ggplot2")

table(benefits$BT)
prop.table(table(benefits$BT))

hist(2020-benefits$BY)
prop.table(table(benefits$SEX))
age_sex_table <- benefits %>%
  mutate(AGE = 2020-BY) %>%
  group_by(AGE, SEX) %>%
  summarise(count = n(), .groups = "drop") %>%
  tidyr::pivot_wider(
    names_from = SEX,
    values_from = count)
head(age_sex_table)

age_sex_long <- age_sex_table %>% tidyr::pivot_longer(
  cols = c(F, M),
  names_to = "sex",
  values_to = "count")

ggplot(data = age_sex_long, aes(x = AGE, y = count, color = sex)) +
  geom_col(position = "dodge") +
  theme_minimal()
ggsave("age_sex_dist.png", path = "output")

# Preliminary benefits analysis
ggplot(benefits, aes(BT, MBC)) +
  geom_boxplot() +
  scale_x_discrete(
    labels = c("A" = "Worker",
                 "B" = "Spouse", 
                 "C" = "Child", 
                 "D" = "Widow(er)", 
                 "E" = "Mother/Father",
                 "F" = "Disabled Widow(er)")
  ) +
  theme_minimal()
ggsave("benefits_boxplot.png", path = "output")

mean(benefits$MBC[benefits$BT == "A"], na.rm = TRUE)
quantile(benefits$MBC[benefits$BT == "A"],
         probs = c(0.10, 0.50, 0.90),
         na.rm = TRUE)

# Preliminary earnings analysis
earnings %>%
  filter(ID == 1) %>%
  arrange(YEAR)

hist(earnings$EARNINGS)

aggregate(earnings, by = list(earnings$ID), FUN = mean) # Gives mean AGE, YEAR, and EARNINGS
earnings_high35 <- earnings %>%
  group_by(ID) %>%
  slice_max(order_by = EARNINGS, n = 35) %>% # Keep top 35 years
  summarise(
    high35_total = sum(EARNINGS),
    high35_avg = sum(EARNINGS)/35,
    years_used = n(),
    .groups = "drop")
head(earnings_high35)

hist(earnings_high35$high35_avg)

# high35_avg values seem low
# 1. What are their ages?
benefits %>%
  filter(ID %in% c(1, 2, 3, 4, 5, 6)) %>%
  mutate(age = 2020 - BY) %>%
  select(ID, BY, age, BT, MBC)

# 2. What years did they work?
earnings %>%
  filter(ID == 3) %>%  # The one with 35 years
  summarise(
    first_year = min(YEAR),
    last_year = max(YEAR),
    median_earnings = median(EARNINGS)
  )

# 3. Are there higher earners in the data?
earnings_high35 %>%
  arrange(desc(high35_avg)) %>%
  head(20)

# Calculate AIME
# First load AWI
awi <- read.csv("data/ssa_awi.csv")

# Need to:
# 1. index annual earnings for worker beneficiaries; 
# EARNINGS_year * awi_yearturns60/awi_year, where awi_yearturns60 = BY + 60
# 
# 2. 


# Merge data sets
# left_join(benefits, earnings_high35, by = "ID")
