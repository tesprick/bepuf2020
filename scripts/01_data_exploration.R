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
  mutateagesex <- benefits %>%agesex <- benefits %>%  mutateage_sex_table <- benefits %>%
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
