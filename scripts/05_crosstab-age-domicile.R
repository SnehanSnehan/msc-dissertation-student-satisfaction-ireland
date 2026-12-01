# 05_crosstab-age-domicile.R
# check if age is acting as a proxy
# for international status
# if age and domicile are strongly associated, we need to know this
# before building regression models

library(tidyverse)

# load the cleaned data including the Masters Taught subset
source("scripts/02_clean-data.R")

# --- Step 1: simple cross-tabulation ---
# count how many students fall into each combination of
# age group and domicile group
# this is the raw numbers table
age_domicile_counts <- mt_data |>
  count(domicile_group, age_group)

print(as.data.frame(age_domicile_counts))

# --- Step 2: convert to percentages WITHIN each domicile group ---
# we want to know: of all international students, what % are older?
# of all Irish students, what % are older?
# this makes the comparison fair regardless of group size
age_domicile_pct <- mt_data |>
  count(domicile_group, age_group) |>
  group_by(domicile_group) |>
  mutate(pct = round(n / sum(n) * 100, 1))

print(as.data.frame(age_domicile_pct))

# --- Step 3: bar chart showing age profile by domicile group ---
# position="fill" shows proportions so both groups are comparable
p_age_domicile <- mt_data |>
  ggplot(aes(x = domicile_group, fill = age_group)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("23 and under" = "#5bc0de",
                               "24 and over"  = "#d9534f")) +
  labs(title = "Age profile by domicile group",
       subtitle = "Masters Taught students only",
       x = "Domicile group",
       y = "Percentage of students",
       fill = "Age group") +
  theme_minimal(base_size = 13)

ggsave("figs/11_age_by_domicile.png", plot = p_age_domicile,
       width = 7, height = 5)

cat("Plot saved to figs/11_age_by_domicile.png\n")