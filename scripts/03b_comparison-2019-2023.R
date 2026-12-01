# 03b_comparison-2019-2023.R
# comparing satisfaction rates between 2019 and 2023
# for Masters Taught students by domicile group
# this is a basic cross-sectional comparison — not a longitudinal study
# the same students are not tracked across years

library(tidyverse)
library(haven)

# loading and cleaning both years using the two cleaning scripts
source("scripts/02_clean-data.R")
source("scripts/02b_clean-data-2019.R")

# 2023 satisfaction rate by domicile
cat("=== 2023 SATISFACTION BY DOMICILE ===\n")
result_2023 <- mt_data |>
  filter(!is.na(satisfaction_binary)) |>
  group_by(domicile_group) |>
  summarise(
    n = n(),
    positive = sum(satisfaction_binary == "Positive"),
    pct_positive = round(mean(satisfaction_binary == "Positive") * 100, 1)
  )
print(as.data.frame(result_2023))

# 2019 satisfaction rate by domicile
cat("\n=== 2019 SATISFACTION BY DOMICILE ===\n")
result_2019 <- mt_2019 |>
  filter(!is.na(satisfaction_binary)) |>
  group_by(domicile_group) |>
  summarise(
    n = n(),
    positive = sum(satisfaction_binary == "Positive"),
    pct_positive = round(mean(satisfaction_binary == "Positive") * 100, 1)
  )
print(as.data.frame(result_2019))

# combined table for easy comparison
cat("\n=== COMBINED COMPARISON ===\n")
result_2023_labelled <- result_2023 |> mutate(year = 2023)
result_2019_labelled <- result_2019 |> mutate(year = 2019)

combined <- bind_rows(result_2019_labelled, result_2023_labelled) |>
  dplyr::select(year, domicile_group, n, positive, pct_positive) |>
  arrange(year, domicile_group)

print(as.data.frame(combined))