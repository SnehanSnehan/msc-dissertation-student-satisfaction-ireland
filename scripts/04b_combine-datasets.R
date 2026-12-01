# 04b_combine-datasets.R
# combining 2019 and 2023 masters taught datasets into one
# adding year as a variable so we can test whether year effect is significant

library(tidyverse)

# load both cleaned datasets
source("scripts/02_clean-data.R")       # gives us mt_data (2023, n=7188)
source("scripts/02b_clean-data-2019.R") # gives us mt_2019 (2019, n=5745)

# --- fix level mismatches before combining ---

# 1. study_mode: 2019 has "Part-time/Remote", 2023 has "Part-time"
# renaming 2019 to match 2023
mt_2019 <- mt_2019 |>
  mutate(study_mode_grouped = recode(study_mode_grouped,
                                     "Part-time/Remote" = "Part-time"),
         study_mode_grouped = factor(study_mode_grouped,
                                     levels = c("Full-Time", "Part-time")))

# 2. align factor level ORDER for domicile_group (reference = Irish)
mt_2019 <- mt_2019 |>
  mutate(domicile_group = factor(domicile_group,
                                 levels = c("Irish", "International")))

mt_data <- mt_data |>
  mutate(domicile_group = factor(domicile_group,
                                 levels = c("Irish", "International")))

# 3. align factor level ORDER for age_group (reference = Age 23-)
mt_2019 <- mt_2019 |>
  mutate(age_group = factor(age_group,
                            levels = c("Age 23-", "Age 24+")))

mt_data <- mt_data |>
  mutate(age_group = factor(age_group,
                            levels = c("Age 23-", "Age 24+")))

# --- select only the shared columns needed ---
mt_2019_slim <- mt_2019 |>
  dplyr::select(domicile_group, age_group, gender,
                study_mode_grouped, isced_grouped,
                overall_evaluation, satisfaction_binary) |>
  mutate(year = "2019")

mt_2023_slim <- mt_data |>
  dplyr::select(domicile_group, age_group, gender,
                study_mode_grouped, isced_grouped,
                overall_evaluation, satisfaction_binary) |>
  mutate(year = "2023")

# --- stack both datasets ---
mt_combined <- bind_rows(mt_2019_slim, mt_2023_slim) |>
  mutate(year = factor(year, levels = c("2019", "2023")))

# --- check the combined dataset ---
cat("=== COMBINED DATASET CHECKS ===\n")
cat("Total rows:", nrow(mt_combined), "\n")
cat("Expected: 12933 (5745 + 7188)\n\n")

cat("Rows by year:\n")
print(as.data.frame(table(mt_combined$year)))

cat("\nMissing satisfaction_binary by year:\n")
miss_check <- mt_combined |>
  group_by(year) |>
  summarise(n_total = n(),
            n_missing = sum(is.na(satisfaction_binary)),
            pct_missing = round(mean(is.na(satisfaction_binary)) * 100, 1))
print(as.data.frame(miss_check))

cat("\nFactor levels after combining:\n")
cat("domicile_group:", levels(mt_combined$domicile_group), "\n")
cat("age_group:", levels(mt_combined$age_group), "\n")
cat("study_mode_grouped:", levels(mt_combined$study_mode_grouped), "\n")
cat("isced_grouped:", levels(mt_combined$isced_grouped), "\n")
cat("satisfaction_binary:", levels(mt_combined$satisfaction_binary), "\n")
cat("year:", levels(mt_combined$year), "\n")

cat("\n=== DONE — mt_combined is ready ===\n")