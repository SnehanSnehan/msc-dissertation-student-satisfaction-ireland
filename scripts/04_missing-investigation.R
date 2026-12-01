# 04_missing.R
# checking missing values across all variables in the Masters Taught subset
# this script looks at every variable used in the analysis
# if predictors are fully complete i want to be able to state that clearly

library(tidyverse)
library(naniar)

source("scripts/02_clean-data.R")

# checking missingness for every variable going into the models
cat("=== MISSING VALUES: ALL VARIABLES IN MASTERS TAUGHT SUBSET ===\n")
cat("Total students:", nrow(mt_data), "\n\n")

vars_to_check <- c("overall_evaluation", "satisfaction_binary",
                   "domicile_group", "age_group", "gender",
                   "study_mode_grouped", "isced_grouped")

for(v in vars_to_check) {
  n_miss <- sum(is.na(mt_data[[v]]))
  pct_miss <- round(mean(is.na(mt_data[[v]])) * 100, 1)
  cat(sprintf("%-25s missing: %4d  (%.1f%%)\n", v, n_miss, pct_miss))
}

# visual summary — easier to show in the dissertation than a table
miss_plot <- mt_data |>
  dplyr::select(all_of(vars_to_check)) |>
  gg_miss_var(show_pct = TRUE) +
  labs(title = "Missing values across all analysis variables",
       subtitle = "Masters Taught students only (n = 7,188)",
       x = "Variable", y = "% missing") +
  theme_minimal(base_size = 13)

ggsave("figs/01_missing_all_variables.png", plot = miss_plot,
       width = 8, height = 6)
cat("\nMissing values plot saved\n")

# checking if the missing rate in overall_evaluation differs by domicile
# if international students are missing at a much higher rate that could be a problem
missing_domicile <- mt_data |>
  mutate(missing_eval = is.na(overall_evaluation)) |>
  dplyr::count(domicile_group, missing_eval) |>
  group_by(domicile_group) |>
  mutate(pct = round(n / sum(n) * 100, 1))

cat("\n=== MISSING BY DOMICILE GROUP ===\n")
print(as.data.frame(missing_domicile))

# same check by gender
missing_gender <- mt_data |>
  mutate(missing_eval = is.na(overall_evaluation)) |>
  dplyr::count(gender, missing_eval) |>
  group_by(gender) |>
  mutate(pct = round(n / sum(n) * 100, 1))

cat("\n=== MISSING BY GENDER ===\n")
print(as.data.frame(missing_gender))

# and by age group
missing_age <- mt_data |>
  mutate(missing_eval = is.na(overall_evaluation)) |>
  dplyr::count(age_group, missing_eval) |>
  group_by(age_group) |>
  mutate(pct = round(n / sum(n) * 100, 1))

cat("\n=== MISSING BY AGE GROUP ===\n")
print(as.data.frame(missing_age))

# and by study mode
missing_mode <- mt_data |>
  mutate(missing_eval = is.na(overall_evaluation)) |>
  dplyr::count(study_mode_grouped, missing_eval) |>
  group_by(study_mode_grouped) |>
  mutate(pct = round(n / sum(n) * 100, 1))

cat("\n=== MISSING BY STUDY MODE ===\n")
print(as.data.frame(missing_mode))

# bar chart showing missing rate by domicile group
p_miss_dom <- missing_domicile |>
  filter(missing_eval == TRUE) |>
  ggplot(aes(x = domicile_group, y = pct, fill = domicile_group)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c("International" = "#5bc0de",
                               "Irish"         = "#5cb85c")) +
  geom_text(aes(label = paste0(pct, "%")), vjust = -0.5, size = 4) +
  labs(title = "Missing rate in overall_evaluation by domicile",
       subtitle = "Masters Taught students only",
       x = "Domicile", y = "% missing") +
  theme_minimal(base_size = 13) +
  ylim(0, 40)

ggsave("figs/08_missing_by_domicile.png", plot = p_miss_dom,
       width = 7, height = 5)

# same chart for gender
p_miss_gen <- missing_gender |>
  filter(missing_eval == TRUE) |>
  ggplot(aes(x = gender, y = pct, fill = gender)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c("Female"     = "#f0ad4e",
                               "Male"       = "#5bc0de",
                               "Undeclared" = "#d9534f")) +
  geom_text(aes(label = paste0(pct, "%")), vjust = -0.5, size = 4) +
  labs(title = "Missing rate in overall_evaluation by gender",
       subtitle = "Masters Taught students only",
       x = "Gender", y = "% missing") +
  theme_minimal(base_size = 13) +
  ylim(0, 40)

ggsave("figs/09_missing_by_gender.png", plot = p_miss_gen,
       width = 7, height = 5)

cat("\nAll missing value plots saved to figs/ folder\n")