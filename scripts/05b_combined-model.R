# 05b_combined-model.R
# fitting the unified Model 6 on the combined 2019+2023 dataset
# Model A: age + gender + domicile x study mode x isced (no year)
# Model B: Model A + year (additive main effect)
# Model C: Model B + domicile:year interaction
# this produces the numbers for dissertation Table 3

library(tidyverse)

# load the combined dataset
source("scripts/04b_combine-datasets.R")

# drop rows with missing satisfaction_binary before modelling
mt_model_combined <- mt_combined |>
  filter(!is.na(satisfaction_binary))

cat("=== MODELLING SAMPLE ===\n")
cat("Total rows after dropping missing:", nrow(mt_model_combined), "\n\n")

# --- Model A: age + gender + 3-way interaction, no year ---
model_A <- glm(
  satisfaction_binary ~ age_group + gender +
    domicile_group * study_mode_grouped * isced_grouped,
  data   = mt_model_combined,
  family = binomial
)

# --- Model B: Model A + year as an additive main effect ---
model_B <- glm(
  satisfaction_binary ~ age_group + gender +
    domicile_group * study_mode_grouped * isced_grouped + year,
  data   = mt_model_combined,
  family = binomial
)

# --- Model C: Model B + domicile:year interaction ---
model_C <- glm(
  satisfaction_binary ~ age_group + gender +
    domicile_group * study_mode_grouped * isced_grouped + year +
    domicile_group:year,
  data   = mt_model_combined,
  family = binomial
)

cat("=== AIC VALUES ===\n")
cat("Model A AIC:", round(AIC(model_A), 1), "\n")
cat("Model B AIC:", round(AIC(model_B), 1), "\n")
cat("Model C AIC:", round(AIC(model_C), 1), "\n\n")

cat("=== LRT: DOES YEAR (ADDITIVE) IMPROVE FIT? (Model A vs B) ===\n")
print(anova(model_A, model_B, test = "LRT"))

cat("\n=== LRT: DOES DOMICILE x YEAR IMPROVE FIT? (Model B vs C) ===\n")
print(anova(model_B, model_C, test = "LRT"))

cat("\n=== MODEL C COEFFICIENTS (for the year/domicile:year estimates) ===\n")
print(summary(model_C)$coefficients)

cat("\n=== DONE ===\n")