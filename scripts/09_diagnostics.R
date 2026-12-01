# 09_diagnostics.R
# diagnostic checks for the primary model and ordinal model
# three checks in this script:
# 1. Hosmer-Lemeshow goodness of fit test (Model 6)
# 2. ROC curve and AUC (Model 6)
# 3. proportional odds assumption check (ordinal model)

library(tidyverse)
library(MASS)

source("scripts/02_clean-data.R")

# rebuilding the primary model and ordinal model from scratch
# this script is meant to be run standalone so everything needs to be here
mt_model   <- mt_data |> filter(!is.na(satisfaction_binary))
mt_ordinal <- mt_data |> filter(!is.na(overall_evaluation))

model6 <- glm(satisfaction_binary ~ age_group + gender +
                domicile_group * study_mode_grouped * isced_grouped,
              data = mt_model, family = binomial)

ord_model2 <- polr(overall_evaluation ~ age_group + gender +
                     domicile_group * study_mode_grouped * isced_grouped,
                   data = mt_ordinal, Hess = TRUE)

# 1. Hosmer-Lemeshow test on Model 6
# this checks whether the predicted probabilities match observed outcomes
# a non-significant p-value means the model fits reasonably well
cat("=== HOSMER-LEMESHOW TEST — MODEL 6 ===\n")
predicted_probs <- predict(model6, type = "response")
observed        <- as.numeric(mt_model$satisfaction_binary) - 1

# splitting predictions into 10 equal groups based on predicted probability
groups <- cut(predicted_probs,
              breaks = quantile(predicted_probs,
                                probs = seq(0, 1, by = 0.1)),
              include.lowest = TRUE)

hl_data <- data.frame(observed, predicted_probs, groups) |>
  group_by(groups) |>
  summarise(n       = n(),
            obs_pos = sum(observed),
            exp_pos = sum(predicted_probs),
            obs_neg = n() - sum(observed),
            exp_neg = n() - sum(predicted_probs))

hl_stat <- sum((hl_data$obs_pos - hl_data$exp_pos)^2 / hl_data$exp_pos +
                 (hl_data$obs_neg - hl_data$exp_neg)^2 / hl_data$exp_neg)
hl_pval <- pchisq(hl_stat, df = 8, lower.tail = FALSE)

cat("Hosmer-Lemeshow statistic:", round(hl_stat, 3), "\n")
cat("p-value:", round(hl_pval, 4), "\n")
cat("Interpretation:", ifelse(hl_pval > 0.05,
                              "No evidence of poor fit (p > 0.05)",
                              "Evidence of poor fit (p < 0.05)"), "\n\n")

# 2. ROC curve and AUC for Model 6
# AUC measures how well the model separates positive and negative outcomes
# 0.5 = no better than random, 1.0 = perfect discrimination
cat("=== ROC CURVE AND AUC — MODEL 6 ===\n")
thresholds  <- seq(0, 1, by = 0.01)
sensitivity <- numeric(length(thresholds))
specificity <- numeric(length(thresholds))

# calculating sensitivity and specificity at each threshold
for(i in seq_along(thresholds)) {
  pred_class   <- ifelse(predicted_probs >= thresholds[i], 1, 0)
  tp <- sum(pred_class == 1 & observed == 1)
  tn <- sum(pred_class == 0 & observed == 0)
  fp <- sum(pred_class == 1 & observed == 0)
  fn <- sum(pred_class == 0 & observed == 1)
  sensitivity[i] <- tp / (tp + fn + 1e-10)
  specificity[i] <- tn / (tn + fp + 1e-10)
}

roc_data <- data.frame(
  threshold   = thresholds,
  sensitivity = sensitivity,
  specificity = specificity,
  fpr         = 1 - specificity
)

# calculating AUC using the trapezoid method
auc <- sum(diff(roc_data$fpr[order(roc_data$fpr)]) *
             (roc_data$sensitivity[order(roc_data$fpr)][-1] +
                roc_data$sensitivity[order(roc_data$fpr)][-length(thresholds)]) / 2)
auc <- abs(auc)

cat("AUC:", round(auc, 3), "\n")
cat("Interpretation:", case_when(
  auc >= 0.8 ~ "Good discrimination",
  auc >= 0.7 ~ "Acceptable discrimination",
  auc >= 0.6 ~ "Poor discrimination",
  TRUE       ~ "Modest — typical for survey data"
), "\n\n")

p_roc <- ggplot(roc_data, aes(x = fpr, y = sensitivity)) +
  geom_line(colour = "#5bc0de", linewidth = 1) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", colour = "grey50") +
  annotate("text", x = 0.7, y = 0.3,
           label = paste0("AUC = ", round(auc, 3)),
           size = 5, colour = "#d9534f") +
  labs(title = "ROC curve — Model 6 (primary model)",
       subtitle = "Masters Taught students only",
       x = "False positive rate (1 - Specificity)",
       y = "True positive rate (Sensitivity)") +
  theme_minimal(base_size = 13)

ggsave("figs/17_roc_curve.png", plot = p_roc, width = 7, height = 6)
cat("ROC curve saved\n\n")

# 3. proportional odds assumption check
# fitting separate binary logistic models at each satisfaction threshold
# if the assumption holds, coefficients should be roughly similar across thresholds
# if they vary a lot, the proportional odds assumption is questionable
cat("=== PROPORTIONAL ODDS ASSUMPTION CHECK ===\n")
cat("Fitting separate binary models at each satisfaction threshold...\n\n")

mt_ordinal_t <- mt_ordinal |>
  mutate(y1 = ifelse(overall_evaluation == "Poor", 0, 1),
         y2 = ifelse(overall_evaluation %in% c("Poor","Fair"), 0, 1),
         y3 = ifelse(overall_evaluation %in% c("Poor","Fair","Good"), 0, 1))

m_t1 <- glm(y1 ~ domicile_group + age_group + gender +
              study_mode_grouped + isced_grouped,
            data = mt_ordinal_t, family = binomial)

m_t2 <- glm(y2 ~ domicile_group + age_group + gender +
              study_mode_grouped + isced_grouped,
            data = mt_ordinal_t, family = binomial)

m_t3 <- glm(y3 ~ domicile_group + age_group + gender +
              study_mode_grouped + isced_grouped,
            data = mt_ordinal_t, family = binomial)

coef_comparison <- data.frame(
  predictor  = names(coef(m_t1))[-1],
  threshold1 = round(coef(m_t1)[-1], 3),
  threshold2 = round(coef(m_t2)[-1], 3),
  threshold3 = round(coef(m_t3)[-1], 3)
)

cat("Key predictors at each satisfaction threshold:\n")
cat("(Similar values across thresholds = assumption holds)\n\n")
print(as.data.frame(coef_comparison))

cat("\nDiagnostics complete\n")