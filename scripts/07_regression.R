# 07_regression.R
# all the regression models for the Masters Taught subset
# main changes: added residence to the models, switched to anova() for summaries,
# tested and dropped the domicile x age interaction, kept Model 6 as primary,
# and added the 3-way interaction to the ordinal model too

library(tidyverse)
library(MASS)
library(marginaleffects)

source("scripts/02_clean-data.R")

# filtering out rows where the outcome is missing before modelling
mt_model <- mt_data |> filter(!is.na(satisfaction_binary))
mt_model <- mt_model |>
  mutate(domicile_group = factor(domicile_group, levels = c("Irish", "International")))

cat("=== MODELLING DATASET ===\n")
cat("Total rows for modelling:", nrow(mt_model), "\n")
cat("% Positive:", round(mean(mt_model$satisfaction_binary == "Positive") * 100, 1), "%\n\n")

# model 1: domicile only — the simplest possible model
model1 <- glm(satisfaction_binary ~ domicile_group,
              data = mt_model, family = binomial)

# model 2: adding age and gender to see if they change anything
model2 <- glm(satisfaction_binary ~ domicile_group + age_group + gender,
              data = mt_model, family = binomial)

# model 3: full model with all predictors but no interactions yet
model3 <- glm(satisfaction_binary ~ domicile_group + age_group + gender +
                study_mode_grouped + isced_grouped,
              data = mt_model, family = binomial)

# model 3b: same as model 3 but with residence added
model3b <- glm(satisfaction_binary ~ domicile_group + age_group + gender +
                 study_mode_grouped + isced_grouped + residence,
               data = mt_model, family = binomial)

# model 4: domicile x age interaction — tested but not kept
# the interaction term came back non-significant (p = 0.626)
# and AIC went up from 5048.7 to 5050.5 so it's not helping
# dropping this and not carrying it forward
model4 <- glm(satisfaction_binary ~ domicile_group * age_group + gender +
                study_mode_grouped + isced_grouped,
              data = mt_model, family = binomial)

cat("=== MODEL 4: domicile x age interaction — NOT SIGNIFICANT ===\n")
cat("Model 3 AIC:", round(AIC(model3), 1), "\n")
cat("Model 4 AIC:", round(AIC(model4), 1), "\n")
cat("Interaction p-value:", round(summary(model4)$coefficients[
  "domicile_groupInternational:age_groupAge 24+", "Pr(>|z|)"], 3), "\n")
cat("Conclusion: domicile x age interaction not significant — dropped\n\n")

# model 5: domicile x study mode interaction
model5 <- glm(satisfaction_binary ~ domicile_group * study_mode_grouped +
                age_group + gender + isced_grouped,
              data = mt_model, family = binomial)

# model 6: 3-way interaction — this is the primary model
# the domicile effect depends on the combination of study mode and field
model6 <- glm(satisfaction_binary ~ age_group + gender +
                domicile_group * study_mode_grouped * isced_grouped,
              data = mt_model, family = binomial)

# model 6b: primary model with residence added
model6b <- glm(satisfaction_binary ~ age_group + gender + residence +
                 domicile_group * study_mode_grouped * isced_grouped,
               data = mt_model, family = binomial)

# AIC comparison across all models
cat("=== MODEL COMPARISON (AIC) ===\n")
cat("Model 1  — domicile only:                    ", round(AIC(model1),  1), "\n")
cat("Model 2  — domicile + age + gender:          ", round(AIC(model2),  1), "\n")
cat("Model 3  — full model, no interactions:      ", round(AIC(model3),  1), "\n")
cat("Model 3b — full model + residence:           ", round(AIC(model3b), 1), "\n")
cat("Model 4  — domicile x age (dropped):         ", round(AIC(model4),  1), "\n")
cat("Model 5  — domicile x study_mode:            ", round(AIC(model5),  1), "\n")
cat("Model 6  — 3-way interaction (PRIMARY):      ", round(AIC(model6),  1), "\n")
cat("Model 6b — 3-way + residence:                ", round(AIC(model6b), 1), "\n")

# anova for model 6 — shows what each term contributes
# using anova() rather than just looking at coefficients
cat("\n=== ANOVA: Model 6 — contribution of each term ===\n")
print(anova(model6, test = "Chisq"))

# comparing model 6 vs model 3 — does the interaction actually improve fit?
cat("\n=== ANOVA: Model 6 vs Model 3 — does interaction improve fit? ===\n")
print(anova(model3, model6, test = "Chisq"))

# comparing model 6b vs model 6 — does adding residence help?
cat("\n=== ANOVA: Model 6b vs Model 6 — does residence improve fit? ===\n")
print(anova(model6, model6b, test = "Chisq"))

# full summary for the primary model
cat("\n=== MODEL 6: FULL SUMMARY (PRIMARY MODEL) ===\n")
print(summary(model6))

# full summary for model 6b (with residence)
cat("\n=== MODEL 6b: FULL SUMMARY (WITH RESIDENCE) ===\n")
print(summary(model6b))

# marginal effects plot for model 6
# shows predicted probability of positive satisfaction
# broken down by study mode, domicile, and field of study
cat("\nBuilding marginaleffects plot for Model 6...\n")

p_mfx <- plot_predictions(model6,
                          condition = c("study_mode_grouped",
                                        "domicile_group",
                                        "isced_grouped")) +
  scale_colour_manual(values = c("International" = "#5bc0de",
                                 "Irish"         = "#5cb85c")) +
  labs(title = "Predicted probability of positive satisfaction — Model 6",
       subtitle = "By study mode, domicile, and field of study (STEM/Business/Health/Rest)",
       x = "Study mode",
       y = "Predicted probability of Positive satisfaction",
       colour = "Domicile") +
  theme_minimal(base_size = 12) +
  facet_wrap(~ isced_grouped)

ggsave("figs/20_marginaleffects_model6.png", plot = p_mfx,
       width = 12, height = 8)
cat("Marginaleffects plot saved\n")

# ordinal models — the same 3-way interaction here
mt_ordinal <- mt_data |> filter(!is.na(overall_evaluation))

ord_model1 <- polr(overall_evaluation ~ domicile_group + age_group +
                     gender + study_mode_grouped + isced_grouped,
                   data = mt_ordinal, Hess = TRUE)

ord_model2 <- polr(overall_evaluation ~ age_group + gender +
                     domicile_group * study_mode_grouped * isced_grouped,
                   data = mt_ordinal, Hess = TRUE)

cat("\n=== ORDINAL MODEL AIC COMPARISON ===\n")
cat("Ordinal Model 1 — no interactions:    ", round(AIC(ord_model1), 1), "\n")
cat("Ordinal Model 2 — 3-way interaction:  ", round(AIC(ord_model2), 1), "\n")

cat("\n=== ANOVA: Ordinal Model 2 vs Model 1 ===\n")
print(anova(ord_model1, ord_model2))

# getting p-values for ordinal model 1
# polr() doesn't give p-values directly so calculating them manually
ctable   <- coef(summary(ord_model1))
p_values <- pnorm(abs(ctable[, "t value"]), lower.tail = FALSE) * 2
result_ord <- cbind(ctable, "p value" = round(p_values, 4))
cat("\n=== ORDINAL MODEL 1: Coefficients with p-values ===\n")
print(round(as.data.frame(result_ord), 4))

# same for ordinal model 2
ctable2   <- coef(summary(ord_model2))
p_values2 <- pnorm(abs(ctable2[, "t value"]), lower.tail = FALSE) * 2
result_ord2 <- cbind(ctable2, "p value" = round(p_values2, 4))
cat("\n=== ORDINAL MODEL 2 (3-way): Coefficients with p-values ===\n")
print(round(as.data.frame(result_ord2), 4))

# AIC comparison plot — dot and line chart for Models 1 to 6
# lower AIC means better fit — zooming in so the differences are actually visible
# Model 6 is highlighted in red since that's the one we're going with
aic_data <- data.frame(
  model = factor(paste0("Model ", 1:6),
                 levels = paste0("Model ", 1:6)),
  aic   = c(5055.4, 5058.7, 5050.6, 5048.7, 5048.3, 5044.4),
  label = c("domicile only",
            "+ age + gender",
            "+ study mode",
            "+ ISCED field",
            "domicile × mode\n+ ISCED",
            "domicile × mode\n× ISCED")
)

aic_data$highlight <- ifelse(aic_data$model == "Model 6", "Selected", "Other")

# geom_line connects the dots, geom_text adds the AIC values above each point
# scale_y_continuous zooms in — the differences are small relative to 5000
# so without zooming everything looks flat
p_aic <- ggplot(aic_data, aes(x = model, y = aic, group = 1)) +
  geom_line(colour = "grey60", linewidth = 0.8) +
  geom_point(aes(colour = highlight), size = 5) +
  geom_text(aes(label = aic), vjust = -1.2, size = 3.5, colour = "grey30") +
  scale_colour_manual(values = c("Selected" = "#C0392B", "Other" = "#2C3E50"),
                      guide = "none") +
  scale_y_continuous(limits = c(5040, 5062),
                     breaks = seq(5040, 5062, by = 4)) +
  labs(
    title    = "Model Comparison by AIC",
    subtitle = "Lower AIC = better fit  |  Model 6 selected (red dot)",
    x        = NULL,
    y        = "AIC"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave("figs/aic_comparison.png", plot = p_aic, width = 9, height = 5, dpi = 150)
cat("Saved: figs/aic_comparison.png\n")