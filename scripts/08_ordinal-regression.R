# 08_ordinal-regression.R
# ordinal logistic regression on the Masters Taught subset
# keeping all four outcome levels
# rather than collapsing to binary — retains more information about satisfaction
# outcome: overall_evaluation (Poor < Fair < Good < Excellent)
# using polr() from the MASS package — fits proportional odds logistic regression

library(tidyverse)
library(MASS)

source("scripts/02_clean-data.R")

# filtering out rows with missing outcome before modelling
mt_ordinal <- mt_data |>
  filter(!is.na(overall_evaluation))

cat("=== ORDINAL MODELLING DATASET ===\n")
cat("Total rows:", nrow(mt_ordinal), "\n")
cat("Outcome distribution:\n")
result4 <- mt_ordinal |> count(overall_evaluation)
print(as.data.frame(result4))

# ordinal model 1: domicile only
# reference group is internationally domiciled students
# positive coefficient = higher odds of being in a higher satisfaction category
ord_model1 <- polr(overall_evaluation ~ domicile_group,
                   data   = mt_ordinal,
                   Hess   = TRUE)

cat("\n=== ORDINAL MODEL 1: Domicile only ===\n")
print(summary(ord_model1))

# ordinal model 2: full model
# using the same predictors as binary Model 3 so results are comparable
# this is the main ordinal model i'll refer to in the dissertation
ord_model2 <- polr(overall_evaluation ~ domicile_group + age_group +
                     gender + study_mode_grouped + isced_grouped,
                   data   = mt_ordinal,
                   Hess   = TRUE)

cat("\n=== ORDINAL MODEL 2: Full model ===\n")
print(summary(ord_model2))

# p-values for ordinal model 2
# polr() doesn't output p-values directly so i'm calculating them from the t-values
ctable <- coef(summary(ord_model2))
p_values <- pnorm(abs(ctable[, "t value"]), lower.tail = FALSE) * 2
result5 <- cbind(ctable, "p value" = round(p_values, 4))

cat("\n=== ORDINAL MODEL 2: Coefficients with p-values ===\n")
print(round(as.data.frame(result5), 4))

# odds ratios for ordinal model 2
# exponentiate the coefficients to get ORs with 95% confidence intervals
# OR > 1 means higher odds of being in a higher satisfaction category
cat("\n=== ORDINAL MODEL 2: Odds Ratios ===\n")
ord_or <- exp(cbind(OR = coef(ord_model2),
                    confint.default(ord_model2)))
print(round(as.data.frame(ord_or), 3))

cat("\n=== LRT: ORD_MODEL1 (domicile only) vs ORD_MODEL2 (full) ===\n")
print(anova(ord_model1, ord_model2))

# quick AIC comparison between binary and ordinal approaches
# note: these aren't directly comparable because the outcomes are different
# but useful to see alongside each other
cat("\n=== AIC COMPARISON ===\n")
cat("Binary logistic Model 3 AIC:", round(AIC(model3), 1), "\n")
cat("Ordinal logistic Model 2 AIC:", round(AIC(ord_model2), 1), "\n")
