# 05_logistic-regression.R
# running logistic regression to see if domicile group predicts satisfaction
# outcome variable is satisfaction_binary (Positive vs Negative)
# main question: does being international vs Irish affect satisfaction
# once we account for gender, age and programme type?

library(tidyverse)

source("scripts/02_clean-data.R")

# dropping rows where satisfaction_binary is NA before modelling
# glm() handles this automatically but i prefer being explicit about it
pg_model <- pg_data |>
  filter(!is.na(satisfaction_binary))

# checking how many rows we have left to work with
nrow(pg_model)
# 6397 students have complete satisfaction data

# model 1: domicile only
# starting with just the main predictor to see the raw relationship
# no controls yet — just domicile vs satisfaction on its own
model1 <- glm(satisfaction_binary ~ domicile_group,
              data = pg_model,
              family = binomial)

summary(model1)
# domicile_groupIrish domiciled: estimate = -0.057, p = 0.369
# not significant — domicile alone doesn't seem to predict satisfaction
# the intercept is for internationally domiciled students (reference group)

# model 2: domicile + controls
# adding gender, age group and programme type
# this gives a more realistic picture — adjusting for who the students are
# not just where they're from
model2 <- glm(satisfaction_binary ~ domicile_group + gender +
                age_group + prog_type,
              data = pg_model,
              family = binomial)

summary(model2)
# domicile_groupIrish domiciled: estimate = 0.008, p = 0.911
# still not significant even after adding the controls
# domicile effect basically disappears once programme type is in the model
#
# programme type is by far the strongest predictor:
# Masters Taught p < 0.001, Postgraduate Certificate p < 0.001
# Postgraduate Diploma p = 0.008
# students on these programmes are more likely to report positive satisfaction
# compared to the reference programme type
#
# gender and age group both came back non-significant (p > 0.05)
# so the main takeaway here is that satisfaction differences seem to be
# about what programme students are on, not whether they are international or Irish