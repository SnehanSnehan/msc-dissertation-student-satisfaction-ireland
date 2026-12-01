library(tidyverse)

student_data <- read.csv("data/0030-10_StudentSurveyIE_2023_v2.csv")

# just noting down the sample sizes here for reference when writing the dissertation
# looking at taught postgraduate students only
# Irish domiciled: 4,961 students
# International: 3,957 students
# total: 8,918 students
# both groups are big enough so regression should be fine

# outcome variable (what we are trying to predict):
# overall_evaluation - asks students to rate their entire educational experience
# responses are Poor, Fair, Good, Excellent
# this felt like the most straightforward satisfaction measure in the whole survey
# it has four ordered categories so ordinal logistic regression makes sense here

# main predictor:
# domicile_group - whether the student is international or Irish
# this is the core of the research question so it has to be in every model

# control variables:
# age_group, gender, prog_type
# keeping these in to account for other things that might affect satisfaction
# pretty standard in education research

# NOTE: same_institution might be useful later as a secondary satisfaction measure
# keeping it in mind but not using it for now