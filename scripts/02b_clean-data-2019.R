# 02b_clean-data-2019.R
# loading and cleaning the 2019 StudentSurvey.ie data
# this script is parallel to 02_clean-data.R which handles the 2023 data
# four known differences from 2023 are handled below and flagged with comments

library(tidyverse)
library(haven)
library(naniar)

# loading the 2019 dataset from its location on the D: drive
# keeping it separate from the 2023 data intentionally
data_2019 <- read_sav("D:/Final Project DS/2019/dataverse_files (2)/Data/0030-06_StudentSurveyIE_2019.sav")

# PROGTY_RECODED is stored as numeric codes in this dataset
# checked the labels: 5 = Masters Taught
# using base R subsetting because haven labelled variables
# do not always work with dplyr filter directly
mt_2019 <- data_2019[data_2019$PROGTY_RECODED == 5, ]

cat("Masters Taught subset size:", nrow(mt_2019), "\n")

# keeping only the columns needed for analysis
# DIFFERENCE 1: outcome is called evalexp in 2019, not overall_evaluation
# DIFFERENCE 2: isced field is called iscedlevel1 in 2019, not isced_level_1
mt_2019 <- mt_2019 |>
  dplyr::select(PROGTY_RECODED, Domicile_group, Age_group, Gender,
                Mode_of_Study, evalexp, iscedlevel1)

# OUTCOME VARIABLE
# DIFFERENCE 1 continued: evalexp is stored as numeric codes 1-4 in 2019
# in 2023, overall_evaluation came in as text already
# mapping: 1=Poor, 2=Fair, 3=Good, 4=Excellent
mt_2019 <- mt_2019 |>
  mutate(overall_evaluation = factor(evalexp,
                                     levels = c(1, 2, 3, 4),
                                     labels = c("Poor", "Fair",
                                                "Good", "Excellent"),
                                     ordered = TRUE))

# DOMICILE
# DIFFERENCE 3: 2019 uses Irish / Non-Irish / Unknown
# standardising to match 2023 labels: Irish / International
# Unknown category: converting to NA
mt_2019 <- mt_2019 |>
  mutate(domicile_group = as_factor(Domicile_group),
         domicile_group = recode(domicile_group,
                                 "Non-Irish" = "International",
                                 "Unknown"   = NA_character_))

cat("\nDomicile levels:\n")
print(as.data.frame(table(mt_2019$domicile_group, useNA = "always")))

# STUDY MODE
# 2019 has Full-Time and Part-time/Remote — same structure as 2023
mt_2019 <- mt_2019 |>
  mutate(study_mode_grouped = as_factor(Mode_of_Study))

cat("\nStudy mode levels:\n")
print(as.data.frame(table(mt_2019$study_mode_grouped, useNA = "always")))

# AGE
# DIFFERENCE 4: 2019 label is "24 years and over", 2023 was "24 and over"
# standardising to match 2023 shortened labels
mt_2019 <- mt_2019 |>
  mutate(age_group = as_factor(Age_group),
         age_group = recode(age_group,
                            "23 years and under" = "Age 23-",
                            "24 years and over"  = "Age 24+"))

# GENDER
mt_2019 <- mt_2019 |>
  mutate(gender = as_factor(Gender))

# ISCED FIELD
# DIFFERENCE 2 continued: variable is iscedlevel1 in 2019, not isced_level_1
# DIFFERENCE 3: multiple ISCED categories are missing Oxford commas in 2019
# this affects Business, Natural sciences, Engineering, Agriculture, Social sciences
# we match against the actual 2019 strings directly in the grouping step below
# only fixing the Business label here to keep it consistent with 2023 for display
mt_2019 <- mt_2019 |>
  mutate(isced_level_1 = as_factor(iscedlevel1),
         isced_level_1 = recode(isced_level_1,
                                "Business, administration and law" =
                                  "Business, administration, and law"))

cat("\nISCED levels:\n")
print(as.data.frame(table(mt_2019$isced_level_1, useNA = "always")))

# ISCED BROAD GROUPS
# same four groups as 2023: STEM / Business / Health / Rest
# important: 2019 ISCED labels for Natural sciences and Engineering
# are missing Oxford commas so we match against the actual 2019 strings
# ICTs and Health match exactly between 2019 and 2023
mt_2019 <- mt_2019 |>
  mutate(isced_grouped = case_when(
    isced_level_1 %in% c(
      "Engineering, manufacturing and construction",
      "Information and Communication Technologies (ICTs)",
      "Natural sciences, mathematics and statistics"
    ) ~ "STEM",
    isced_level_1 == "Business, administration, and law" ~ "Business",
    isced_level_1 == "Health and welfare"                ~ "Health",
    TRUE                                                 ~ "Rest"
  ),
  isced_grouped = factor(isced_grouped))

# BINARY OUTCOME
# same rule as 2023: Good or Excellent = Positive, Poor or Fair = Negative
mt_2019 <- mt_2019 |>
  mutate(satisfaction_binary = case_when(
    overall_evaluation %in% c("Good", "Excellent") ~ "Positive",
    overall_evaluation %in% c("Poor", "Fair")      ~ "Negative",
    TRUE                                            ~ NA_character_
  ),
  satisfaction_binary = factor(satisfaction_binary,
                               levels = c("Negative", "Positive")))

# FINAL CHECKS
cat("\n=== FINAL CHECKS ===\n")
cat("Total rows:", nrow(mt_2019), "\n")
cat("Missing overall_evaluation:",
    sum(is.na(mt_2019$overall_evaluation)), "\n")
cat("Missing rate:",
    round(mean(is.na(mt_2019$overall_evaluation)) * 100, 1), "%\n")

cat("\nISCED broad groups:\n")
print(as.data.frame(table(mt_2019$isced_grouped, useNA = "always")))

cat("\nSatisfaction binary:\n")
print(as.data.frame(table(mt_2019$satisfaction_binary, useNA = "always")))

cat("\nDomicile group:\n")
print(as.data.frame(table(mt_2019$domicile_group, useNA = "always")))

cat("\nStudy mode:\n")
print(as.data.frame(table(mt_2019$study_mode_grouped, useNA = "always")))

cat("\nAge group:\n")
print(as.data.frame(table(mt_2019$age_group, useNA = "always")))

cat("\nGender:\n")
print(as.data.frame(table(mt_2019$gender, useNA = "always")))

# cross check: ISCED detailed vs grouped to confirm all categories mapped correctly
cat("\n=== ISCED MAPPING CHECK ===\n")
print(as.data.frame(table(mt_2019$isced_level_1,
                          mt_2019$isced_grouped, useNA = "always")))