# research question: do international postgraduate students in Irish higher
# education report different satisfaction levels compared to domestic students,
# and what factors might explain any differences?

library(tidyverse)
library(naniar)
library(dplyr)

# loading the full dataset, treating empty strings as NA from the start
student_data <- read.csv("data/0030-10_StudentSurveyIE_2023_v2.csv",
                         na.strings = "")

# keeping only taught postgraduate students
# checked the exact string first using count(cohort) — it's "Taught Postgraduate"
pg_data <- student_data |>
  filter(cohort == "Taught Postgraduate")
# ends up with 8918 rows which matches what i expected

# trimming down to only the columns i actually need
# no point dragging everything forward into the analysis
pg_data <- pg_data |>
  dplyr::select(cohort, domicile_group, age_group, gender,
                prog_type, overall_evaluation,
                residence, study_mode_grouped, isced_level_1)

# overall_evaluation has blank entries that need to become NA before i factor it
# if i factor first then na_if won't work, so this order matters
pg_data <- pg_data |>
  mutate(overall_evaluation = na_if(overall_evaluation, ""),
         overall_evaluation = factor(overall_evaluation,
                                     levels = c("Poor", "Fair", "Good", "Excellent"),
                                     ordered = TRUE))

# age_group is stored as 1 and 2 in the raw data
# checked the codebook: 1 = 23 and under, 2 = 24 and over
pg_data <- pg_data |>
  mutate(age_group = factor(age_group,
                            levels = c(1, 2),
                            labels = c("23 and under", "24 and over")))

# converting the rest of the character columns to factors
# residence needs custom levels because the raw data uses abbreviations
pg_data <- pg_data |>
  mutate(domicile_group = factor(domicile_group),
         gender = factor(gender),
         prog_type = factor(prog_type),
         study_mode_grouped = factor(study_mode_grouped),
         isced_level_1 = factor(isced_level_1),
         residence = factor(residence,
                            levels = c("CA", "NS", "OA", "OH", "PH", "RA"),
                            labels = c("College accommodation",
                                       "Not specified",
                                       "Other accommodation",
                                       "Own home",
                                       "Parental home",
                                       "Rented accommodation")))

# creating a binary outcome for logistic regression
# Good or Excellent = Positive, Poor or Fair = Negative
# leaving NAs as NA — the regression will just drop those rows
pg_data <- pg_data |>
  mutate(satisfaction_binary = case_when(
    overall_evaluation %in% c("Good", "Excellent") ~ "Positive",
    overall_evaluation %in% c("Poor", "Fair")      ~ "Negative",
    TRUE                                            ~ NA_character_
  ),
  satisfaction_binary = factor(satisfaction_binary,
                               levels = c("Negative", "Positive")))

# quick missing value plot to see where the gaps are
# only overall_evaluation is missing (around 28%), all predictors are complete
missing_plot <- gg_miss_var(pg_data, show_pct = TRUE) +
  labs(title = "Missing values per variable in postgraduate subset",
       x = "Variable",
       y = "% missing")

ggsave("figs/01_missing_values.png", plot = missing_plot,
       width = 8, height = 5)

# decided not to impute — filling in missing satisfaction values with averages
# would just introduce noise and distort the results
# leaving as NA, usable sample for regression should be around 6397 students

# response rate note for the dissertation:
# 39,403 respondents out of roughly 153,313 eligible students
# that works out to about 25.7% — low but pretty normal for voluntary surveys


# subsetting to Masters Taught students only
# the reason is that 94.6% of international students are in Taught Masters
# but Irish students are spread across all programme types
# so comparing everyone together would be mixing apples and oranges
# keeping only Taught Masters means both groups are on the same type of programme

mt_data <- pg_data |>
  filter(prog_type == "Masters Taught (Postgraduate)")

# checking the numbers add up
cat("Masters Taught subset size:", nrow(mt_data), "\n")
cat("International students:", sum(mt_data$domicile_group == "Internationally domiciled"), "\n")
cat("Irish students:", sum(mt_data$domicile_group == "Irish domiciled"), "\n")

# checking missings in the outcome variable for this subset
cat("Missing overall_evaluation in MT subset:",
    sum(is.na(mt_data$overall_evaluation)), "\n")
cat("Missing rate:",
    round(mean(is.na(mt_data$overall_evaluation)) * 100, 1), "%\n")

# shortening the variable level names so plots and output are easier to read
# only changing the labels, not the variable names, so existing code still works
mt_data <- mt_data |>
  mutate(
    # trimming the domicile labels down
    domicile_group = recode(domicile_group,
                            "Internationally domiciled" = "International",
                            "Irish domiciled"           = "Irish"),
    
    # shortening Part-time/Remote
    study_mode_grouped = recode(study_mode_grouped,
                                "Part-time/Remote" = "Part-time"),
    
    # Poor/Fair/Good/Excellent are already short enough, leaving as is
    
    # satisfaction_binary stays as is too
    
    # shortening age labels slightly
    age_group = recode(age_group,
                       "23 and under" = "Age 23-",
                       "24 and over"  = "Age 24+")
  )

# grouping ISCED fields into four broader categories
# to avoid separation issues in the 3-way model
# STEM = Engineering + ICT + Natural Sciences
# Business = Business, administration, and law
# Health = Health and welfare
# Rest = everything else (Arts, Education, Social Sciences, Agriculture etc.)
mt_data <- mt_data |>
  mutate(isced_grouped = case_when(
    isced_level_1 %in% c(
      "Engineering, manufacturing, and construction",
      "Information and Communication Technologies (ICTs)",
      "Natural sciences, mathematics, and statistics"
    ) ~ "STEM",
    isced_level_1 == "Business, administration, and law" ~ "Business",
    isced_level_1 == "Health and welfare"                ~ "Health",
    TRUE                                                 ~ "Rest"
  ),
  isced_grouped = factor(isced_grouped))

# also keeping the detailed ISCED version for the EDA plots
mt_data <- mt_data |>
  mutate(isced_detailed = case_when(
    isced_level_1 %in% c(
      "Agriculture, forestry, fisheries, and veterinary",
      "Generic programmes and qualifications",
      "Services"
    ) ~ "Other",
    isced_level_1 == "Arts and humanities"                               ~ "Arts",
    isced_level_1 == "Business, administration, and law"                 ~ "Business",
    isced_level_1 == "Education"                                         ~ "Education",
    isced_level_1 == "Engineering, manufacturing, and construction"      ~ "Engineering",
    isced_level_1 == "Health and welfare"                                ~ "Health",
    isced_level_1 == "Information and Communication Technologies (ICTs)" ~ "ICT",
    isced_level_1 == "Natural sciences, mathematics, and statistics"     ~ "Natural Sci",
    isced_level_1 == "Social sciences, journalism, and information"      ~ "Social Sci",
    TRUE ~ as.character(isced_level_1)
  ),
  isced_detailed = factor(isced_detailed))

# shortening residence labels to keep plots tidy
mt_data <- mt_data |>
  mutate(residence = recode(residence,
                            "College accommodation" = "College",
                            "Not specified"         = "Not specified",
                            "Other accommodation"   = "Other",
                            "Own home"              = "Own home",
                            "Parental home"         = "Parental",
                            "Rented accommodation"  = "Rented"))

cat("\n=== ISCED BROAD GROUPS ===\n")
result_isced <- mt_data |> dplyr::count(isced_grouped)
print(as.data.frame(result_isced))

cat("\n=== RESIDENCE COUNTS ===\n")
result_res2 <- mt_data |> dplyr::count(residence)
print(as.data.frame(result_res2))

# making sure no group is too small — anything under 50 would be a problem
cat("\n=== ISCED GROUPED FIELD COUNTS ===\n")
result3 <- mt_data |> dplyr::count(isced_grouped)
print(as.data.frame(result3))

# final check that the shortened labels came through correctly
cat("\n=== SHORTENED LEVEL NAMES ===\n")
cat("domicile_group levels:", levels(mt_data$domicile_group), "\n")
cat("age_group levels:", levels(mt_data$age_group), "\n")
cat("study_mode levels:", levels(mt_data$study_mode_grouped), "\n")
cat("isced_grouped levels:", levels(mt_data$isced_grouped), "\n")