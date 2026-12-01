# Comparing Satisfaction Between International and Irish Masters Taught Students in Irish Higher Education

MSc Data Science and Analytics dissertation, Department of Mathematics and Statistics, Maynooth University (August 2026).

**Author:** Snehan
**Supervisor:** Professor Catherine Hurley

**[Read the dissertation (PDF)](Snehan_MSc_Dissertation_Student_Satisfaction_Ireland.pdf)**

## Research question
Do international Masters Taught students in Irish higher education report different levels of overall satisfaction from Irish students, and what factors explain any differences?

## Key findings
- In 2019, Irish students were more satisfied than international students (83.0% vs 77.9%). By 2023 the gap had closed (81.5% for both groups).
- The gap closed because international students' satisfaction rose. Irish students' satisfaction stayed roughly flat.
- Domicile alone was not related to satisfaction. The relationship depended on study mode and field of study. In full-time STEM, international students were predicted to be about 7 percentage points more satisfied than Irish students.
- The international share of the Masters Taught cohort rose from 35.7% in 2019 to 52% in 2023.

## Methods
Binary logistic regression with a three-way interaction (domicile × study mode × field of study), ordinal logistic regression as a robustness check, model diagnostics (Hosmer-Lemeshow test, ROC/AUC), missing-data analysis, and a 2019 vs 2023 temporal comparison. Analysis in R.

## Code
These are the scripts submitted with the dissertation. Comments that referred to supervision and a few small group counts have been removed; the code is unchanged. They are in [`scripts/`](scripts/), listed here in run order:

| Script | What it does |
|---|---|
| `01_load-data.R` | Loads the 2023 file; the rest of the script is planning notes in comments. |
| `02_clean-data.R` | Cleans the 2023 data: taught postgraduates, then the Masters Taught subset, recoded variables, fields grouped into STEM, Business, Health and Rest, and a missing-values plot. |
| `02b_clean-data-2019.R` | Reads the 2019 SPSS file and cleans the Masters Taught subset to match the 2023 coding. |
| `03_eda.R` | Eight exploratory plots of 2023 satisfaction: overall, and by domicile, age, gender, study mode, field and residence. |
| `03b_comparison-2019-2023.R` | Prints positive-satisfaction rates by domicile for 2019 and 2023. |
| `04_missing-investigation.R` | Missing-value counts and plots, and missing rates for the outcome by domicile, gender, age and study mode (2023). |
| `04b_combine-datasets.R` | Aligns factor levels and stacks the 2019 and 2023 data with a year variable. |
| `05_crosstab-age-domicile.R` | Cross-tabulates and plots age group by domicile. |
| `05_logistic-regression.R` | Early logistic regressions on all 2023 taught postgraduates: domicile alone, then with controls. |
| `05b_combined-model.R` | Year models on the combined data (adds year, then domicile × year), with AIC and likelihood ratio tests. |
| `06_mosaic-plots.R` | Seven mosaic-style plots of satisfaction by domicile and other variables. |
| `07_regression.R` | Binary logistic Models 1 to 6b with AIC and analysis-of-deviance tests, predicted-probability and AIC plots, and ordinal models with and without the three-way interaction. |
| `08_ordinal-regression.R` | Ordinal logistic regression (domicile only, then main effects) with p-values, odds ratios and a likelihood ratio test. Its last lines use `model3` from `07_regression.R`, so run 07 first in the same R session. |
| `09_diagnostics.R` | Hosmer-Lemeshow test and ROC/AUC for Model 6, and a threshold-by-threshold check of proportional odds. |

**R version:** 4.5.1. **Packages** (from the `library()` calls): `tidyverse`, `dplyr`, `naniar`, `haven`, `MASS`, `marginaleffects`.

**Running the scripts.** They contain file paths from my machine. Request the data from ISSDA and place it where the scripts expect it:

- 2023: `data/0030-10_StudentSurveyIE_2023_v2.csv`, relative to the working directory.
- 2019: `0030-06_StudentSurveyIE_2019.sav`, at the path written in `02b_clean-data-2019.R` (`D:/Final Project DS/2019/dataverse_files (2)/Data/`). Change that line to match your copy.

Run the scripts from the repository root: they source each other as `scripts/...`, read from `data/` and save plots to `figs/`, so create those two folders there first.

## Data
StudentSurvey.ie (Irish Survey of Student Engagement), 2019 and 2023, obtained from the Irish Social Science Data Archive (ISSDA) under licence. **The data is not included in this repository and cannot be redistributed.** It can be requested from ISSDA. The findings are my own analysis and do not represent ISSDA or StudentSurvey.ie.

## How to cite
Snehan (2026) *Comparing Satisfaction Between International and Irish Masters Taught Students in Irish Higher Education*. MSc dissertation, Maynooth University.

## Contact
https://www.linkedin.com/in/snehan-snehan/
