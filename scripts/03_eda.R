# 03_eda.R
# exploratory plots for the Masters Taught subset
# added residence plots, ordered field of study by % Excellent,
# using isced_detailed here for more detail — isced_grouped is for the models
# also corrected the part-time description — it shows wider spread not just higher satisfaction

library(tidyverse)

source("scripts/02_clean-data.R")

# colour palette for the four satisfaction levels — using these consistently across all plots
sat_colours <- c("Poor"      = "#d9534f",
                 "Fair"      = "#f0ad4e",
                 "Good"      = "#5bc0de",
                 "Excellent" = "#5cb85c")

# plot 1: overall satisfaction distribution
# just a simple bar chart to show how satisfaction is spread across the sample
p1 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = overall_evaluation)) +
  geom_bar(fill = "#5bc0de") +
  labs(title = "Overall satisfaction: Masters Taught students",
       subtitle = "n = 5,272 with valid responses",
       x = "Satisfaction", y = "Number of students") +
  theme_minimal(base_size = 13)

ggsave("figs/02_satisfaction_distribution.png", plot = p1,
       width = 8, height = 5)
cat("Plot 1 saved\n")

# plot 2: satisfaction by domicile
# this is the key comparison for the research question
p2 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = domicile_group, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  labs(title = "Satisfaction by domicile group",
       subtitle = "Masters Taught students only",
       x = "Domicile", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/03_satisfaction_by_domicile.png", plot = p2,
       width = 7, height = 5)
cat("Plot 2 saved\n")

# plot 3: satisfaction by age group
p3 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = age_group, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  labs(title = "Satisfaction by age group",
       subtitle = "Masters Taught students only",
       x = "Age group", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/04_satisfaction_by_age.png", plot = p3,
       width = 7, height = 5)
cat("Plot 3 saved\n")

# plot 4: satisfaction by gender
p4 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = gender, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  labs(title = "Satisfaction by gender",
       subtitle = "Masters Taught students only",
       x = "Gender", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/05_satisfaction_by_gender.png", plot = p4,
       width = 7, height = 5)
cat("Plot 4 saved\n")

# plot 5: satisfaction by study mode
# worth noting that part-time students don't just have higher satisfaction
# they show a wider spread — more Excellent but also more Poor than full-time
p5 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = study_mode_grouped, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  labs(title = "Satisfaction by study mode",
       subtitle = "Masters Taught students only",
       x = "Study mode", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/06_satisfaction_by_studymode.png", plot = p5,
       width = 7, height = 5)
cat("Plot 5 saved\n")

# plot 6: satisfaction by field of study, ordered by % Excellent
# ordering by Excellent proportion so differences are clearer
# using isced_detailed here — more granular than the grouped version
# heads up: the "Other" category includes Agriculture, Generic, Services (n=76)

# first calculating the order based on % Excellent per field
field_order <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  group_by(isced_detailed) |>
  summarise(pct_excellent = mean(overall_evaluation == "Excellent")) |>
  arrange(pct_excellent) |>
  pull(isced_detailed)

p6 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  mutate(isced_detailed = factor(isced_detailed, levels = field_order)) |>
  ggplot(aes(x = isced_detailed, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  labs(title = "Satisfaction by field of study (ordered by % Excellent)",
       subtitle = "Masters Taught students only — Other includes Agriculture (n=3), Generic (n=4), Services (n=76)",
       x = "Field of study", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 12) +
  coord_flip()

ggsave("figs/07_satisfaction_by_field.png", plot = p6,
       width = 10, height = 6)
cat("Plot 6 saved\n")

# plot 7: satisfaction by residence type
# residence can act as a rough proxy for living situation and campus proximity
# the "Not specified" group is big (n=2312) so i'm keeping it in but flagging it
p7 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = residence, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  labs(title = "Satisfaction by residence type",
       subtitle = "Masters Taught students only — 'Not specified' is a large category (n=2,312)",
       x = "Residence type", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13) +
  coord_flip()

ggsave("figs/18_satisfaction_by_residence.png", plot = p7,
       width = 9, height = 6)
cat("Plot 7 saved\n")

# plot 8: residence by domicile group side by side
# checking whether the residence pattern looks different for international vs Irish students
p8 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = residence, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  facet_wrap(~ domicile_group) +
  labs(title = "Satisfaction by residence type and domicile group",
       subtitle = "Masters Taught students only",
       x = "Residence type", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 12) +
  coord_flip()

ggsave("figs/19_satisfaction_by_residence_domicile.png", plot = p8,
       width = 12, height = 6)
cat("Plot 8 saved\n")

cat("\nAll 8 EDA plots saved to figs/ folder\n")