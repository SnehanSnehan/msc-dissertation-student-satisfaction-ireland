# 06_mosaic-plots.R
# mosaic style plots for the Masters Taught subset
# had to switch from vcd to ggplot2 because vcd colour rendering is broken in R 4.5.1
# the ggplot2 approach still gives the mosaic effect — column width shows group size
# and block height shows the satisfaction proportions within each group

library(tidyverse)

source("scripts/02_clean-data.R")

# same colour palette as the EDA plots so everything looks consistent
sat_colours <- c("Poor"      = "#d9534f",
                 "Fair"      = "#f0ad4e",
                 "Good"      = "#5bc0de",
                 "Excellent" = "#5cb85c")

# helper function for single grouping variable mosaic data
# x_var is the column grouping, fill_var is the satisfaction variable
make_mosaic_data <- function(data, x_var, fill_var = "overall_evaluation") {
  data |>
    filter(!is.na(.data[[fill_var]])) |>
    dplyr::count(.data[[x_var]], .data[[fill_var]]) |>
    rename(x = 1, fill = 2) |>
    group_by(x) |>
    mutate(prop      = n / sum(n),
           group_n   = sum(n)) |>
    ungroup() |>
    mutate(total_n   = sum(n[fill == levels(data[[fill_var]])[1]] * 0 + n),
           rel_width = group_n / sum(unique(group_n)))
}

# helper function for two grouping variables (x and facet)
make_mosaic_data2 <- function(data, x_var, facet_var,
                              fill_var = "overall_evaluation") {
  data |>
    filter(!is.na(.data[[fill_var]])) |>
    dplyr::count(.data[[x_var]], .data[[facet_var]], .data[[fill_var]]) |>
    rename(x = 1, facet = 2, fill = 3) |>
    group_by(x, facet) |>
    mutate(prop    = n / sum(n),
           group_n = sum(n)) |>
    ungroup()
}

# mosaic 1: satisfaction by domicile
# column width reflects how many students are in each domicile group
m1 <- make_mosaic_data(mt_data, "domicile_group")

p1 <- ggplot(m1, aes(x = x, y = prop, fill = fill, width = rel_width)) +
  geom_bar(stat = "identity", position = "stack", colour = "white") +
  scale_fill_manual(values = sat_colours) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Satisfaction by domicile group",
       subtitle = "Column width proportional to group size",
       x = "Domicile", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/10_mosaic_domicile.png", plot = p1, width = 7, height = 5)
cat("Mosaic 1 saved\n")

# mosaic 2: satisfaction by gender
m2 <- make_mosaic_data(mt_data, "gender")

p2 <- ggplot(m2, aes(x = x, y = prop, fill = fill, width = rel_width)) +
  geom_bar(stat = "identity", position = "stack", colour = "white") +
  scale_fill_manual(values = sat_colours) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Satisfaction by gender",
       subtitle = "Column width proportional to group size",
       x = "Gender", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/11_mosaic_gender.png", plot = p2, width = 7, height = 5)
cat("Mosaic 2 saved\n")

# mosaic 3: satisfaction by domicile, split by age group
p3 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = domicile_group, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  facet_wrap(~ age_group) +
  labs(title = "Satisfaction by domicile and age",
       subtitle = "Masters Taught students only",
       x = "Domicile", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/12_mosaic_3var_domicile_age.png", plot = p3,
       width = 10, height = 5)
cat("Mosaic 3 saved\n")

# mosaic 4: satisfaction by domicile, split by study mode
p4 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = domicile_group, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  facet_wrap(~ study_mode_grouped) +
  labs(title = "Satisfaction by domicile and study mode",
       subtitle = "Masters Taught students only",
       x = "Domicile", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/13_mosaic_3var_domicile_studymode.png", plot = p4,
       width = 10, height = 5)
cat("Mosaic 4 saved\n")

# mosaic 5: satisfaction by domicile, split by gender
# removing Undeclared here as the group is too small to show meaningfully
p5 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  filter(gender != "Undeclared") |>
  ggplot(aes(x = domicile_group, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  facet_wrap(~ gender) +
  labs(title = "Satisfaction by domicile and gender",
       subtitle = "Masters Taught students only",
       x = "Domicile", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/14_mosaic_3var_domicile_gender.png", plot = p5,
       width = 10, height = 5)
cat("Mosaic 5 saved\n")

# mosaic 6: satisfaction by domicile, split by ISCED field
p6 <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  ggplot(aes(x = domicile_group, fill = overall_evaluation)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = sat_colours) +
  facet_wrap(~ isced_grouped, ncol = 2) +
  labs(title = "Satisfaction by domicile and field of study",
       subtitle = "Masters Taught students only",
       x = "Domicile", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 13)

ggsave("figs/15_mosaic_3var_domicile_field.png", plot = p6,
       width = 10, height = 8)
cat("Mosaic 6 saved\n")

# mosaic 7: residence x domicile — proper mosaic with column widths
# some cells are very small here
# e.g. international students in own home (n=60), Irish in other (n=51)
# using true mosaic so column width reflects group size — small groups look small
mosaic_res <- mt_data |>
  filter(!is.na(overall_evaluation)) |>
  dplyr::count(domicile_group, residence, overall_evaluation) |>
  group_by(domicile_group, residence) |>
  mutate(prop    = n / sum(n),
         group_n = sum(n)) |>
  ungroup() |>
  group_by(domicile_group) |>
  mutate(rel_width = group_n / max(group_n)) |>
  ungroup()

p7 <- ggplot(mosaic_res,
             aes(x = residence, y = prop,
                 fill = overall_evaluation,
                 width = rel_width)) +
  geom_bar(stat = "identity", position = "stack", colour = "white") +
  scale_fill_manual(values = sat_colours) +
  scale_y_continuous(labels = scales::percent) +
  facet_wrap(~ domicile_group) +
  labs(title = "Satisfaction by residence type and domicile group",
       subtitle = paste0("Column width proportional to group size — ",
                         "note small groups: Intl/Own home (n=60), ",
                         "Irish/Other (n=51)"),
       x = "Residence type", y = "Percentage", fill = "Satisfaction") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("figs/21_mosaic_residence_domicile.png", plot = p7,
       width = 12, height = 6)
cat("Mosaic 7 (residence x domicile — true mosaic) saved\n")

cat("\nAll 7 mosaic plots saved to figs/ folder\n")