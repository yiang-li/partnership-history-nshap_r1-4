# Author: Yiang Li
# Build Table 2 from the cleaned respondent data.
library(dplyr)
library(tidyr)
library(gtsummary)
library(flextable)
library(officer)
set_flextable_defaults(
  font.family = "Times New Roman", font.size = 7, padding = 1.5
)

table2_data <- readRDS("../tmp/nshap_core.rds") |>
  transmute(
    Overall = TRUE,
    Male = gender == 1,
    Female = gender == 2,
    `NH White` = ethnicity == "NH White",
    `NH Black` = ethnicity == "NH Black",
    Hispanic = ethnicity == "Hispanic",
    Other = ethnicity == "Other",
    `< High School` = education == "< High School",
    `High School` = education == "High School",
    `Some College` = education == "Some College",
    `Bachelor +` = education == "Bachelor +",
    `Silent Generation` = birth_cohort == "Silent Generation",
    `Baby Boom` = birth_cohort == "Baby Boom",
    part_history_11 = factor(
      part_history_11,
      levels = c(
        "Continuously married",
        "Remarried, after divorce/separation",
        "Remarried, after widowhood",
        "Remarried, multiple or unknown dissolutions",
        "Divorced/separated",
        "Widowed",
        "Formerly married, multiple or unknown dissolutions",
        "Cohabiting, formerly married",
        "Cohabiting, never married",
        "Formerly cohabited, never married",
        "Never partnered"
      )
    )
  )

#### Table 2 ####
# Each respondent counts once in every subgroup they belong to.
table2 <- table2_data |>
  pivot_longer(Overall:`Baby Boom`, names_to = "group",
               values_to = "in_group") |>
  filter(in_group) |>
  mutate(group = factor(group, levels = names(table2_data)[1:13])) |>
  tbl_summary(
    by = group,
    include = part_history_11,
    statistic = everything() ~ "{p}%",
    digits = everything() ~ 2,
    missing = "no",
    label = part_history_11 ~ "Partnership history (11 categories)"
  ) |>
  modify_header(
    label = "**Measure**",
    all_stat_cols() ~ "**{level}**\n**(n = {style_number(n)})**"
  ) |>
  remove_footnote_header(everything()) |>
  bold_labels() |>
  modify_caption("Table 2. Unweighted Partnership History (11 categories)")

table2_fills <- tibble(category = table2$table_body$label) |>
  left_join(
    table2_data |>
      cross_join(distinct(table2_data, category = part_history_11)) |>
      mutate(value = as.integer(part_history_11 == category)) |>
      pivot_longer(Male:`Baby Boom`, names_to = "group",
                   values_to = "in_group", values_drop_na = TRUE) |>
      filter(sum(in_group) > 1, sum(!in_group) > 1,
             sd(value[in_group]) > 0 | sd(value[!in_group]) > 0,
             .by = c(category, group)) |>
      summarise(
        # Two-sided Welch test against everyone else, no multiple-test
        # correction.
        p_value = t.test(value[in_group], value[!in_group])$p.value,
        higher_group = mean(value[in_group]) > mean(value[!in_group]),
        .by = c(category, group)
      ) |>
      transmute(
        category = as.character(category), group,
        fill = case_when(
          p_value < .001 & higher_group ~ "#FDB863",
          p_value < .001 ~ "#B2ABD2",
          p_value < .01 & higher_group ~ "#FEE0B6",
          p_value < .01 ~ "#D8DAEB",
          p_value < .05 & higher_group ~ "#FFF4E0",
          p_value < .05 ~ "#EFEFF6",
          TRUE ~ "transparent"
        )
      ) |>
      pivot_wider(names_from = group, values_from = fill),
    by = "category"
  ) |>
  select(Male:`Baby Boom`) |>
  mutate(across(everything(), ~ coalesce(.x, "transparent")))

#### Save Table 2 ####
as_flex_table(table2) |>
  fontsize(size = 7, part = "header") |>
  bg(j = 3:14, bg = as.matrix(table2_fills)) |>
  width(j = 1, width = 2.05) |>
  width(j = c(2:6, 8:11, 14), width = 0.4) |>
  width(j = c(7, 12), width = 0.45) |>
  width(j = 13, width = 0.55) |>
  save_as_docx(
    path = "tables_figures/table2_partnership_history.docx",
    pr_section = prop_section(
      page_size = page_size(width = 8.5, height = 11),
      page_margins = page_mar(top = 0.5, bottom = 0.5, left = 0.5, right = 0.5)
    )
  )
