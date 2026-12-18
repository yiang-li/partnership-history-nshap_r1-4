# Author: Yiang Li
# Build Table 1 from the cleaned respondent data.
library(dplyr)
library(tidyr)
library(gtsummary)
library(flextable)
library(officer)
set_flextable_defaults(
  font.family = "Times New Roman", font.size = 7, padding = 1.5
)

table1_data <- readRDS("../tmp/nshap_core.rds") |>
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
    n_partnership_records,
    n_marriages,
    n_cohabitations,
    n_nonmarital_cohabitations,
    n_marriages_divorced_separated,
    n_marriages_widowed,
    mean_marriage_years,
    total_marriage_years,
    mean_nonmarital_cohabitation_years,
    total_nonmarital_cohabitation_years,
    first_union_marriage,
    first_union_cohabitation,
    ever_premarital_cohabitation,
    ever_divorced,
    ever_widowed,
    age_first_marriage,
    age_first_nonmarital_cohabitation,
    age_first_premarital_cohabitation,
    years_cohabiting_before_marriage
  )

#### Table 1 ####
# Each respondent counts once in every subgroup they belong to.
table1 <- table1_data |>
  pivot_longer(Overall:`Baby Boom`, names_to = "group",
               values_to = "in_group") |>
  filter(in_group) |>
  mutate(group = factor(group, levels = names(table1_data)[1:13])) |>
  tbl_summary(
    by = group,
    include = n_partnership_records:years_cohabiting_before_marriage,
    type = list(
      where(is.numeric) ~ "continuous",
      where(is.logical) ~ "dichotomous"
    ),
    statistic = list(
      all_continuous() ~ "{mean}\n({sd})",
      all_dichotomous() ~ "{p}%"
    ),
    digits = everything() ~ 2,
    missing = "no",
    label = list(
      n_partnership_records = "Number of partnership records",
      n_marriages = "Number of marriages",
      n_cohabitations = "Number of cohabitations (premarital + non-marital)",
      n_nonmarital_cohabitations = "Number of non-marital cohabitations",
      n_marriages_divorced_separated =
        "Number of marriages ending in divorce or separation",
      n_marriages_widowed = "Number of marriages ending in widowhood",
      mean_marriage_years = "Mean marriage duration",
      total_marriage_years = "Total years in marriage",
      mean_nonmarital_cohabitation_years =
        "Mean non-marital cohabitation duration",
      total_nonmarital_cohabitation_years =
        "Total years in non-marital cohabitation",
      first_union_marriage = "First union was a marriage",
      first_union_cohabitation = "First union was a cohabitation",
      ever_premarital_cohabitation = "Any premarital cohabitation",
      ever_divorced = "Ever divorced or separated",
      ever_widowed = "Ever widowed",
      age_first_marriage = "Age at first marriage",
      age_first_nonmarital_cohabitation =
        "Age at first non-marital cohabitation",
      age_first_premarital_cohabitation =
        "Age at first premarital cohabitation",
      years_cohabiting_before_marriage =
        "Gap (yrs) from premarital cohab to that marriage"
    )
  ) |>
  modify_table_body(
    ~ mutate(.x, n = colSums(!is.na(table1_data[variable])), .after = label)
  ) |>
  modify_header(
    label = "**Measure**", n = "**N**",
    all_stat_cols() ~ "**{level}**\n**(n = {style_number(n)})**"
  ) |>
  modify_fmt_fun(n ~ label_style_number()) |>
  add_variable_group_header(
    "A. Partnership counts per respondent, mean (SD)",
    n_partnership_records:n_marriages_widowed
  ) |>
  add_variable_group_header(
    "B. Durations, mean (SD), years",
    mean_marriage_years:total_nonmarital_cohabitation_years
  ) |>
  add_variable_group_header(
    "C. Dissolution and sequence, %", first_union_marriage:ever_widowed
  ) |>
  add_variable_group_header(
    "D. Ages, mean (SD), years",
    age_first_marriage:years_cohabiting_before_marriage
  ) |>
  remove_footnote_header(everything()) |>
  modify_caption(sprintf(
    "Table 1. Unweighted Partnership History, Overall and by Demographic Subgroup, NSHAP Rounds 1-4 (N = %s)",
    format(nrow(table1_data), big.mark = ",")
  )) |>
  modify_bold(label, row_type == "variable_group")

table1_fills <- tibble(variable = table1$table_body$variable) |>
  left_join(
    table1_data |>
      pivot_longer(n_partnership_records:years_cohabiting_before_marriage,
                   names_to = "variable", values_drop_na = TRUE) |>
      pivot_longer(Male:`Baby Boom`, names_to = "group",
                   values_to = "in_group", values_drop_na = TRUE) |>
      filter(sum(in_group) > 1, sum(!in_group) > 1,
             sd(value[in_group]) > 0 | sd(value[!in_group]) > 0,
             .by = c(variable, group)) |>
      summarise(
        # Two-sided Welch test against everyone else, no multiple-test
        # correction.
        p_value = t.test(value[in_group], value[!in_group])$p.value,
        higher_group = mean(value[in_group]) > mean(value[!in_group]),
        .by = c(variable, group)
      ) |>
      transmute(
        variable, group,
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
    by = "variable"
  ) |>
  select(Male:`Baby Boom`) |>
  mutate(across(everything(), ~ coalesce(.x, "transparent")))

#### Save Table 1 ####
as_flex_table(table1) |>
  fontsize(size = 7, part = "header") |>
  bg(j = 4:15, bg = as.matrix(table1_fills)) |>
  merge_h_range(i = ~ is.na(n), j1 = 1, j2 = 15) |>
  width(j = 1, width = 1.7) |>
  width(j = 2, width = 0.35) |>
  width(j = c(3:7, 9:12, 15), width = 0.4) |>
  width(j = c(8, 13), width = 0.45) |>
  width(j = 14, width = 0.55) |>
  save_as_docx(
    path = "tables_figures/table1_descriptives.docx",
    pr_section = prop_section(
      page_size = page_size(width = 8.5, height = 11),
      page_margins = page_mar(top = 0.5, bottom = 0.5, left = 0.5, right = 0.5)
    )
  )
