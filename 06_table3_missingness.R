# Author: Yiang Li
# Build Table 3 for every column in the cleaned partnership history.
library(dplyr)
library(tidyr)
library(flextable)
library(officer)
set_flextable_defaults(
  font.family = "Times New Roman", font.size = 9, padding = 2
)

#### Missingness by variable ####
readRDS("output/nshap_par_hisr1234.rds") |>
  transmute(
    has_mar, has_coh, mar_ended, coh_ended,
    across(everything(), is.na, .names = "missing_{.col}")
  ) |>
  pivot_longer(starts_with("missing_"), names_to = "variable",
               names_prefix = "missing_", values_to = "missing") |>
  mutate(
    logically_not_applicable = case_when(
      variable %in% c("mstatus", "beginy_est", "fstsexy", "pgender", "page",
                      "pagerel", "end_reason") ~ !has_mar & !has_coh,
      variable %in% c("marbeginm", "marbeginy", "marendm", "marendy",
                      "livebfmr") ~ !has_mar,
      variable %in% c("cobeginm", "cobeginy") ~ !has_coh,
      # Premarital cohabitation ends at the wedding, so it has no end date.
      variable %in% c("coendm", "coendy") ~ !has_coh | (has_mar & coh_ended),
      TRUE ~ FALSE
    ),
    ongoing_relationship = case_when(
      variable %in% c("marendm", "marendy") ~ has_mar & !mar_ended,
      variable %in% c("coendm", "coendy") ~ has_coh & !coh_ended,
      variable == "end_reason" ~ (has_mar & !mar_ended) |
        (has_coh & !has_mar & !coh_ended),
      TRUE ~ FALSE
    )
  ) |>
  summarise(
    `% missing total` = round(100 * mean(missing), 2),
    `% logically not applicable` =
      round(100 * mean(missing & logically_not_applicable), 2),
    `% relationship ongoing` =
      round(100 * mean(missing & ongoing_relationship), 2),
    `% other missing or unavailable` = round(
      100 * mean(missing & !logically_not_applicable & !ongoing_relationship),
      2
    ),
    .by = variable
  ) |>
  mutate(
    Variable = sprintf(
      "%s (%s)",
      recode(
        variable,
        su_id = "Respondent ID",
        scid = "Partnership Record Number",
        round = "Last Partnership Update Round",
        mstatus = "Relationship Marital Status",
        marbeginm = "Marriage Begin Month",
        marbeginy = "Marriage Begin Year",
        marendm = "Marriage End Month",
        marendy = "Marriage End Year",
        livebfmr = "Lived Together Before Marriage",
        cobeginm = "Began Living Together Month",
        cobeginy = "Began Living Together Year",
        coendm = "Stopped Living Together Month",
        coendy = "Stopped Living Together Year",
        fstsexy = "Year of First Sex With This Partner",
        beginy_est = "Estimated Partnership Begin Year",
        pgender = "Partner Gender",
        page = "Partner Age",
        pagerel = "Partner Age Relative to Respondent",
        has_mar = "Marriage Record Indicator",
        has_coh = "Cohabitation Record Indicator",
        mar_ended = "Marriage Ended Indicator",
        coh_ended = "Cohabitation Ended Indicator",
        end_reason = "Partnership End Reason",
        int_month = "Interview Month",
        int_year = "Interview Year",
        maritlst_latest = "Latest Reported Marital Status",
        part_history_14 = "Partnership History, 14 Categories",
        part_history_11 = "Partnership History, 11 Categories",
        part_history_7 = "Partnership History, 7 Categories",
        status_implied = "Row Added From a Marital-Status Report",
        lived_together_after_end = "Lived Together After Marriage Ended"
      ),
      variable
    ),
    .before = 1,
    .keep = "unused"
  ) |>
  flextable() |>
  colformat_double(digits = 2) |>
  bold(part = "header") |>
  width(j = 1, width = 2.9) |>
  width(j = 2:5, width = 0.9) |>
  save_as_docx(
    path = "tables_figures/table3_missingness.docx",
    pr_section = prop_section(page_size = page_size(width = 8.5, height = 11))
  )
