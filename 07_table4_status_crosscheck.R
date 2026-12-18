# Author: Yiang Li
# Cross-tabulate partnership history and latest marital status.
library(dplyr)
library(gtsummary)
library(flextable)
library(officer)
set_flextable_defaults(
  font.family = "Times New Roman", font.size = 9, padding = 2
)

readRDS("output/nshap_par_hisr1234.rds") |>
  distinct(su_id, part_history_11, maritlst_latest) |>
  transmute(
    `Partnership history` = factor(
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
    ),
    `Latest marital status` = factor(
      maritlst_latest,
      levels = 1:6,
      labels = c(
        "Married", "Cohabiting", "Separated", "Divorced", "Widowed",
        "Never married"
      )
    )
  ) |>
  tbl_cross(
    row = `Partnership history`, col = `Latest marital status`,
    percent = "none", margin = NULL
  ) |>
  as_flex_table() |>
  width(j = 1, width = 2.3) |>
  width(j = 2:7, width = 0.7) |>
  save_as_docx(
    path = "tables_figures/table4_status_crosscheck.docx",
    pr_section = prop_section(page_size = page_size(width = 8.5, height = 11))
  )
