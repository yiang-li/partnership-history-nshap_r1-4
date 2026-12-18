# Author: Yiang Li
# Build Appendix B Table 1 from the cleaned respondent data.
library(dplyr)
library(survey)
library(gtsummary)
library(flextable)
library(officer)
set_flextable_defaults(
  font.family = "Times New Roman", font.size = 10, padding = 2
)
options(survey.lonely.psu = "adjust")

#### Round 3 sample ####
round3_analysis_design <- svydesign(
  ids = ~r3_cluster,
  strata = ~r3_stratum,
  weights = ~r3_weight,
  data = readRDS("../tmp/nshap_core.rds") |>
    mutate(
      r3_ever_widowed = as.integer(r3_ever_widowed),
      # Continuously married is the reference group.
      partnership_history = factor(
        r3_part_history_11,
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
    ) |>
    filter(!is.na(r3_weight), !is.na(r3_stratum), !is.na(r3_cluster)),
  nest = TRUE
) |>
  # Subsetting keeps the full design for standard errors.
  subset(r3_health_analysis_sample)

#### Partnership biography ####
biography_self_rated_health_model <- svyglm(
  r3_self_rated_health_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)

biography_depressive_symptoms_model <- svyglm(
  r3_depressive_symptoms_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)

# Functional limitations is a count, so it uses a quasi-Poisson model.
biography_functional_limitations_model <- svyglm(
  r3_functional_limitations ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = quasipoisson()
)

#### Partnership history ####
history_self_rated_health_model <- svyglm(
  r3_self_rated_health_z ~ partnership_history + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)

history_depressive_symptoms_model <- svyglm(
  r3_depressive_symptoms_z ~ partnership_history + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)

history_functional_limitations_model <- svyglm(
  r3_functional_limitations ~ partnership_history + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = quasipoisson()
)

#### Appendix B Table 1 ####
# Estimates with stars, and standard errors below.
theme_gtsummary_journal("qjecon")

biography_table <- tbl_merge(
  list(
    tbl_regression(biography_self_rated_health_model),
    tbl_regression(biography_depressive_symptoms_model),
    tbl_regression(biography_functional_limitations_model, exponentiate = TRUE)
  ),
  tab_spanner = c("**Self-rated health**", "**Depressive Symptoms**",
                  "**Functional Limitations**")
) |>
  modify_table_body(
    ~ bind_rows(
      tibble(label = "A. Partnership biography"),
      .x |>
        filter(variable %in% c("r3_n_marriages", "r3_n_cohabitations",
                               "r3_ever_widowed")) |>
        mutate(
          # Rate-ratio standard errors use the delta method.
          std.error_3 = estimate_3 * std.error_3,
          label = case_when(
            variable == "r3_n_marriages" ~ "Number of marriages",
            variable == "r3_n_cohabitations" ~
              "Number of cohabitations (premarital + non-marital)",
            variable == "r3_ever_widowed" ~ "Ever Widowed"
          )
        ),
      tibble(
        label = c("n", "Deviance explained"),
        estimate_1 = c(
          nrow(biography_self_rated_health_model$model),
          1 - biography_self_rated_health_model$deviance /
            biography_self_rated_health_model$null.deviance
        ),
        estimate_2 = c(
          nrow(biography_depressive_symptoms_model$model),
          1 - biography_depressive_symptoms_model$deviance /
            biography_depressive_symptoms_model$null.deviance
        ),
        estimate_3 = c(
          nrow(biography_functional_limitations_model$model),
          1 - biography_functional_limitations_model$deviance /
            biography_functional_limitations_model$null.deviance
        )
      )
    )
  )

history_table <- tbl_merge(
  list(
    tbl_regression(history_self_rated_health_model),
    tbl_regression(history_depressive_symptoms_model),
    tbl_regression(history_functional_limitations_model, exponentiate = TRUE)
  ),
  tab_spanner = c("**Self-rated health**", "**Depressive Symptoms**",
                  "**Functional Limitations**")
) |>
  modify_table_body(
    ~ bind_rows(
      tibble(label = "B. Partnership history (vs Continuously married)"),
      .x |>
        filter(variable == "partnership_history", !is.na(estimate_1)) |>
        mutate(
          # Rate-ratio standard errors use the delta method.
          std.error_3 = estimate_3 * std.error_3
        ),
      tibble(
        label = c("n", "Deviance explained"),
        estimate_1 = c(
          nrow(history_self_rated_health_model$model),
          1 - history_self_rated_health_model$deviance /
            history_self_rated_health_model$null.deviance
        ),
        estimate_2 = c(
          nrow(history_depressive_symptoms_model$model),
          1 - history_depressive_symptoms_model$deviance /
            history_depressive_symptoms_model$null.deviance
        ),
        estimate_3 = c(
          nrow(history_functional_limitations_model$model),
          1 - history_functional_limitations_model$deviance /
            history_functional_limitations_model$null.deviance
        )
      )
    )
  )

tbl_stack(list(biography_table, history_table)) |>
  modify_header(label = "**Predictor**") |>
  modify_fmt_fun(
    c(starts_with("estimate"), starts_with("std.error")) ~
      label_style_number(digits = 3)
  ) |>
  modify_fmt_fun(
    starts_with("estimate") ~ label_style_number(), rows = label == "n"
  ) |>
  modify_bold(label, rows = is.na(estimate_1)) |>
  remove_footnote_header(everything()) |>
  remove_abbreviation() |>
  modify_caption("Appendix B Table 1") |>
  as_flex_table() |>
  width(j = 1, width = 2.6) |>
  width(j = 2:4, width = 1.2) |>
  save_as_docx(
    path = "tables_figures/appendix_tableB1_health_correlates.docx",
    pr_section = prop_section(page_size = page_size(width = 8.5, height = 11))
  )
