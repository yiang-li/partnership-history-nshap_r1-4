# Author: Yiang Li
# Plot Round 3 health contrasts for the detailed partnership history.
library(dplyr)
library(ggplot2)
library(ggh4x)
library(broom)
library(survey)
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
        r3_part_history_14,
        levels = c(
          "Continuously married",
          "Remarried, after divorce/separation",
          "Remarried, after widowhood",
          "Remarried, after multiple dissolutions",
          "Remarried, prior dissolution(s) unknown",
          "Divorced/separated",
          "Widowed",
          "Formerly married, multiple dissolutions",
          "Formerly married, dissolution(s) unknown",
          "Cohabiting, formerly married",
          "Continuously cohabiting",
          "Cohabiting, after prior cohabitation(s)",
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

#### Panel A: partnership biography ####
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

#### Panel B: partnership history ####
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

#### Contrasts ####
contrast_data <- bind_rows(
  tidy(biography_self_rated_health_model) |>
    mutate(panel = "A. Partnership\nbiography",
           outcome = "Self-rated health",
           residual_df = biography_self_rated_health_model$df.residual),
  tidy(biography_depressive_symptoms_model) |>
    mutate(panel = "A. Partnership\nbiography",
           outcome = "Depressive Symptoms",
           residual_df = biography_depressive_symptoms_model$df.residual),
  tidy(biography_functional_limitations_model) |>
    mutate(panel = "A. Partnership\nbiography",
           outcome = "Functional Limitations",
           residual_df = biography_functional_limitations_model$df.residual),
  tidy(history_self_rated_health_model) |>
    mutate(panel = "B. Partnership\nhistory",
           outcome = "Self-rated health",
           residual_df = history_self_rated_health_model$df.residual),
  tidy(history_depressive_symptoms_model) |>
    mutate(panel = "B. Partnership\nhistory",
           outcome = "Depressive Symptoms",
           residual_df = history_depressive_symptoms_model$df.residual),
  tidy(history_functional_limitations_model) |>
    filter(!startsWith(term, "partnership_history") |
             sub("^partnership_history", "", term) %in%
               filter(round3_analysis_design$variables,
                      r3_functional_limitations > 0)$partnership_history) |>
    mutate(panel = "B. Partnership\nhistory",
           outcome = "Functional Limitations",
           residual_df = history_functional_limitations_model$df.residual)
) |>
  filter(term %in% c("r3_n_marriages", "r3_n_cohabitations",
                     "r3_ever_widowed") |
           startsWith(term, "partnership_history")) |>
  transmute(
    panel,
    outcome = factor(
      outcome,
      levels = c("Self-rated health", "Depressive Symptoms",
                 "Functional Limitations")
    ),
    predictor = factor(
      recode(
        sub("^partnership_history", "", term),
        r3_n_marriages = "Number of marriages",
        r3_n_cohabitations =
          "Number of cohabitations (premarital + non-marital)",
        r3_ever_widowed = "Ever widowed"
      ),
      levels = rev(c(
        "Number of marriages",
        "Number of cohabitations (premarital + non-marital)",
        "Ever widowed",
        "Remarried, after divorce/separation",
        "Remarried, after widowhood",
        "Remarried, after multiple dissolutions",
        "Remarried, prior dissolution(s) unknown",
        "Divorced/separated",
        "Widowed",
        "Formerly married, multiple dissolutions",
        "Formerly married, dissolution(s) unknown",
        "Cohabiting, formerly married",
        "Continuously cohabiting",
        "Cohabiting, after prior cohabitation(s)",
        "Formerly cohabited, never married",
        "Never partnered"
      ))
    ),
    # Count models are shown as rate ratios.
    reported_estimate = if_else(outcome == "Functional Limitations",
                                exp(estimate), estimate),
    # Intervals use t with the design's residual degrees of freedom.
    lower_ci = estimate - qt(.975, residual_df) * std.error,
    upper_ci = estimate + qt(.975, residual_df) * std.error,
    lower_ci = if_else(outcome == "Functional Limitations",
                       exp(lower_ci), lower_ci),
    upper_ci = if_else(outcome == "Functional Limitations",
                       exp(upper_ci), upper_ci),
    reference_value = if_else(outcome == "Functional Limitations", 1, 0)
  )

ggsave(
  "tables_figures/FigureA2.png",
  ggplot(contrast_data, aes(reported_estimate, predictor)) +
    geom_vline(
      data = distinct(contrast_data, panel, outcome, reference_value),
      aes(xintercept = reference_value),
      inherit.aes = FALSE,
      linetype = "dashed",
      color = "grey50"
    ) +
    geom_pointrange(
      aes(xmin = lower_ci, xmax = upper_ci,
          color = lower_ci > reference_value | upper_ci < reference_value)
    ) +
    scale_color_manual(
      values = c(`FALSE` = "grey40", `TRUE` = "firebrick"),
      guide = "none"
    ) +
    facet_grid2(panel ~ outcome, scales = "free", independent = "x",
                space = "free_y", switch = "y") +
    labs(x = NULL, y = NULL) +
    theme_minimal() +
    theme(strip.placement = "outside",
          strip.text.y.left = element_text(angle = 0, size = 11,
                                           face = "bold")),
  width = 12, height = 8.5, dpi = 300, bg = "white"
)
