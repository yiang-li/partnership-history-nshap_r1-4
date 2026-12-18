# Author: Yiang Li
# Check whether the Round 3 health results depend on analytic choices.
library(dplyr)
library(survey)
options(survey.lonely.psu = "adjust")

core_data <- readRDS("../tmp/nshap_core.rds") |>
  mutate(
    r3_ever_widowed = as.integer(r3_ever_widowed),
    # Continuously married is the reference group in every typology.
    partnership_history_11 = factor(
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
    ),
    partnership_history_7 = factor(
      r3_part_history_7,
      levels = c(
        "Continuously married",
        "Remarried",
        "Divorced/separated",
        "Ever Widowed",
        "Currently cohabiting",
        "Formerly cohabited",
        "Never partnered"
      )
    ),
    partnership_history_14 = factor(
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
  )

#### Round 3 survey domains ####
round3_analysis_design <- svydesign(
  ids = ~r3_cluster,
  strata = ~r3_stratum,
  weights = ~r3_weight,
  data = filter(core_data, !is.na(r3_weight), !is.na(r3_stratum),
                !is.na(r3_cluster)),
  nest = TRUE
) |>
  # Subsetting keeps the full design for standard errors.
  subset(r3_health_analysis_sample)
round3_age_eligible_design <- subset(
  round3_analysis_design,
  birth_year >= 1920 & birth_year <= 1965
)
round3_known_dissolution_design <- subset(
  round3_analysis_design, !r3_unknown_dissolution
)
round3_partnered_design <- subset(
  round3_analysis_design, r3_part_history_11 != "Never partnered"
)

#### Primary models ####
primary_self_rated_health_biography <- svyglm(
  r3_self_rated_health_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)
primary_depressive_symptoms_biography <- svyglm(
  r3_depressive_symptoms_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)
# Functional limitations is a count, so it uses a quasi-Poisson model.
primary_functional_limitations_biography <- svyglm(
  r3_functional_limitations ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = quasipoisson()
)

primary_self_rated_health_history_11 <- svyglm(
  r3_self_rated_health_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)
primary_depressive_symptoms_history_11 <- svyglm(
  r3_depressive_symptoms_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)
primary_functional_limitations_history_11 <- svyglm(
  r3_functional_limitations ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = quasipoisson()
)

#### Born 1920-1965 ####
age_eligible_self_rated_health_biography <- svyglm(
  r3_self_rated_health_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_age_eligible_design,
  family = gaussian()
)
age_eligible_depressive_symptoms_biography <- svyglm(
  r3_depressive_symptoms_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_age_eligible_design,
  family = gaussian()
)
age_eligible_functional_limitations_biography <- svyglm(
  r3_functional_limitations ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_age_eligible_design,
  family = quasipoisson()
)

age_eligible_self_rated_health_history_11 <- svyglm(
  r3_self_rated_health_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_age_eligible_design,
  family = gaussian()
)
age_eligible_depressive_symptoms_history_11 <- svyglm(
  r3_depressive_symptoms_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_age_eligible_design,
  family = gaussian()
)
age_eligible_functional_limitations_history_11 <- svyglm(
  r3_functional_limitations ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_age_eligible_design,
  family = quasipoisson()
)

#### Exclude unknown dissolution ####
known_dissolution_self_rated_health_biography <- svyglm(
  r3_self_rated_health_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_known_dissolution_design,
  family = gaussian()
)
known_dissolution_depressive_symptoms_biography <- svyglm(
  r3_depressive_symptoms_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_known_dissolution_design,
  family = gaussian()
)
known_dissolution_functional_limitations_biography <- svyglm(
  r3_functional_limitations ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_known_dissolution_design,
  family = quasipoisson()
)

known_dissolution_self_rated_health_history_11 <- svyglm(
  r3_self_rated_health_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_known_dissolution_design,
  family = gaussian()
)
known_dissolution_depressive_symptoms_history_11 <- svyglm(
  r3_depressive_symptoms_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_known_dissolution_design,
  family = gaussian()
)
known_dissolution_functional_limitations_history_11 <- svyglm(
  r3_functional_limitations ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_known_dissolution_design,
  family = quasipoisson()
)

#### Exclude never partnered ####
partnered_self_rated_health_biography <- svyglm(
  r3_self_rated_health_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_partnered_design,
  family = gaussian()
)
partnered_depressive_symptoms_biography <- svyglm(
  r3_depressive_symptoms_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_partnered_design,
  family = gaussian()
)
partnered_functional_limitations_biography <- svyglm(
  r3_functional_limitations ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  design = round3_partnered_design,
  family = quasipoisson()
)

partnered_self_rated_health_history_11 <- svyglm(
  r3_self_rated_health_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_partnered_design,
  family = gaussian()
)
partnered_depressive_symptoms_history_11 <- svyglm(
  r3_depressive_symptoms_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_partnered_design,
  family = gaussian()
)
partnered_functional_limitations_history_11 <- svyglm(
  r3_functional_limitations ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_partnered_design,
  family = quasipoisson()
)

#### Unweighted Round 3 ####
unweighted_self_rated_health_biography <- glm(
  r3_self_rated_health_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  data = filter(core_data, r3_health_analysis_sample),
  family = gaussian()
)
unweighted_depressive_symptoms_biography <- glm(
  r3_depressive_symptoms_z ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  data = filter(core_data, r3_health_analysis_sample),
  family = gaussian()
)
unweighted_functional_limitations_biography <- glm(
  r3_functional_limitations ~ r3_n_marriages + r3_n_cohabitations +
    r3_ever_widowed + r3_age + r3_female + r3_education + r3_ethnicity,
  data = filter(core_data, r3_health_analysis_sample),
  family = quasipoisson()
)

unweighted_self_rated_health_history_11 <- glm(
  r3_self_rated_health_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  data = filter(core_data, r3_health_analysis_sample),
  family = gaussian()
)
unweighted_depressive_symptoms_history_11 <- glm(
  r3_depressive_symptoms_z ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  data = filter(core_data, r3_health_analysis_sample),
  family = gaussian()
)
unweighted_functional_limitations_history_11 <- glm(
  r3_functional_limitations ~ partnership_history_11 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  data = filter(core_data, r3_health_analysis_sample),
  family = quasipoisson()
)

#### Seven-category history ####
self_rated_health_history_7 <- svyglm(
  r3_self_rated_health_z ~ partnership_history_7 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)
depressive_symptoms_history_7 <- svyglm(
  r3_depressive_symptoms_z ~ partnership_history_7 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)
functional_limitations_history_7 <- svyglm(
  r3_functional_limitations ~ partnership_history_7 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = quasipoisson()
)

#### Fourteen-category history ####
self_rated_health_history_14 <- svyglm(
  r3_self_rated_health_z ~ partnership_history_14 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)
depressive_symptoms_history_14 <- svyglm(
  r3_depressive_symptoms_z ~ partnership_history_14 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = gaussian()
)
# A category with no one reporting a limitation has no usable estimate.
functional_limitations_history_14 <- svyglm(
  r3_functional_limitations ~ partnership_history_14 + r3_age + r3_female +
    r3_education + r3_ethnicity,
  design = round3_analysis_design,
  family = quasipoisson()
)
