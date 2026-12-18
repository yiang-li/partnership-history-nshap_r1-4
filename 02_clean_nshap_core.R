# Author: Yiang Li
# Harmonize core measures and survey variables across the four rounds.
library(dplyr)
library(haven)

#### Core interviews ####
core_data <- bind_rows(
  read_dta("../data/nshap_w1_core.dta",
           col_select = c(su_id, int_start, gender, ethgrp, educ, ageyear)) |>
    zap_labels() |>
    transmute(
      su_id, interview_round = 1,
      # int_start counts months from January 1960
      interview_month = as.integer(int_start) %% 12 + 1,
      interview_year = 1960 + as.integer(int_start) %/% 12,
      # gender 1 male, 2 female
      gender,
      # ethgrp NA missing, 1 white, 2 black, 3 hispanic non-black, 4 other
      ethnicity = ethgrp,
      # educ 1 less than high school, 2 high school, 3 some college,
      # 4 bachelor's or more
      education = educ,
      # ageyear is the birth year, 1911-1991
      birth_year = ageyear
    ),
  read_dta("../data/nshap_w2_core.dta",
           col_select = c(su_id, int_start, gender, ethgrp, educ, ageyear)) |>
    zap_labels() |>
    transmute(
      su_id, interview_round = 2,
      interview_month = as.integer(int_start) %% 12 + 1,
      interview_year = 1960 + as.integer(int_start) %/% 12,
      gender, ethnicity = ethgrp, education = educ, birth_year = ageyear
    ),
  read_dta("../data/nshap_w3_core.dta",
           col_select = c(su_id, int_start, gender, ethgrp, educ, ageyear, age,
                          physhlth, notgetgo, noteat, fltdep, flteff, nosleep,
                          washapy, waslonly, unfriend, enjlife, fltsad, dislikd,
                          walkroom, dressing, bathing, eating, inoutbed, toilet,
                          weight_adj, stratum, cluster)) |>
    zap_labels() |>
    mutate(
      interview_round = 3,
      interview_month = as.integer(int_start) %% 12 + 1,
      interview_year = 1960 + as.integer(int_start) %/% 12,
      across(
        # 1 rarely or none of the time, 2 some of the time, 3 occasionally,
        # 4 most of the time, .a,.b,.h missing
        all_of(c(
          "notgetgo", "noteat", "fltdep", "flteff", "nosleep", "washapy",
          "waslonly", "unfriend", "enjlife", "fltsad", "dislikd"
        )),
        # Scored 0-2, with 3 and 4 both 2.
        ~ case_when(
          .x == 1 ~ 0,
          .x == 2 ~ 1,
          .x %in% c(3, 4) ~ 2
        )
      ),
      # Feeling happy and enjoying life are reverse scored.
      across(
        all_of(c("washapy", "enjlife")),
        ~ 2 - .x
      ),
      across(
        # 0 no difficulty, 1 some, 2 much, 3 unable, .b missing
        all_of(c(
          "walkroom", "dressing", "bathing", "eating", "inoutbed", "toilet"
        )),
        # Any difficulty counts as a limitation.
        ~ case_when(
          .x == 0 ~ 0,
          .x %in% 1:3 ~ 1
        )
      ),
      # physhlth 1 poor, 2 fair, 3 good, 4 very good, 5 excellent, .b missing
      r3_self_rated_health = physhlth,
      # A score needs every item answered.
      r3_depressive_symptoms = if_else(
        if_all(all_of(c(
          "notgetgo", "noteat", "fltdep", "flteff", "nosleep", "washapy",
          "waslonly", "unfriend", "enjlife", "fltsad", "dislikd"
        )), ~ !is.na(.x)),
        rowSums(pick(all_of(c(
          "notgetgo", "noteat", "fltdep", "flteff", "nosleep", "washapy",
          "waslonly", "unfriend", "enjlife", "fltsad", "dislikd"
        )))),
        NA
      ),
      r3_functional_limitations = if_else(
        if_all(all_of(c(
          "walkroom", "dressing", "bathing", "eating", "inoutbed", "toilet"
        )), ~ !is.na(.x)),
        rowSums(pick(all_of(c(
          "walkroom", "dressing", "bathing", "eating", "inoutbed", "toilet"
        )))),
        NA
      ),
      # age 24-97
      r3_age = age,
      r3_female = as.integer(gender == 2),
      r3_ethnicity = factor(
        ethgrp,
        levels = 1:4,
        labels = c("NH White", "NH Black", "Hispanic", "Other")
      ),
      r3_education = factor(
        educ,
        levels = 1:4,
        labels = c(
          "< High School", "High School", "Some College",
          "Bachelor +"
        )
      ),
      # weight_adj 0.08-5.40. No design variable is missing.
      r3_weight = as.numeric(weight_adj),
      r3_stratum = as.numeric(stratum),
      r3_cluster = as.numeric(cluster)
    ) |>
    select(
      su_id, interview_round, interview_month, interview_year, gender,
      ethnicity = ethgrp, education = educ, birth_year = ageyear,
      starts_with("r3_")
    ),
  read_dta("../data/nshap_r4_core.dta", col_select = c(su_id, int_start)) |>
    left_join(
      read_dta(
        "../data/2024_03_20_nshap_r4_raw_plus_lbq.dta",
        col_select = c(su_id, ageyear, gender, educ, raceh, intyr)
      ),
      by = "su_id"
    ) |>
    left_join(
      read_dta("../data/r4_newrespondents_gender_ethgrp_educ.dta") |>
        # Supplement educ uses the core codes, none missing.
        transmute(su_id, supplement_education = educ),
      by = "su_id"
    ) |>
    zap_labels() |>
    transmute(
      su_id, interview_round = 4,
      interview_month = as.integer(int_start) %% 12 + 1,
      # The raw intyr fills in when the core file has no date.
      # intyr 2021-2023
      interview_year = if_else(!is.na(int_start),
                               1960 + as.integer(int_start) %/% 12,
                               as.numeric(intyr)),
      # gender uses the core codes
      gender,
      # raceh uses the core ethgrp codes, NA for 12
      ethnicity = as.numeric(raceh),
      # Raw educ is wrong for new respondents, so the supplement comes first.
      # educ uses the core codes, NA for 11
      education = coalesce(supplement_education, educ),
      # ageyear 1920-1990
      birth_year = ageyear
    )
)

# Demographics come from the latest round that reports them.
core_data <- core_data |>
  arrange(su_id, interview_round) |>
  group_by(su_id) |>
  mutate(
    interview_month = last(interview_month),
    interview_year = last(interview_year),
    birth_year = last(birth_year[!is.na(birth_year)], default = NA),
    gender = last(gender[!is.na(gender)], default = NA),
    ethnicity = last(ethnicity[!is.na(ethnicity)], default = NA),
    education = last(education[!is.na(education)], default = NA),
    across(
      starts_with("r3_"),
      ~ first(.x[!is.na(.x)], default = NA)
    )
  ) |>
  slice_tail(n = 1) |>
  ungroup() |>
  mutate(
    # Birth years outside 1920-1965 get no cohort.
    birth_cohort = factor(
      case_when(
        birth_year >= 1920 & birth_year <= 1947 ~ "Silent Generation",
        birth_year >= 1948 & birth_year <= 1965 ~ "Baby Boom"
      ),
      levels = c("Silent Generation", "Baby Boom")
    ),
    ethnicity = factor(
      ethnicity,
      levels = 1:4,
      labels = c("NH White", "NH Black", "Hispanic", "Other")
    ),
    education = factor(
      education,
      levels = 1:4,
      labels = c(
        "< High School", "High School", "Some College",
        "Bachelor +"
      )
    )
  )

#### Round 3 partnership histories ####
# The history after Round 3, with the final file's rules, for the health
# analyses.
round3_history <- readRDS("../tmp/nshap_partnership_history_round3.rds")
# current_status is the Round 3 maritlst after the two corrections in 01.
round3_status <- readRDS("../tmp/nshap_marital_status_round3.rds")

round3_typologies <- bind_rows(
  round3_history,
  round3_status |>
    filter(
      # Separated or divorced adds a marriage only with no relationship at all.
      (current_status %in% 3:4 &
         !su_id %in% filter(round3_history,
                            !is.na(marbeginm) | !is.na(marbeginy) |
                              !is.na(marendm) | !is.na(marendy) |
                              coalesce(marriage_record, 0) == 1 |
                              !is.na(cobeginm) | !is.na(cobeginy) |
                              !is.na(coendm) | !is.na(coendy) |
                              coalesce(cohabitation_record, 0) == 1 |
                              coalesce(cohabitation_current_record, 0) == 1
                            )$su_id) |
        # Widowed adds one only if no partner died and no marriage is going.
        (current_status == 5 &
           !su_id %in% filter(round3_history,
                              coalesce(mstatus, 0) == 4 |
                                coalesce(marriage_end_type, 0) == 1 |
                                coalesce(partner_died, 0) == 1)$su_id &
           !su_id %in% filter(round3_history,
                              !is.na(marbeginm) | !is.na(marbeginy) |
                                coalesce(marriage_record, 0) == 1,
                              !coalesce(marriage_ended_record == 1, FALSE),
                              !(mstatus %in% 2:4))$su_id) |
        (current_status == 6 & !su_id %in% round3_history$su_id)
    ) |>
    transmute(
      su_id, round = 3,
      marriage_record = if_else(current_status %in% 3:5, 1, NA),
      marriage_ended_record = if_else(current_status %in% 3:5, 1, NA),
      mstatus = case_when(
        current_status == 3 ~ 3,
        current_status == 4 ~ 2,
        current_status == 5 ~ 4,
        TRUE ~ 5
      ),
      int_month = update_month,
      int_year = update_year
    )
) |>
  semi_join(round3_status, by = "su_id") |>
  mutate(row_order = row_number()) |>
  group_by(su_id, marbeginy) |>
  arrange(desc(rowSums(!is.na(pick(-c(status_implied,
                                      lived_together_after_end))))),
          .by_group = TRUE) |>
  filter(row_number() == 1 | is.na(marbeginy) |
           !is.na(marendy) | !is.na(marendm) |
           sum(is.na(marendy) & is.na(marendm)) <= 1 |
           n_distinct(round[is.na(marendy) & is.na(marendm)]) <= 1 |
           n_distinct(marbeginm[is.na(marendy) & is.na(marendm)],
                      na.rm = TRUE) > 1) |>
  group_by(su_id, marendy, mstatus) |>
  arrange(desc(rowSums(!is.na(pick(-c(status_implied,
                                      lived_together_after_end))))),
          .by_group = TRUE) |>
  filter(row_number() == 1 | is.na(marendy) | n() <= 1 |
           n_distinct(round) <= 1 |
           n_distinct(marbeginy, na.rm = TRUE) > 1 |
           n_distinct(marendm, na.rm = TRUE) > 1) |>
  ungroup() |>
  arrange(row_order) |>
  select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
         cobeginm, cobeginy, coendm, coendy, int_month, int_year, pgender,
         round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end, page, pagerel,
         fstsexy, status_implied, loop_number, marriage_end_type) |>
  left_join(
    round3_status |> select(su_id, current_status),
    by = "su_id"
  ) |>
  mutate(
    mstatus = case_when(
      !is.na(mstatus) ~ mstatus,
      marriage_end_type == 1 ~ 4,
      marriage_end_type == 2 ~ 2,
      marriage_end_type == 3 ~ 3,
      (!is.na(marbeginy) | !is.na(marbeginm) |
         coalesce(marriage_record, 0) == 1) &
        !coalesce(marriage_ended_record == 1, FALSE) &
        is.na(marendy) & is.na(marendm) &
        is.na(coendm) & is.na(coendy) ~ 1,
      is.na(marbeginy) & is.na(marbeginm) &
        is.na(marendy) & is.na(marendm) &
        coalesce(marriage_record, 0) != 1 ~ 5
    ),
    has_mar = !is.na(marbeginm) | !is.na(marbeginy) |
      !is.na(marendm) | !is.na(marendy) |
      coalesce(marriage_record, 0) == 1,
    # A marriage row is a cohabitation only if they lived together first.
    has_coh = if_else(
      has_mar, coalesce(livebfmr == 1, FALSE),
      !is.na(cobeginm) | !is.na(cobeginy) | !is.na(coendm) | !is.na(coendy) |
        coalesce(cohabitation_current_record, 0) == 1 |
        coalesce(cohabitation_record, 0) == 1
    ),
    cobeginm = if_else(has_mar & !has_coh, NA, cobeginm),
    cobeginy = if_else(has_mar & !has_coh, NA, cobeginy),
    relationship_order = case_when(
      has_mar ~ coalesce(marbeginy, marendy, int_year),
      has_coh ~ coalesce(cobeginy, coendy, int_year),
      TRUE ~ int_year
    )
  ) |>
  group_by(su_id, mstatus, marbeginy, marbeginm, marendy, marendm) |>
  arrange(desc(rowSums(!is.na(pick(-c(status_implied,
                                      lived_together_after_end))))),
          .by_group = TRUE) |>
  filter(!has_mar | n_distinct(round) == 1 | row_number() == 1) |>
  group_by(su_id, marbeginy, marbeginm) |>
  filter(!has_mar | is.na(marbeginy) | is.na(marbeginm) |
           coalesce(marriage_ended_record, 0) == 1 | !is.na(marendy) |
           !is.na(marendm) | mstatus %in% 2:4 |
           !any(has_mar & (coalesce(marriage_ended_record, 0) == 1 |
                             !is.na(marendy) | !is.na(marendm) |
                             mstatus %in% 2:4))) |>
  group_by(su_id) |>
  mutate(
    snapshot_scid = case_when(
      has_mar ~ rank(if_else(has_mar, relationship_order * 100 +
                               coalesce(marbeginm, 0), NA),
                     ties.method = "first", na.last = "keep"),
      has_coh ~ 100 + rank(if_else(has_coh, relationship_order * 100 +
                                     coalesce(cobeginm, 0), NA),
                           ties.method = "first", na.last = "keep"),
      TRUE ~ 200 + rank(if_else(!has_mar & !has_coh, round, NA),
                        ties.method = "first", na.last = "keep")
    ),
    intact_marriage = has_mar &
      !coalesce(marriage_ended_record == 1, FALSE) &
      is.na(marendm) & is.na(marendy) &
      (is.na(mstatus) | mstatus == 1),
    last_intact_marriage = max(
      if_else(intact_marriage, snapshot_scid, -Inf)
    ),
    mstatus = case_when(
      intact_marriage & snapshot_scid == last_intact_marriage &
        current_status == 3 ~ 3,
      intact_marriage & snapshot_scid == last_intact_marriage &
        current_status == 4 ~ 2,
      intact_marriage & snapshot_scid == last_intact_marriage &
        current_status == 5 ~ 4,
      intact_marriage & current_status != 1 & mstatus == 1 ~ NA,
      intact_marriage & current_status == 1 &
        snapshot_scid != last_intact_marriage & mstatus == 1 ~ NA,
      TRUE ~ mstatus
    ),
    marriage_ended_record = case_when(
      intact_marriage & current_status != 1 ~ 1,
      intact_marriage & current_status == 1 &
        snapshot_scid != last_intact_marriage ~ 1,
      TRUE ~ marriage_ended_record
    ),
    intact_cohabitation = has_coh &
      !coalesce(cohabitation_ended_record == 1, FALSE) &
      (coalesce(cohabitation_current_record, 0) == 1 |
         (!has_mar & is.na(coendm) & is.na(coendy))),
    last_intact_cohabitation = max(
      if_else(intact_cohabitation, snapshot_scid, -Inf)
    ),
    cohabitation_current_record = case_when(
      intact_cohabitation & current_status == 2 &
        snapshot_scid == last_intact_cohabitation ~ 1,
      intact_cohabitation ~ NA,
      TRUE ~ cohabitation_current_record
    ),
    cohabitation_ended_record = case_when(
      intact_cohabitation &
        !(current_status == 2 &
            snapshot_scid == last_intact_cohabitation) ~ 1,
      TRUE ~ cohabitation_ended_record
    )
  ) |>
  ungroup() |>
  mutate(
    end_reason = case_when(
      has_mar & mstatus == 4 ~ "widowed",
      has_mar & mstatus %in% c(2, 3) ~ "divorced_separated",
      has_mar & (!is.na(marendy) | !is.na(marendm) |
                   coalesce(marriage_ended_record, 0) == 1) ~
        "ended_unknown",
      has_mar ~ NA,
      has_coh & partner_died == 1 ~ "partner_died",
      has_coh & partner_died == 2 ~ "ended_other",
      has_coh & (!is.na(coendy) | !is.na(coendm) |
                   coalesce(cohabitation_ended_record, 0) == 1) ~
        "ended_unknown"
    ),
    mar_ended = has_mar &
      (!is.na(end_reason) | coalesce(marriage_ended_record, 0) == 1),
    coh_ended = case_when(
      !has_coh ~ FALSE,
      coalesce(cohabitation_current_record, 0) == 1 ~ FALSE,
      coalesce(cohabitation_ended_record, 0) == 1 ~ TRUE,
      has_mar ~ TRUE,
      !is.na(coendy) | !is.na(coendm) ~ TRUE,
      TRUE ~ FALSE
    )
  ) |>
  group_by(su_id) |>
  filter(has_mar | has_coh | (!any(has_mar | has_coh) & row_number() == 1)) |>
  summarise(
    n_marriages = sum(has_mar),
    n_cohabitations = sum(has_coh),
    n_nonmarital_cohabitations = sum(has_coh & !has_mar),
    n_divorced_separated = sum(has_mar & end_reason == "divorced_separated",
                               na.rm = TRUE),
    n_widowed = sum(has_mar & end_reason == "widowed", na.rm = TRUE),
    n_ended_unknown = sum(has_mar & end_reason == "ended_unknown",
                          na.rm = TRUE),
    # A widowed Round 3 status counts as ever widowed.
    ever_widowed = any((has_mar & end_reason == "widowed") |
                         current_status == 5, na.rm = TRUE),
    any_intact_marriage = any(has_mar & !mar_ended),
    any_intact_cohabitation = any(has_coh & !coh_ended),
    .groups = "drop"
  ) |>
  transmute(
    su_id,
    r3_part_history_14 = case_when(
      n_marriages == 0 & n_nonmarital_cohabitations == 0 ~
        "Never partnered",
      n_marriages == 0 & n_nonmarital_cohabitations == 1 &
        any_intact_cohabitation ~
        "Continuously cohabiting",
      n_marriages == 0 & n_nonmarital_cohabitations >= 2 &
        any_intact_cohabitation ~
        "Cohabiting, after prior cohabitation(s)",
      n_marriages == 0 ~
        "Formerly cohabited, never married",
      n_marriages == 1 & any_intact_marriage ~
        "Continuously married",
      n_marriages >= 2 & any_intact_marriage & n_divorced_separated == 1 &
        n_widowed == 0 & n_ended_unknown == 0 ~
        "Remarried, after divorce/separation",
      n_marriages >= 2 & any_intact_marriage & n_widowed == 1 &
        n_divorced_separated == 0 & n_ended_unknown == 0 ~
        "Remarried, after widowhood",
      n_marriages >= 2 & any_intact_marriage & n_ended_unknown == 0 ~
        "Remarried, after multiple dissolutions",
      n_marriages >= 2 & any_intact_marriage ~
        "Remarried, prior dissolution(s) unknown",
      !any_intact_marriage & any_intact_cohabitation ~
        "Cohabiting, formerly married",
      !any_intact_marriage & n_divorced_separated == 1 & n_widowed == 0 &
        n_ended_unknown == 0 ~
        "Divorced/separated",
      !any_intact_marriage & n_widowed == 1 & n_divorced_separated == 0 &
        n_ended_unknown == 0 ~
        "Widowed",
      !any_intact_marriage & n_ended_unknown == 0 ~
        "Formerly married, multiple dissolutions",
      !any_intact_marriage ~
        "Formerly married, dissolution(s) unknown"
    ),
    r3_part_history_11 = case_when(
      n_marriages == 0 & n_nonmarital_cohabitations == 0 ~ "Never partnered",
      n_marriages == 0 & any_intact_cohabitation ~ "Cohabiting, never married",
      n_marriages == 0 ~ "Formerly cohabited, never married",
      n_marriages == 1 & any_intact_marriage ~ "Continuously married",
      n_marriages >= 2 & any_intact_marriage & n_divorced_separated == 1 &
        n_widowed == 0 & n_ended_unknown == 0 ~
        "Remarried, after divorce/separation",
      n_marriages >= 2 & any_intact_marriage & n_widowed == 1 &
        n_divorced_separated == 0 & n_ended_unknown == 0 ~
        "Remarried, after widowhood",
      n_marriages >= 2 & any_intact_marriage ~
        "Remarried, multiple or unknown dissolutions",
      !any_intact_marriage & any_intact_cohabitation ~
        "Cohabiting, formerly married",
      !any_intact_marriage & n_divorced_separated == 1 & n_widowed == 0 &
        n_ended_unknown == 0 ~ "Divorced/separated",
      !any_intact_marriage & n_widowed == 1 & n_divorced_separated == 0 &
        n_ended_unknown == 0 ~ "Widowed",
      !any_intact_marriage ~
        "Formerly married, multiple or unknown dissolutions"
    ),
    r3_part_history_7 = case_when(
      n_marriages == 0 & n_nonmarital_cohabitations == 0 ~ "Never partnered",
      n_marriages == 0 & any_intact_cohabitation ~ "Currently cohabiting",
      n_marriages == 0 ~ "Formerly cohabited",
      any_intact_marriage & n_marriages == 1 ~ "Continuously married",
      any_intact_marriage ~ "Remarried",
      !any_intact_marriage & any_intact_cohabitation ~ "Currently cohabiting",
      !any_intact_marriage & n_widowed >= 1 ~ "Ever Widowed",
      !any_intact_marriage ~ "Divorced/separated"
    ),
    r3_unknown_dissolution = n_ended_unknown > 0,
    r3_n_marriages = n_marriages,
    r3_n_cohabitations = n_cohabitations,
    r3_ever_widowed = ever_widowed
  )

#### Respondent partnership histories ####
core_data <- core_data |>
  left_join(
    readRDS("output/nshap_par_hisr1234.rds") |>
      left_join(
        core_data |>
          filter(!is.na(interview_year)) |>
          transmute(
            su_id,
            # An interview with no month is set at midyear.
            latest_interview_date = interview_year +
              (coalesce(interview_month, 6) - 1) / 12,
            birth_year
          ),
        by = "su_id"
      ) |>
      mutate(
        # A year-only date is set at midyear, or next to a same-year date.
        marriage_start = marbeginy + (case_when(
          !is.na(marbeginm) ~ marbeginm,
          has_mar & has_coh & is.na(cobeginm) &
            !is.na(marbeginy) & marbeginy == cobeginy ~ 6,
          has_mar & has_coh & !is.na(cobeginm) &
            !is.na(marbeginy) & marbeginy == cobeginy ~
            pmin(12, cobeginm + 1),
          !is.na(marbeginy) & !is.na(marendy) &
            marbeginy == marendy ~ pmax(1, coalesce(marendm, 6) - 1),
          TRUE ~ 6
        ) - 1) / 12,
        marriage_end = marendy + (case_when(
          !is.na(marendm) ~ marendm,
          !is.na(marendy) & !is.na(marbeginy) & marendy == marbeginy ~
            pmin(12, coalesce(marbeginm, 6) + 1),
          TRUE ~ 6
        ) - 1) / 12,
        cohabitation_start = cobeginy + (case_when(
          !is.na(cobeginm) ~ cobeginm,
          has_mar & has_coh & is.na(marbeginm) &
            !is.na(cobeginy) & cobeginy == marbeginy ~ 5,
          has_mar & has_coh & !is.na(marbeginm) &
            !is.na(cobeginy) & cobeginy == marbeginy ~
            pmax(1, marbeginm - 1),
          !is.na(cobeginy) & !is.na(coendy) & cobeginy == coendy ~
            pmax(1, coalesce(coendm, 6) - 1),
          TRUE ~ 6
        ) - 1) / 12,
        cohabitation_end = coendy + (case_when(
          !is.na(coendm) ~ coendm,
          !is.na(coendy) & !is.na(cobeginy) & coendy == cobeginy ~
            pmin(12, coalesce(cobeginm, 6) + 1),
          TRUE ~ 6
        ) - 1) / 12,
        # A union still going runs to the latest interview.
        marriage_years = case_when(
          !has_mar | is.na(marriage_start) ~ NA,
          mar_ended & is.na(marriage_end) ~ NA,
          mar_ended ~ marriage_end - marriage_start,
          !mar_ended ~ latest_interview_date - marriage_start
        ),
        # Premarital cohabitation ends at marriage.
        cohabitation_years = case_when(
          !has_coh | is.na(cohabitation_start) ~ NA,
          has_mar & !is.na(marriage_start) ~
            marriage_start - cohabitation_start,
          has_mar ~ NA,
          !is.na(cohabitation_end) ~ cohabitation_end - cohabitation_start,
          coh_ended ~ NA,
          !coh_ended ~ latest_interview_date - cohabitation_start
        ),
        # Dates before age 12 are unusable.
        marriage_years = if_else(
          coalesce(marriage_start - birth_year < 12, FALSE), NA, marriage_years
        ),
        cohabitation_years = if_else(
          coalesce(cohabitation_start - birth_year < 12, FALSE), NA,
          cohabitation_years
        ),
        marriage_start = if_else(
          coalesce(marriage_start - birth_year < 12, FALSE), NA, marriage_start
        ),
        cohabitation_start = if_else(
          coalesce(cohabitation_start - birth_year < 12, FALSE), NA,
          cohabitation_start
        )
      ) |>
      arrange(su_id, marriage_start) |>
      group_by(su_id) |>
      # Overlapping years count once in the totals.
      mutate(
        marriage_years_added = pmax(
          0, marriage_start + marriage_years -
            pmax(marriage_start, cummax(coalesce(
              lag(marriage_start + marriage_years), -Inf
            )))
        )
      ) |>
      arrange(su_id, cohabitation_start) |>
      mutate(
        cohabitation_years_added = pmax(
          0, cohabitation_start + cohabitation_years -
            pmax(cohabitation_start, cummax(coalesce(
              lag(if_else(has_coh & !has_mar,
                          cohabitation_start + cohabitation_years, NA)), -Inf
            )))
        )
      ) |>
      ungroup() |>
      arrange(su_id, scid) |>
      group_by(su_id) |>
      summarise(
        part_history_14 = first(part_history_14),
        part_history_11 = first(part_history_11),
        part_history_7 = first(part_history_7),
        n_partnership_records = sum(has_mar | has_coh),
        n_marriages = sum(has_mar),
        n_cohabitations = sum(has_coh),
        n_nonmarital_cohabitations = sum(has_coh & !has_mar),
        n_marriages_divorced_separated = sum(
          has_mar & end_reason == "divorced_separated",
          na.rm = TRUE
        ),
        n_marriages_widowed = sum(
          has_mar & end_reason == "widowed",
          na.rm = TRUE
        ),
        # A widowed, separated or divorced latest status also counts.
        ever_widowed = any(
          (has_mar & end_reason == "widowed") | maritlst_latest == 5,
          na.rm = TRUE
        ),
        ever_divorced = any(
          (has_mar & end_reason == "divorced_separated") |
            maritlst_latest %in% c(3, 4),
          na.rm = TRUE
        ),
        # Unknown when a marriage lacks the answer and none says yes.
        ever_premarital_cohabitation = case_when(
          any(has_mar & livebfmr == 1, na.rm = TRUE) ~ TRUE,
          any(has_mar & is.na(livebfmr)) ~ NA,
          any(has_mar) ~ FALSE
        ),
        # A first start is unknown if any union of that type lacks a date.
        first_marriage_start = if_else(
          any(has_mar & is.na(marriage_start)), NA,
          min(marriage_start, Inf, na.rm = TRUE)
        ),
        first_cohabitation_start = if_else(
          any(has_coh & is.na(cohabitation_start)), NA,
          min(cohabitation_start, Inf, na.rm = TRUE)
        ),
        first_nonmarital_cohabitation_start = if_else(
          any(has_coh & !has_mar & is.na(cohabitation_start)), NA,
          min(cohabitation_start[has_coh & !has_mar], Inf, na.rm = TRUE)
        ),
        first_premarital_cohabitation_start = if_else(
          any(has_mar & livebfmr == 1 & is.na(cohabitation_start),
              na.rm = TRUE), NA,
          min(cohabitation_start[has_mar & livebfmr == 1], Inf, na.rm = TRUE)
        ),
        # Years from the first premarital cohabitation to that marriage.
        years_cohabiting_before_marriage = if_else(
          any(has_mar & livebfmr == 1 &
                (is.na(cohabitation_start) | is.na(marriage_start)),
              na.rm = TRUE), NA,
          first((marriage_start - cohabitation_start)[which.min(if_else(
            has_mar & livebfmr %in% 1 & !is.na(marriage_start),
            cohabitation_start, NA
          ))])
        ),
        # Means and totals are unknown if any union lacks a duration.
        mean_marriage_years = if_else(
          any(has_mar & is.na(marriage_years)), NA,
          mean(marriage_years[has_mar])
        ),
        mean_nonmarital_cohabitation_years = if_else(
          any(has_coh & !has_mar & is.na(cohabitation_years)), NA,
          mean(cohabitation_years[has_coh & !has_mar])
        ),
        total_marriage_years = if_else(
          any(has_mar & is.na(marriage_years)), NA,
          sum(marriage_years_added[has_mar])
        ),
        total_nonmarital_cohabitation_years = if_else(
          any(has_coh & !has_mar & is.na(cohabitation_years)), NA,
          sum(cohabitation_years_added[has_coh & !has_mar])
        ),
        .groups = "drop"
      ) |>
      mutate(
        across(
          c(
            first_marriage_start, first_cohabitation_start,
            first_nonmarital_cohabitation_start,
            first_premarital_cohabitation_start, mean_marriage_years,
            mean_nonmarital_cohabitation_years
          ),
          ~ if_else(is.infinite(.x) | is.nan(.x), NA, .x)
        ),
        # Same start dates count as cohabitation first if they lived together.
        first_union_type = case_when(
          n_marriages == 0 & n_cohabitations == 0 ~ NA,
          n_cohabitations == 0 ~ "marriage",
          n_marriages == 0 ~ "cohabitation",
          is.na(first_marriage_start) | is.na(first_cohabitation_start) ~ NA,
          first_marriage_start < first_cohabitation_start ~ "marriage",
          first_cohabitation_start < first_marriage_start ~ "cohabitation",
          ever_premarital_cohabitation %in% TRUE ~ "cohabitation"
        )
      ),
    by = "su_id"
  ) |>
  mutate(
    first_union_marriage = first_union_type == "marriage",
    first_union_cohabitation = first_union_type == "cohabitation",
    age_first_marriage = first_marriage_start - birth_year,
    age_first_nonmarital_cohabitation =
      first_nonmarital_cohabitation_start - birth_year,
    age_first_premarital_cohabitation =
      first_premarital_cohabitation_start - birth_year
  ) |>
  left_join(
    round3_typologies,
    by = "su_id"
  ) |>
  mutate(
    # The health sample needs every outcome, covariate, and history measure.
    r3_health_analysis_sample = if_all(
      c(
        r3_self_rated_health, r3_depressive_symptoms,
        r3_functional_limitations, r3_age, r3_female, r3_education,
        r3_ethnicity, r3_weight, r3_stratum, r3_cluster,
        r3_part_history_7, r3_part_history_11, r3_part_history_14,
        r3_n_marriages, r3_n_cohabitations, r3_ever_widowed
      ),
      ~ !is.na(.x)
    ),
    # Outcomes are standardized within the health sample.
    r3_self_rated_health_z = if_else(
      r3_health_analysis_sample,
      (r3_self_rated_health - mean(
        r3_self_rated_health[r3_health_analysis_sample]
      )) / sd(r3_self_rated_health[r3_health_analysis_sample]),
      NA
    ),
    r3_depressive_symptoms_z = if_else(
      r3_health_analysis_sample,
      (r3_depressive_symptoms - mean(
        r3_depressive_symptoms[r3_health_analysis_sample]
      )) / sd(r3_depressive_symptoms[r3_health_analysis_sample]),
      NA
    )
  )

saveRDS(core_data, "../tmp/nshap_core.rds")
