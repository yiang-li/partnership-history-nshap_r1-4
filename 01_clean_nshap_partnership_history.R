# Author: Yiang Li
# Builds on an earlier draft by Elior Waskow.
# Date: 2026-12-10
# Clean NSHAP Rounds 1-4 partnership histories into one long file.
library(dplyr)
library(haven)
library(tidyr)

#### Round 1 ####
r1_partnerships <- read_dta("../data/nshap_w1_maritalhistory.dta") |>
  zap_missing() |>
  zap_labels() |>
  left_join(
    read_dta("../data/nshap_w1_core.dta",
             col_select = c(su_id, int_start, maritlst, pgender_1)) |>
      zap_labels() |>
      transmute(
        su_id,
        # int_start counts months from January 1960, none missing
        int_month = as.integer(int_start) %% 12 + 1,
        int_year = 1960 + as.integer(int_start) %/% 12,
        # maritlst 1 married, 2 living with a partner, 3 separated, 4 divorced,
        # 5 widowed, 6 never married
        maritlst,
        # pgender_1 .c missing, 1 male, 2 female
        pgender = pgender_1
      ),
    by = "su_id"
  ) |>
  mutate(
    round = 1,
    # A partner still living did not die during the union.
    # cohabliv .a,.b,.c missing, 0 no, 1 yes
    # cdielive .a,.b,.c missing, 0 no, 1 yes
    partner_died = if_else(coalesce(cohabliv == 1, FALSE),
                           coalesce(cdielive, 0), cdielive),
    # Undated divorces and separations end when they stopped living together.
    # mstatus 1 married, 2 divorced, 3 separated, 4 widowed, 5 never married
    # months .a,.b,.c missing, 1-12
    marendm = if_else(mstatus %in% 2:3,
                      coalesce(marendm, coendm), marendm),
    # years .c missing, 1920-2006
    marendy = if_else(mstatus %in% 2:3,
                      coalesce(marendy, coendy), marendy),
    marriage_record = if_else(
      mstatus %in% 1:4 | !is.na(marbeginm) | !is.na(marbeginy) |
        !is.na(marendm) | !is.na(marendy), 1, NA
    ),
    marriage_ended_record = if_else(mstatus %in% 2:4, 1, NA),
    cohabitation_record = if_else(
      # costatus .a,.b,.c missing, 0 no, 1 yes
      costatus == 1 | !is.na(cobeginm) | !is.na(cobeginy) |
        (is.na(marriage_record) & (!is.na(coendm) | !is.na(coendy))) |
        # livebfmr .a,.b,.c missing, 0 no, 1 yes
        (marriage_record == 1 & livebfmr == 1), 1, NA
    ),
    cohabitation_current_record = if_else(costatus == 1, 1, NA),
    cohabitation_ended_record = if_else(
      costatus == 0 & (!is.na(cobeginm) | !is.na(cobeginy) |
                         !is.na(coendm) | !is.na(coendy)),
      1, NA
    ),
    # Still living together on an ended marriage flags the former spouse.
    lived_together_after_end = if_else(
      coalesce(mstatus %in% 2:3 & costatus == 1, FALSE), TRUE, NA
    ),
    row_id = row_number()
  ) |>
  mutate(
    # The core partner gender goes to the only current partner, or with
    # several, to the one matching the core status.
    pgender = if_else(
      (mstatus %in% 1 | costatus %in% 1) &
        (sum(mstatus %in% 1 | costatus %in% 1) == 1 |
           (maritlst == 1 & mstatus %in% 1) |
           (maritlst == 2 & costatus %in% 1)),
      pgender, NA
    ),
    .by = su_id
  ) |>
  select(su_id, scid, mstatus, costatus, marbeginm, marbeginy, marendm, marendy,
         livebfmr, cobeginm, cobeginy, coendm, coendy, int_month, int_year,
         pgender, round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end, row_id)

#### Round 2 ####
r2_interview <- read_dta("../data/nshap_w2_core.dta",
                         col_select = c(su_id, int_start, pgender)) |>
  zap_labels() |>
  transmute(su_id,
            int_month = as.integer(int_start) %% 12 + 1,
            int_year = 1960 + as.integer(int_start) %/% 12,
            # pgender .c missing, 1 male, 2 female
            current_pgender = pgender)

r2_update <- read_dta("../data/nshap_w2_partnerupdate.dta") |>
  select(su_id, mstatus_w1, mstatus, costatus, marbeginm,
         marbeginy, marendm, marendy, livebfmr,
         # cdielive .a,.b,.c missing, 0 no, 1 yes
         cobeginm, cobeginy, coendm, coendy, partner_died = cdielive,
         deathm, deathy) |>
  zap_missing() |>
  zap_labels() |>
  mutate(
    # A widowed marriage ends on the death date.
    # mstatus .a,.b,.c missing, 1 married, 2 divorced, 3 separated, 4 widowed,
    # 5 never married
    # months .a,.b,.c missing, 1-12
    marendm = if_else(coalesce(mstatus == 4, FALSE),
                      coalesce(marendm, deathm), marendm),
    # years .a,.b,.c missing, 1992-2010
    marendy = if_else(coalesce(mstatus == 4, FALSE),
                      coalesce(marendy, deathy), marendy),
    round = 2
  ) |>
  left_join(r2_interview, by = "su_id") |>
  left_join(
    read_dta("../data/nshap_w1_core.dta", col_select = c(su_id, pgender_1)) |>
      zap_labels(),
    by = "su_id"
  ) |>
  mutate(
    # Round 2 partner gender applies only to unions still going in Round 2.
    # costatus .a,.b,.c missing, 0 no, 1 yes
    pgender = if_else(coalesce(mstatus == 1 | costatus == 1, FALSE),
                      current_pgender, pgender_1)
  )

# The spouse update refers to the current Round 1 marriage.
r2_marriage_updates <- r1_partnerships |>
  filter(mstatus == 1,
         # R1 relationship is coded 1 married, 2 living with a partner,
         # 3 romantic partner, or 4 no partner, although its value labels
         # incorrectly read 2 divorced and 3 separated.
         su_id %in% filter(r2_update,
                           mstatus_w1 == 1, mstatus %in% 1:4)$su_id) |>
  select(su_id, row_id) |>
  inner_join(r2_update |> filter(mstatus_w1 == 1, mstatus %in% 1:4),
             by = "su_id")

# The partner update refers to the current Round 1 cohabitation.
r2_cohabitation_updates <- r1_partnerships |>
  filter(cohabitation_current_record == 1,
         su_id %in% filter(
           r2_update,
           mstatus_w1 %in% c(2, 3) &
             (mstatus == 1 | costatus %in% c(0, 1))
         )$su_id) |>
  select(su_id, row_id) |>
  inner_join(
    r2_update |>
      filter(mstatus_w1 %in% c(2, 3) &
               (mstatus == 1 | costatus %in% c(0, 1))),
    by = "su_id"
  )

r2_partnerships <- read_dta("../data/nshap_w2_partnerhistory.dta") |>
  select(su_id,
         # scpid_w2 2001-2011 in questionnaire order
         scid = scpid_w2, nummarr, mstatus, costatus, pgender, page,
         # poldyoung .a,.b,.c missing, 1 older, 2 younger, 3 same age
         pagerel = poldyoung,
         marbeginm, marbeginy, marendm, marendy, livebfmr,
         # cdielive .a,.b,.c or NA missing, 0 no, 1 yes
         cobeginm, cobeginy, coendm, coendy, partner_died = cdielive,
         fstsexy) |>
  group_by(su_id) |>
  mutate(
    # A row with no status within the reported count of other marriages is
    # an ended marriage.
    marriage_ended_record = if_else(
      # mstatus .a,.b missing, coded as in the update file
      (na_tag(mstatus) %in% c("a", "b") &
         # nummarr .c missing, 1-5 other marriages
         row_number(scid) <= as.numeric(first(nummarr)) +
           any(mstatus == 1, na.rm = TRUE)) |
        mstatus %in% 2:4,
      1, NA
    )
  ) |>
  ungroup() |>
  zap_missing() |>
  zap_labels() |>
  mutate(
    round = 2,
    marriage_record = if_else(
      marriage_ended_record %in% 1 | mstatus %in% 1 |
        # months .a,.b,.c or NA missing, 1-12
        # years .a,.b,.c or NA missing, 1928-2011
        !is.na(marbeginm) | !is.na(marbeginy) |
        !is.na(marendm) | !is.na(marendy),
      1, NA
    ),
    cohabitation_record = if_else(
      # costatus .a,.b,.c or NA missing, 0 no, 1 yes
      costatus %in% c(0, 1) |
        !is.na(cobeginm) | !is.na(cobeginy) |
        !is.na(coendm) | !is.na(coendy) |
        # livebfmr .a,.b,.c or NA missing, 0 no, 1 yes
        (marriage_record %in% 1 & livebfmr %in% 1),
      1, NA
    ),
    cohabitation_current_record = if_else(costatus == 1, 1, NA),
    cohabitation_ended_record = if_else(
      (cohabitation_record %in% 1 & costatus == 0) |
        !is.na(coendm) | !is.na(coendy),
      1, NA
    )
  ) |>
  left_join(r2_interview, by = "su_id")

# A current never-married partner repeats the Round 1 cohabiting partner.
r2_repeated_partners <- r2_partnerships |>
  filter(mstatus %in% 5, costatus %in% 1,
         su_id %in% filter(r2_update, mstatus_w1 %in% c(2, 3),
                           mstatus == 5, costatus == 1)$su_id)

r2_new_rows <- r2_partnerships |>
  anti_join(r2_repeated_partners, by = c("su_id", "scid")) |>
  filter(
    # No status and the current couple's move-in year means the same marriage.
    !(is.na(mstatus) & !is.na(marbeginy) &
        marbeginy %in% cobeginy[mstatus %in% 1]),
    # Rows of new respondents, or with a year or cohabitation status, are new.
    (!(su_id %in% union(r1_partnerships$su_id, r2_update$su_id)) &
       (marriage_record %in% 1 | cohabitation_record %in% 1)) |
      !is.na(marbeginy) | !is.na(marendy) |
      !is.na(cobeginy) | !is.na(coendy) |
      # A row with only a month is linked below, unless it is a current
      # marriage.
      (mstatus %in% 1 & !is.na(marbeginm)) |
      costatus %in% c(0, 1),
    .by = su_id
  )

partnership_history <- bind_rows(
  r1_partnerships |> filter(!row_id %in% r2_marriage_updates$row_id),
  r1_partnerships |>
    inner_join(
      r2_marriage_updates |>
        transmute(
          row_id, r2_mstatus = mstatus,
          r2_marendm = marendm, r2_marendy = marendy,
          r2_pgender = pgender,
          r2_int_month = int_month, r2_int_year = int_year
        ),
      by = "row_id"
    ) |>
    mutate(
      marendm = coalesce(marendm, r2_marendm),
      marendy = coalesce(marendy, r2_marendy),
      pgender = coalesce(pgender, r2_pgender),
      mstatus = coalesce(r2_mstatus, mstatus),
      marriage_ended_record = if_else(r2_mstatus %in% 2:4, 1,
                                      marriage_ended_record),
      round = 2,
      int_month = r2_int_month,
      int_year = r2_int_year
    ) |>
    select(su_id, scid, mstatus, costatus, marbeginm, marbeginy, marendm,
           marendy, livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, row_id)
) |>
  arrange(row_id)

partnership_history <- bind_rows(
  partnership_history |>
    filter(!row_id %in% r2_cohabitation_updates$row_id),
  partnership_history |>
    inner_join(
      r2_cohabitation_updates |>
        transmute(
          row_id, r2_mstatus = mstatus, r2_costatus = costatus,
          r2_marbeginm = marbeginm, r2_marbeginy = marbeginy,
          r2_marendm = marendm, r2_marendy = marendy,
          # livebfmr .a,.b,.c missing, 0 no, 1 yes
          r2_livebfmr = livebfmr, r2_cobeginm = cobeginm,
          r2_cobeginy = cobeginy, r2_coendm = coendm,
          r2_coendy = coendy, r2_partner_died = partner_died,
          r2_pgender = pgender, r2_int_month = int_month,
          r2_int_year = int_year
        ),
      by = "row_id"
    ) |>
    mutate(
      # A married or widowed Round 2 status means they married the partner.
      marbeginm = if_else(r2_mstatus %in% c(1, 4),
                          coalesce(marbeginm, r2_marbeginm), marbeginm),
      marbeginy = if_else(r2_mstatus %in% c(1, 4),
                          coalesce(marbeginy, r2_marbeginy), marbeginy),
      marendm = if_else(r2_mstatus %in% c(1, 4),
                        coalesce(marendm, r2_marendm), marendm),
      marendy = if_else(r2_mstatus %in% c(1, 4),
                        coalesce(marendy, r2_marendy), marendy),
      livebfmr = if_else(r2_mstatus %in% c(1, 4),
                         coalesce(livebfmr, r2_livebfmr), livebfmr),
      cobeginm = coalesce(cobeginm, r2_cobeginm),
      cobeginy = coalesce(cobeginy, r2_cobeginy),
      coendm = coalesce(coendm, r2_coendm),
      coendy = coalesce(coendy, r2_coendy),
      partner_died = coalesce(partner_died, r2_partner_died),
      pgender = coalesce(pgender, r2_pgender),
      mstatus = if_else(r2_mstatus %in% c(1, 4), r2_mstatus, mstatus),
      marriage_record = if_else(r2_mstatus %in% c(1, 4), 1, marriage_record),
      cohabitation_record = 1,
      cohabitation_current_record = case_when(
        r2_mstatus %in% c(1, 4) ~ NA,
        r2_costatus == 1 ~ 1,
        r2_costatus == 0 ~ NA,
        TRUE ~ cohabitation_current_record
      ),
      cohabitation_ended_record = if_else(
        r2_mstatus %in% c(1, 4) | r2_costatus == 0, 1,
        cohabitation_ended_record
      ),
      round = 2,
      int_month = r2_int_month,
      int_year = r2_int_year
    ) |>
    select(su_id, scid, mstatus, costatus, marbeginm, marbeginy, marendm,
           marendy, livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, row_id)
) |>
  arrange(row_id) |>
  select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
         cobeginm, cobeginy, coendm, coendy, int_month, int_year, pgender,
         round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end) |>
  bind_rows(
    r2_update |>
      anti_join(bind_rows(select(r2_marriage_updates, su_id),
                          select(r2_cohabitation_updates, su_id)),
                by = "su_id") |>
      filter(
        (mstatus_w1 %in% c(2, 3) & mstatus == 1) |
          (mstatus_w1 %in% c(2, 3) & costatus == 1) |
          !is.na(marbeginm) | !is.na(marbeginy) |
          !is.na(marendm) | !is.na(marendy)
      ) |>
      mutate(
        marriage_record = if_else(
          mstatus == 1 | !is.na(marbeginm) | !is.na(marbeginy) |
            !is.na(marendm) | !is.na(marendy), 1, NA
        ),
        marriage_ended_record = if_else(
          marriage_record == 1 & mstatus %in% 2:4, 1, NA
        ),
        cohabitation_record = if_else(
          costatus == 1 | !is.na(cobeginm) | !is.na(cobeginy) |
            (is.na(marriage_record) & (!is.na(coendm) | !is.na(coendy))) |
            (marriage_record == 1 & livebfmr == 1), 1, NA
        ),
        cohabitation_current_record = if_else(costatus == 1, 1, NA),
        mstatus = if_else(is.na(marriage_record) &
                            cohabitation_record == 1, 5, mstatus)
      ) |>
      select(su_id, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
             cobeginm, cobeginy, coendm, coendy, partner_died, round,
             int_month, int_year, pgender, marriage_record,
             marriage_ended_record, cohabitation_record,
             cohabitation_current_record),
    r2_new_rows |>
      select(su_id, scid, mstatus, pgender, page, pagerel, marbeginm, marbeginy,
             marendm, marendy, livebfmr, cobeginm, cobeginy, coendm,
             coendy, partner_died, fstsexy, marriage_ended_record, round,
             marriage_record, cohabitation_record,
             cohabitation_current_record, cohabitation_ended_record,
             int_month, int_year)
  ) |>
  # Round 1-2 yes/no answers become 1 yes, 2 no.
  mutate(livebfmr = if_else(livebfmr == 0, 2, livebfmr),
         partner_died = if_else(partner_died == 0, 2, partner_died))

partnership_history <- partnership_history |>
  mutate(row_id = row_number()) |>
  left_join(
    partnership_history |>
      mutate(row_id = row_number()) |>
      filter(
        su_id %in% r2_repeated_partners$su_id,
        coalesce(cohabitation_current_record, 0) == 1,
        !coalesce(cohabitation_ended_record == 1, FALSE)
      ) |>
      select(su_id, row_id) |>
      inner_join(
        r2_repeated_partners |>
          transmute(
            # pgender .a,.b missing, 1 male, 2 female
            # page .a-.d missing, 22-95
            su_id, repeated_pgender = pgender, repeated_page = page,
            # fstsexy also holds 3 on 9 rows, which is not a year
            repeated_pagerel = pagerel, repeated_fstsexy = fstsexy,
            repeated_cobeginm = cobeginm, repeated_cobeginy = cobeginy,
            repeated_coendm = coendm, repeated_coendy = coendy,
            repeated_partner_died = partner_died
          ),
        by = "su_id"
      ) |>
      select(row_id, repeated_pgender, repeated_page, repeated_pagerel,
             repeated_fstsexy, repeated_cobeginm, repeated_cobeginy,
             repeated_coendm, repeated_coendy, repeated_partner_died),
    by = "row_id"
  ) |>
  mutate(
    pgender = coalesce(pgender, repeated_pgender),
    page = coalesce(page, repeated_page),
    pagerel = coalesce(pagerel, repeated_pagerel),
    fstsexy = coalesce(fstsexy, repeated_fstsexy),
    cobeginm = coalesce(cobeginm, repeated_cobeginm),
    cobeginy = coalesce(cobeginy, repeated_cobeginy),
    coendm = coalesce(coendm, repeated_coendm),
    coendy = coalesce(coendy, repeated_coendy),
    partner_died = coalesce(partner_died, repeated_partner_died)
  ) |>
  select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
         cobeginm, cobeginy, coendm, coendy, int_month, int_year, pgender,
         round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end, page, pagerel,
         fstsexy)

partnership_history <- bind_rows(
  partnership_history,
  read_dta(
    "../data/nshap_w2_core.dta", col_select = c(su_id, maritlst)
  ) |>
    zap_labels() |>
    left_join(r2_interview, by = "su_id") |>
    filter(
      maritlst == 1,
      !su_id %in% (partnership_history |>
                     filter((!is.na(marbeginy) | !is.na(marbeginm) |
                               coalesce(marriage_record, 0) == 1),
                            !coalesce(marriage_ended_record == 1, FALSE),
                            is.na(marendy), is.na(marendm),
                            is.na(mstatus) | mstatus == 1) |>
                     pull(su_id)),
      # Married with only an unmarried partner still going counts as
      # cohabiting.
      !su_id %in% (partnership_history |>
                     filter(coalesce(marriage_record, 0) != 1,
                            is.na(marbeginy), is.na(marbeginm),
                            is.na(marendy), is.na(marendm),
                            !is.na(cobeginy) | !is.na(cobeginm) |
                              coalesce(cohabitation_record, 0) == 1 |
                              coalesce(cohabitation_current_record, 0) == 1,
                            !coalesce(cohabitation_ended_record == 1, FALSE),
                            is.na(coendy), is.na(coendm)) |>
                     pull(su_id))
    ) |>
    transmute(
      su_id, round = 2, status_implied = TRUE,
      marriage_record = 1, mstatus = 1,
      pgender = current_pgender, int_month, int_year
    )
)

# Partner-history marriages are linked to earlier records by order.
partnership_history <- partnership_history |>
  mutate(row_id = row_number())

# A link updates a record only where it fills a missing detail.
r2_detail_links <- partnership_history |>
  filter(coalesce(marriage_record, 0) == 1 |
           !is.na(marbeginm) | !is.na(marbeginy) |
           !is.na(marendm) | !is.na(marendy)) |>
  group_by(su_id) |>
  arrange(
    desc(!coalesce(marriage_ended_record == 1, FALSE) & mstatus == 1),
    desc(coalesce(marbeginy, cobeginy, marendy, coendy, int_year)),
    .by_group = TRUE
  ) |>
  mutate(partner_order = row_number()) |>
  ungroup() |>
  inner_join(
    r2_partnerships |>
      filter(mstatus %in% 1 | marriage_ended_record %in% 1) |>
      group_by(su_id) |>
      arrange(scid, .by_group = TRUE) |>
      mutate(partner_order = row_number()) |>
      ungroup() |>
      anti_join(r2_new_rows |> select(su_id, scid),
                by = c("su_id", "scid")) |>
      filter(!is.na(pgender) | !is.na(page) |
               !is.na(pagerel) | !is.na(fstsexy)) |>
      transmute(
        su_id, partner_order, detail_mstatus = mstatus,
        detail_pgender = pgender, detail_page = page,
        detail_pagerel = pagerel, detail_fstsexy = fstsexy
      ),
    by = c("su_id", "partner_order")
  ) |>
  filter(
    (!coalesce(marriage_ended_record == 1, FALSE) & mstatus == 1) ==
      coalesce(detail_mstatus == 1, FALSE),
    (is.na(pgender) & !is.na(detail_pgender)) |
      (is.na(page) & !is.na(detail_page)) |
      (is.na(pagerel) & !is.na(detail_pagerel)) |
      (is.na(fstsexy) & !is.na(detail_fstsexy))
  ) |>
  left_join(r2_interview |>
              transmute(su_id, detail_int_month = int_month,
                        detail_int_year = int_year),
            by = "su_id") |>
  select(row_id, starts_with("detail_"))

partnership_history <- bind_rows(
  partnership_history |> filter(!row_id %in% r2_detail_links$row_id),
  partnership_history |>
    inner_join(r2_detail_links, by = "row_id") |>
    mutate(
      pgender = coalesce(pgender, detail_pgender),
      page = coalesce(page, detail_page),
      pagerel = coalesce(pagerel, detail_pagerel),
      fstsexy = coalesce(fstsexy, detail_fstsexy),
      round = 2,
      int_month = detail_int_month,
      int_year = detail_int_year
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           row_id)
) |>
  arrange(row_id) |>
  select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
         cobeginm, cobeginy, coendm, coendy, int_month, int_year, pgender,
         round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end, page, pagerel,
         fstsexy, status_implied)

#### Rounds 3-4 sources ####
r3_interview <- read_dta("../data/nshap_w3_core.dta",
                         col_select = c(su_id, int_start)) |>
  zap_labels() |>
  transmute(su_id,
            int_month = as.integer(int_start) %% 12 + 1,
            int_year = 1960 + as.integer(int_start) %/% 12)

r4_interview <- read_dta("../data/nshap_r4_core.dta",
                         col_select = c(su_id, int_start)) |>
  left_join(
    read_dta("../data/2024_03_20_nshap_r4_raw_plus_lbq.dta",
             col_select = c(su_id, intyr)),
    by = "su_id"
  ) |>
  zap_labels() |>
  transmute(su_id,
            int_month = as.integer(int_start) %% 12 + 1,
            # int_start is .d missing for 7 respondents, who take the raw
            # intyr (2021-2023).
            int_year = if_else(!is.na(int_start),
                               1960 + as.integer(int_start) %/% 12,
                               as.numeric(intyr)))

# Previous-partner questions, w1m spouse, w1c cohabiting, w1r romantic.
prior_partner_update <- bind_rows(
  read_dta("../data/nshapw3_main.dta",
           col_select = all_of(c("su_id",
                                 "w1m_still", "w1m_divwid", "w1m_widmo",
                                 "w1m_widyr", "w1m_sepdivmo", "w1m_sepdivyr",
                                 "w1m_sepdiv",
                                 "w1c_still", "w1c_endmo", "w1c_endyr",
                                 "w1c_partdie", "w1c_marrpart", "w1c_marrmo",
                                 "w1c_marryr", "w1c_marstill", "w1c_divwid",
                                 "w1c_widmo", "w1c_widyr", "w1c_divmo",
                                 "w1c_divyr", "w1r_marrpart",
                                 "w1r_marrmo", "w1r_marryr", "w1r_cohbmar",
                                 "w1r_cohbmarmo", "w1r_cohbmaryr",
                                 "w1r_marstill", "w1r_divwid", "w1r_widmo",
                                 "w1r_widyr", "w1r_divmo", "w1r_divyr",
                                 "w1r_evlive", "w1r_evbemo", "w1r_evbeyr",
                                 "w1r_cohstill", "w1r_cohendmo",
                                 "w1r_cohendyr", "w1r_partdie",
                                 "w1_spgender"))) |>
    zap_labels() |>
    mutate(source_round = 3, w1_spgender = as.numeric(w1_spgender)),
  read_dta("../data/2024_03_20_nshap_r4_raw_plus_lbq.dta",
           col_select = all_of(c("su_id",
                                 "w1m_still", "w1m_divwid", "w1m_widmo",
                                 "w1m_widyr", "w1m_sepdivmo", "w1m_sepdivyr",
                                 "w1m_sepdiv",
                                 "w1c_still", "w1c_endmo", "w1c_endyr",
                                 "w1c_partdie", "w1c_marrpart", "w1c_marrmo",
                                 "w1c_marryr", "w1c_marstill", "w1c_divwid",
                                 "w1c_widmo", "w1c_widyr", "w1c_divmo",
                                 "w1c_divyr", "w1r_marrpart",
                                 "w1r_marrmo", "w1r_marryr", "w1r_cohbmar",
                                 "w1r_cohbmarmo", "w1r_cohbmaryr",
                                 "w1r_marstill", "w1r_divwid", "w1r_widmo",
                                 "w1r_widyr", "w1r_divmo", "w1r_divyr",
                                 "w1r_evlive", "w1r_evbemo", "w1r_evbeyr",
                                 "w1r_cohstill", "w1r_cohendmo",
                                 "w1r_cohendyr", "w1r_partdie",
                                 "w1_spgender"))) |>
    zap_labels() |>
    mutate(source_round = 4)
) |>
  # Rounds 3-4 code missing as -6 partial interview, -5 not asked, -3 skipped
  # (Round 4), -2 don't know, -1 refused. Round 4 is also NA for 147
  # respondents.
  mutate(across(-c(su_id, source_round),
                ~ if_else(.x < 0, NA, as.numeric(.x)))) |>
  transmute(
    # The previous partner's gender applies to all records updated here.
    # w1_spgender 1 male, 2 female
    su_id, source_round, prior_pgender = w1_spgender,
    # marrpart 1 yes, 2 no
    married_partner = coalesce(w1c_marrpart == 1, FALSE) |
      coalesce(w1r_marrpart == 1, FALSE),
    # months 1-12
    new_marbeginm = coalesce(w1c_marrmo, w1r_marrmo),
    # years 1958-2022
    new_marbeginy = coalesce(w1c_marryr, w1r_marryr),
    # Marrying the cohabiting partner means they lived together first.
    new_livebfmr = case_when(
      coalesce(w1c_marrpart == 1, FALSE) ~ 1,
      # cohbmar 1 yes, 2 no
      married_partner & coalesce(w1r_cohbmar == 1, FALSE) ~ 1,
      married_partner & coalesce(w1r_cohbmar == 2, FALSE) ~ 2
    ),
    new_cobeginm = coalesce(w1r_cohbmarmo, w1r_evbemo),
    new_cobeginy = coalesce(w1r_cohbmaryr, w1r_evbeyr),
    # still 1 yes, 2 no
    marriage_ended = coalesce(w1m_still == 2, FALSE) |
      # marstill 1 yes, 2 no
      coalesce(w1c_marstill == 2, FALSE) |
      coalesce(w1r_marstill == 2, FALSE),
    # divwid 1 widowed, 2 divorced, 3 separated
    new_end_type = coalesce(w1m_divwid, w1c_divwid, w1r_divwid),
    new_marendm = if_else(new_end_type == 1,
                       coalesce(w1m_widmo, w1c_widmo, w1r_widmo),
                       coalesce(w1m_sepdivmo, w1c_divmo, w1r_divmo)),
    new_marendy = if_else(new_end_type == 1,
                       coalesce(w1m_widyr, w1c_widyr, w1r_widyr),
                       coalesce(w1m_sepdivyr, w1c_divyr, w1r_divyr)),
    # w1m_sepdiv 1 date given, 2 still living together
    w1m_sepdiv,
    prior_cohabitation_ended = !married_partner &
      coalesce(w1c_still == 2, FALSE),
    cohabitation_ended = prior_cohabitation_ended |
      # cohstill 1 yes, 2 no
      (!married_partner & coalesce(w1r_cohstill == 2, FALSE)),
    new_coendm = coalesce(w1c_endmo, w1r_cohendmo),
    new_coendy = coalesce(w1c_endyr, w1r_cohendyr),
    # partdie 1 yes, 2 no
    new_partner_died = coalesce(w1c_partdie, w1r_partdie),
    new_cohabitation = !married_partner & !cohabitation_ended &
      # evlive 1 yes, 2 no
      coalesce(w1r_evlive == 1, FALSE) &
      coalesce(w1r_cohstill == 1, FALSE)
  ) |>
  filter(married_partner | marriage_ended | cohabitation_ended |
           new_cohabitation)

# Loops skip age for roster members, so their roster age is used.
roster_ages <- bind_rows(
  read_dta("../data/nshapw3_main.dta", col_select = c(
    su_id, matches("^(w1r_)?ra_age[1-5]$"), rb_age, w1r_rb_age,
           matches("^rd_age([1-9]|1[0-5])$"))) |>
    zap_labels() |>
    mutate(source_round = 3),
  read_dta("../data/2024_03_20_nshap_r4_raw_plus_lbq.dta", col_select = c(
    su_id, matches("^ra_age[1-5]$"), rb_age,
           matches("^rd_age([1-9]|1[0-5])$"))) |>
    zap_labels() |>
    mutate(source_round = 4)
) |>
  rename(ra_age6 = rb_age, w1r_ra_age6 = w1r_rb_age) |>
  pivot_longer(-c(su_id, source_round), names_to = "roster",
               values_to = "roster_age") |>
  transmute(
    su_id, source_round,
    # Lines 1-5 are roster A, 6 roster B, 8-22 roster D, and w1r_ marks
    # returnees.
    line = as.numeric(sub("^(w1r_)?r[ad]_age", "", roster)) +
      if_else(startsWith(roster, "rd_"), 7, 0),
    roster_age
  ) |>
  # Ages -5,-2,-1 missing (Round 4 also -6,-3), else 1-102
  filter(!is.na(roster_age), roster_age > 0)

partner_loops <- bind_rows(
  read_dta(
    "../data/nshapw3_main.dta",
    col_select = c(
      su_id, spouseln, maritlst,
      matches(paste0("^marr[1-5]_(togmo|togyr|endmo|endyr|splivtog|",
                     "spdivwid|spdivdt|spdivmo|spdivyr|deathmo|",
                     "deathyr|spgender|spage|spolder|firspsexyr|",
                     "sproster|spline)$")),
      matches(paste0("^cohab[1-5]_(cobegm|cohbegy|cohendm|cohendy|",
                     "cohenddt|cohdie|cohgender|cohage|cohagediff|",
                     "cohfstsexy|cohroster|cohline)$"))
    )
  ) |>
    zap_labels() |>
    mutate(source_round = 3),
  read_dta(
    "../data/2024_03_20_nshap_r4_raw_plus_lbq.dta",
    col_select = c(
      su_id, spouseln, maritlst,
      matches(paste0("^marr[1-5]_(togmo|togyr|endmo|endyr|splivtog|",
                     "spdivwid|spdivdt|spdivmo|spdivyr|deathmo|",
                     "deathyr|spgender|spage|spolder|firspsexyr|",
                     "sproster|spline)$")),
      matches(paste0("^cohab[1-5]_(cobegm|cohbegy|cohendm|cohendy|",
                     "cohenddt|cohdie|cohgender|cohage|cohagediff|",
                     "cohfstsexy|cohroster|cohline)$"))
    )
  ) |>
    zap_labels() |>
    mutate(source_round = 4)
) |>
  # Marriage loop 1 and cohabitation loop 1 are different partners.
  pivot_longer(
    cols = matches("^[a-z]+[1-5]_"),
    names_to = c("prefix", "loop_number", "suffix"),
    names_pattern = "(.*?)([1-5])_(.*)"
  ) |>
  unite("field_name", prefix, suffix, sep = "_") |>
  mutate(loop_number = as.integer(loop_number)) |>
  pivot_wider(names_from = field_name, values_from = value) |>
  # marr*_endmo/endyr is the wedding date (mislabeled in the raw data).
  # months 1-12
  # years 1940-2022
  rename(marr_marbeginm = marr_endmo, marr_marbeginy = marr_endyr) |>
  arrange(source_round, su_id, loop_number) |>
  left_join(roster_ages |> rename(marr_roster_age = roster_age),
            by = c("su_id", "source_round", "marr_spline" = "line")) |>
  left_join(roster_ages |> rename(cohab_roster_age = roster_age),
            by = c("su_id", "source_round", "cohab_cohline" = "line"))

# A loop on the current spouse's roster line is that same person.
loop_current_spouses <- partner_loops |>
  filter(
    # sproster 1 yes, 2 no
    marr_sproster == 1,
    # spline 1-22
    # spouseln -5 missing, 1-6 roster line
    marr_spline == spouseln,
    # maritlst as in Round 1
    maritlst == 1
  )

# A marriage slot with any answer is a marriage.
loop_marriages <- partner_loops |>
  anti_join(loop_current_spouses,
            by = c("su_id", "source_round", "loop_number")) |>
  mutate(
    # A refused or don't-know ending still marks the union as ended.
    marriage_ended_record = if_else(
      if_any(c(marr_spdivwid, marr_spdivdt, marr_spdivmo,
               marr_spdivyr, marr_deathmo, marr_deathyr),
             ~ .x %in% c(-1, -2)) |
        if_any(c(marr_spdivmo, marr_spdivyr, marr_deathmo, marr_deathyr),
               ~ .x >= 0) |
        # spdivwid 1 widowed, 2 divorced, 3 separated
        marr_spdivwid %in% 1:3,
      1, NA
    ),
    # Flags a former spouse who is still, or is again, a cohabiting partner.
    lived_together_after_end = if_else(
      # spdivdt 1 date given, 2 still living together
      coalesce(marr_spdivdt == 2, FALSE) |
        (coalesce(marr_sproster == 1, FALSE) &
           coalesce(marr_spline == spouseln, FALSE) &
           coalesce(maritlst == 2, FALSE)),
      TRUE, NA
    )
  ) |>
  mutate(across(where(is.numeric), ~ if_else(.x < 0, NA, .x))) |>
  filter(marriage_ended_record %in% 1 |
           if_any(c(marr_togmo, marr_togyr, marr_marbeginm, marr_marbeginy,
                    marr_splivtog, marr_spdivwid, marr_spdivmo,
                    marr_spdivyr, marr_deathmo, marr_deathyr,
                    marr_spgender, marr_spage, marr_spolder,
                    marr_firspsexyr),
                  ~ !is.na(.x))) |>
  transmute(
    su_id, source_round, loop_number, lived_together_after_end,
    marriage_record = 1,
    marriage_ended_record,
    # spgender 1 male, 2 female
    pgender = marr_spgender,
    # spage 0-105
    page = coalesce(marr_spage, marr_roster_age),
    # spolder 1 older, 2 younger, 3 same age
    pagerel = marr_spolder,
    fstsexy = marr_firspsexyr,
    marbeginm = marr_marbeginm,
    marbeginy = marr_marbeginy,
    marendm = coalesce(marr_deathmo, marr_spdivmo),
    marendy = coalesce(marr_deathyr, marr_spdivyr),
    # splivtog 1 yes, 2 no
    livebfmr = marr_splivtog,
    cohabitation_record = if_else(marr_splivtog == 1, 1, NA),
    cohabitation_ended_record = if_else(marr_splivtog == 1,
                                        1, NA),
    marriage_end_type = coalesce(marr_spdivwid,
                       if_else(!is.na(marr_deathyr) | !is.na(marr_deathmo),
                               1, NA)),
    # togmo/togyr is when the couple started living together.
    cobeginm = if_else(marr_splivtog == 1, marr_togmo, NA),
    cobeginy = if_else(marr_splivtog == 1, marr_togyr, NA)
  )

# A repeat of the current spouse with any answer fills the current marriage.
loop_current_spouses <- loop_current_spouses |>
  mutate(across(where(is.numeric), ~ if_else(.x < 0, NA, .x))) |>
  filter(if_any(c(marr_togmo, marr_togyr, marr_marbeginm, marr_marbeginy,
                  marr_splivtog, marr_spdivwid, marr_spdivmo,
                  marr_spdivyr, marr_deathmo, marr_deathyr,
                  marr_spgender, marr_spage, marr_spolder,
                  marr_firspsexyr),
                ~ !is.na(.x))) |>
  transmute(
    su_id, source_round,
    update_pgender = marr_spgender,
    update_page = coalesce(marr_spage, marr_roster_age),
    update_pagerel = marr_spolder,
    update_fstsexy = marr_firspsexyr,
    update_marbeginm = marr_marbeginm,
    update_marbeginy = marr_marbeginy,
    update_livebfmr = marr_splivtog,
    update_cobeginm = if_else(marr_splivtog == 1, marr_togmo, NA),
    update_cobeginy = if_else(marr_splivtog == 1, marr_togyr, NA),
    update_cohabitation_record = if_else(marr_splivtog == 1, 1, NA),
    update_cohabitation_ended_record = if_else(marr_splivtog == 1, 1, NA)
  )

# A cohabitation slot with any answer is a cohabitation.
loop_cohabs <- partner_loops |>
  filter(
    # A loop on the current partner's roster line is that same person.
    # cohroster 1 yes, 2 no
    # cohline 1-22
    !(coalesce(cohab_cohroster == 1, FALSE) &
        coalesce(cohab_cohline == spouseln, FALSE) &
        maritlst %in% 1:2)
  ) |>
  mutate(
    # A refused or don't-know ending still marks the union as ended.
    # cohenddt 1 date given, 2 still living together
    cohabitation_ended_record = case_when(
      cohab_cohenddt == 2 ~ NA,
      cohab_cohenddt %in% c(-1, -2) | cohab_cohenddt >= 0 ~ 1
    )
  ) |>
  mutate(across(where(is.numeric), ~ if_else(.x < 0, NA, .x))) |>
  filter(cohabitation_ended_record %in% 1 |
           if_any(c(cohab_cobegm, cohab_cohbegy, cohab_cohendm,
                    cohab_cohendy, cohab_cohenddt, cohab_cohdie,
                    cohab_cohgender, cohab_cohage, cohab_cohagediff,
                    cohab_cohfstsexy),
                  ~ !is.na(.x))) |>
  transmute(
    su_id, source_round, loop_number,
    cohabitation_record = 1,
    cohabitation_current_record = if_else(cohab_cohenddt == 2,
                                          1, NA),
    cohabitation_ended_record,
    # cohgender 1 male, 2 female
    pgender = cohab_cohgender,
    # cohage 0-105
    page = coalesce(cohab_cohage, cohab_roster_age),
    # cohagediff 1 older, 2 younger, 3 same age
    pagerel = cohab_cohagediff,
    fstsexy = cohab_cohfstsexy,
    cobeginm = cohab_cobegm,
    cobeginy = cohab_cohbegy,
    coendm = cohab_cohendm,
    coendy = cohab_cohendy,
    # cohdie 1 yes, 2 no
    partner_died = cohab_cohdie
  )

current_partnership_details <- bind_rows(
  read_dta("../data/nshapw3_main.dta",
           col_select = c(su_id, spouseln, marriedm, marriedy, livbfmr,
                          livbfmrm, livbfmry, cohabitm, cohabity, spgender,
                          spage, agediff, w2p_frstsx_yr)) |>
    zap_labels() |>
    mutate(source_round = 3),
  read_dta("../data/2024_03_20_nshap_r4_raw_plus_lbq.dta",
           col_select = c(su_id, spouseln, marriedm, marriedy, livbfmr,
                          livbfmrm, livbfmry, cohabitm, cohabity, spgender,
                          spage, agediff, fstsexdt_fstsexy)) |>
    zap_labels() |>
    mutate(source_round = 4)
) |>
  transmute(su_id, source_round,
            current_partner_line = spouseln,
            # months 1-12
            current_partner_marbeginm = marriedm,
            # years 1951-2022
            current_partner_marbeginy = marriedy,
            # livbfmr 1 yes, 2 no
            current_partner_livebfmr = livbfmr,
            current_partner_livebfmrm = livbfmrm,
            current_partner_livebfmry = livbfmry,
            current_partner_cobeginm = cohabitm,
            current_partner_cobeginy = cohabity,
            # spgender 1 male, 2 female
            current_partner_pgender = spgender,
            # spage 24-97
            current_partner_page = spage,
            # agediff 1 older, 2 younger, 3 same age
            current_partner_pagerel = agediff,
            # First-sex year 1 means no sex with this partner, else 1956-2023
            current_partner_fstsexy = coalesce(w2p_frstsx_yr,
                                               fstsexdt_fstsexy)) |>
  mutate(across(-c(su_id, source_round),
                ~ if_else(. < 0, NA, .))) |>
  left_join(roster_ages,
            by = c("su_id", "source_round", "current_partner_line" = "line")) |>
  mutate(current_partner_page = coalesce(current_partner_page, roster_age)) |>
  select(su_id, source_round, current_partner_marbeginm,
         current_partner_marbeginy, current_partner_livebfmr,
         current_partner_livebfmrm, current_partner_livebfmry,
         current_partner_cobeginm, current_partner_cobeginy,
         current_partner_pgender, current_partner_page,
         current_partner_pagerel, current_partner_fstsexy)

#### Round 3 ####
partnership_history <- partnership_history |>
  mutate(row_id = row_number())
# An end reported for the previous spouse closes the latest marriage.
r3_marriage_closures <- partnership_history |>
  filter(su_id %in%
           filter(prior_partner_update, source_round == 3,
                  marriage_ended, !married_partner)$su_id,
         !is.na(marbeginy) | !is.na(marbeginm) |
           coalesce(marriage_record, 0) == 1,
         !coalesce(marriage_ended_record == 1, FALSE),
         is.na(mstatus) | mstatus == 1,
         is.na(marendy), is.na(marendm)) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 + coalesce(marbeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(su_id, row_id) |>
  inner_join(filter(prior_partner_update, source_round == 3), by = "su_id")
partnership_history <- bind_rows(
  partnership_history |> filter(!row_id %in% r3_marriage_closures$row_id),
  partnership_history |>
    inner_join(r3_marriage_closures |>
                 left_join(r3_interview, by = "su_id") |>
                 transmute(row_id, new_end_type, prior_pgender,
                           new_marendm, new_marendy, w1m_sepdiv,
                           update_month = int_month, update_year = int_year),
               by = "row_id") |>
    mutate(
      pgender = coalesce(pgender, prior_pgender),
      marendm = coalesce(new_marendm, marendm),
      marendy = coalesce(new_marendy, marendy),
      mstatus = case_when(
        new_end_type == 1 ~ 4,
        new_end_type == 2 ~ 2,
        new_end_type == 3 ~ 3
      ),
      marriage_ended_record = 1,
      lived_together_after_end = if_else(w1m_sepdiv %in% 2, TRUE,
                                         lived_together_after_end),
      round = 3,
      int_month = update_month,
      int_year = update_year
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           row_id)
) |>
  arrange(row_id)

# An unmatched ending is added as an ended marriage.
r3_added_rows <- prior_partner_update |>
  filter(source_round == 3, marriage_ended, !married_partner) |>
  anti_join(r3_marriage_closures, by = "su_id") |>
  transmute(
    su_id, round = 3, marriage_record = 1, pgender = prior_pgender,
    marriage_ended_record = 1,
    marendm = new_marendm, marendy = new_marendy,
    mstatus = case_when(
      new_end_type == 1 ~ 4,
      new_end_type == 2 ~ 2,
      new_end_type == 3 ~ 3
    )
  )

# Marrying the previous partner converts a cohabitation or adds a marriage.
r3_converted_cohabs <- partnership_history |>
  filter(su_id %in%
           filter(prior_partner_update, source_round == 3,
                  married_partner, new_livebfmr == 1)$su_id,
         !is.na(cobeginy) | !is.na(cobeginm) |
           coalesce(cohabitation_current_record, 0) == 1 |
           coalesce(cohabitation_record, 0) == 1,
         !coalesce(cohabitation_ended_record == 1, FALSE),
         is.na(coendy), is.na(coendm),
         is.na(marbeginy), is.na(marbeginm),
         is.na(marendy), is.na(marendm)) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 + coalesce(cobeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(su_id, row_id) |>
  inner_join(filter(prior_partner_update, source_round == 3,
                    married_partner), by = "su_id")
partnership_history <- bind_rows(
  partnership_history |> filter(!row_id %in% r3_converted_cohabs$row_id),
  partnership_history |>
    inner_join(r3_converted_cohabs |>
                 left_join(r3_interview, by = "su_id") |>
                 transmute(row_id, prior_pgender,
                           new_marbeginm, new_marbeginy,
                           new_cobeginm, new_cobeginy, marriage_ended,
                           new_end_type, new_marendm, new_marendy,
                           update_month = int_month, update_year = int_year),
               by = "row_id") |>
    mutate(
      pgender = coalesce(pgender, prior_pgender),
      marbeginm = coalesce(new_marbeginm, marbeginm),
      marbeginy = coalesce(new_marbeginy, marbeginy),
      cobeginm = coalesce(new_cobeginm, cobeginm),
      cobeginy = coalesce(new_cobeginy, cobeginy),
      marriage_record = 1,
      marriage_ended_record = if_else(marriage_ended, 1,
                                      marriage_ended_record),
      cohabitation_record = 1,
      cohabitation_current_record = NA,
      cohabitation_ended_record = 1,
      livebfmr = 1,
      marendm = if_else(marriage_ended & !is.na(new_marendm),
                        new_marendm, marendm),
      marendy = if_else(marriage_ended & !is.na(new_marendy),
                        new_marendy, marendy),
      mstatus = case_when(
        marriage_ended & new_end_type == 1 ~ 4,
        marriage_ended & new_end_type == 2 ~ 2,
        marriage_ended & new_end_type == 3 ~ 3,
        marriage_ended ~ NA,
        TRUE ~ 1
      ),
      round = 3,
      int_month = update_month,
      int_year = update_year
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           row_id)
) |>
  arrange(row_id)
r3_added_rows <- bind_rows(
  r3_added_rows,
  prior_partner_update |>
    filter(source_round == 3, married_partner) |>
    anti_join(r3_converted_cohabs, by = "su_id") |>
    transmute(
      su_id, round = 3, marriage_record = 1, pgender = prior_pgender,
      marriage_ended_record = if_else(marriage_ended, 1, NA),
      marbeginm = new_marbeginm, marbeginy = new_marbeginy,
      livebfmr = new_livebfmr,
      cobeginm = if_else(coalesce(new_livebfmr, 2) == 1,
                         new_cobeginm, NA),
      cobeginy = if_else(coalesce(new_livebfmr, 2) == 1,
                         new_cobeginy, NA),
      cohabitation_record = if_else(new_livebfmr == 1, 1, NA),
      cohabitation_ended_record = if_else(new_livebfmr == 1, 1, NA),
      marendm = if_else(marriage_ended, new_marendm, NA),
      marendy = if_else(marriage_ended, new_marendy, NA),
      mstatus = case_when(
        marriage_ended & new_end_type == 1 ~ 4,
        marriage_ended & new_end_type == 2 ~ 2,
        marriage_ended & new_end_type == 3 ~ 3,
        marriage_ended ~ NA,
        TRUE ~ 1
      )
    )
)

# An end for the previous cohabiting partner closes the latest cohabitation.
r3_cohab_closures <- partnership_history |>
  filter(su_id %in%
           filter(prior_partner_update, source_round == 3,
                  prior_cohabitation_ended)$su_id,
         !is.na(cobeginy) | !is.na(cobeginm) |
           coalesce(cohabitation_current_record, 0) == 1 |
           coalesce(cohabitation_record, 0) == 1,
         !coalesce(cohabitation_ended_record == 1, FALSE),
         is.na(coendy), is.na(coendm),
         is.na(marbeginy), is.na(marbeginm),
         is.na(marendy), is.na(marendm),
         coalesce(marriage_record, 0) != 1) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 + coalesce(cobeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(su_id, row_id) |>
  inner_join(filter(prior_partner_update, source_round == 3,
                    prior_cohabitation_ended),
             by = "su_id")
partnership_history <- bind_rows(
  partnership_history |> filter(!row_id %in% r3_cohab_closures$row_id),
  partnership_history |>
    inner_join(r3_cohab_closures |>
                 left_join(r3_interview, by = "su_id") |>
                 transmute(row_id, prior_pgender,
                           new_coendm, new_coendy, new_partner_died,
                           update_month = int_month, update_year = int_year),
               by = "row_id") |>
    mutate(
      pgender = coalesce(pgender, prior_pgender),
      coendm = coalesce(new_coendm, coendm),
      coendy = coalesce(new_coendy, coendy),
      partner_died = coalesce(new_partner_died, partner_died),
      cohabitation_record = 1,
      cohabitation_current_record = NA,
      cohabitation_ended_record = 1,
      round = 3,
      int_month = update_month,
      int_year = update_year
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           row_id)
) |>
  arrange(row_id)
r3_added_rows <- bind_rows(
  r3_added_rows,
  prior_partner_update |>
    filter(source_round == 3, cohabitation_ended) |>
    anti_join(r3_cohab_closures, by = "su_id") |>
    transmute(su_id, round = 3, cohabitation_record = 1,
              cohabitation_ended_record = 1, pgender = prior_pgender,
              cobeginm = new_cobeginm, cobeginy = new_cobeginy,
              coendm = new_coendm, coendy = new_coendy,
              partner_died = new_partner_died)
)

# A romantic partner who now cohabits is added only if no cohabitation is
# going.
r3_added_rows <- bind_rows(
  r3_added_rows,
  prior_partner_update |>
    filter(source_round == 3, new_cohabitation) |>
    anti_join(partnership_history |>
                filter(!is.na(cobeginy) | !is.na(cobeginm) |
                         coalesce(cohabitation_current_record, 0) == 1 |
                         coalesce(cohabitation_record, 0) == 1,
                       !coalesce(cohabitation_ended_record == 1, FALSE),
                       is.na(coendy), is.na(coendm),
                       is.na(marbeginy), is.na(marbeginm),
                       is.na(marendy), is.na(marendm),
                       coalesce(marriage_record, 0) != 1) |>
                distinct(su_id),
              by = "su_id") |>
    transmute(su_id, round = 3, cohabitation_record = 1,
              cohabitation_current_record = 1, pgender = prior_pgender,
              cobeginm = new_cobeginm, cobeginy = new_cobeginy)
)

partnership_history <- bind_rows(
  partnership_history |> select(su_id, scid, mstatus, marbeginm, marbeginy,
                                marendm, marendy,
                                livebfmr, cobeginm,
                                cobeginy, coendm,
                                coendy, int_month,
                                int_year, pgender,
                                round, partner_died,
                                marriage_record,
                                marriage_ended_record,
                                cohabitation_record,
                                cohabitation_current_record,
                                cohabitation_ended_record,
                                lived_together_after_end,
                                page, pagerel, fstsexy,
                                status_implied),
  r3_added_rows |> left_join(r3_interview, by = "su_id")
)

partnership_history <- bind_rows(
  partnership_history,
  bind_rows(loop_marriages, loop_cohabs) |>
    filter(source_round == 3) |>
    select(su_id, loop_number, lived_together_after_end, marriage_record,
           marriage_ended_record, pgender, page, pagerel, fstsexy,
           marbeginm, marbeginy, marendm, marendy, livebfmr,
           cohabitation_record, cohabitation_ended_record,
           marriage_end_type, cobeginm, cobeginy,
           cohabitation_current_record, coendm, coendy, partner_died) |>
    arrange(su_id, loop_number) |>
    mutate(round = 3) |>
    left_join(r3_interview, by = "su_id")
)

r3_status <- read_dta(
  "../data/nshap_w3_core.dta", col_select = c(su_id, maritlst)
) |>
  zap_labels() |>
  transmute(su_id, current_status = case_when(
    # Cohabiting counts as married if they say they are still married or the
    # dates match.
    maritlst == 2 &
      su_id %in% (partnership_history |>
                    filter(!is.na(marbeginy) | !is.na(marbeginm) |
                             coalesce(marriage_record, 0) == 1,
                           !coalesce(marriage_ended_record == 1, FALSE),
                           is.na(marendy), is.na(marendm),
                           is.na(mstatus) | mstatus == 1) |>
                    inner_join(read_dta("../data/nshapw3_main.dta",
                                        col_select = c(su_id, w1m_still,
                                                       cohabity)) |>
                                 zap_labels(),
                               by = "su_id") |>
                    filter(w1m_still == 1 | marbeginy == cohabity |
                             cobeginy == cohabity) |>
                    pull(su_id)) ~ 1,
    # Married with only an unmarried partner counts as cohabiting.
    maritlst == 1 &
      !su_id %in% (partnership_history |>
                     filter(!is.na(marbeginy) | !is.na(marbeginm) |
                              coalesce(marriage_record, 0) == 1,
                            !coalesce(marriage_ended_record == 1, FALSE),
                            is.na(marendy), is.na(marendm),
                            is.na(mstatus) | mstatus == 1) |>
                     pull(su_id)) &
      su_id %in% (partnership_history |>
                    filter(coalesce(marriage_record, 0) != 1,
                           is.na(marbeginy), is.na(marbeginm),
                           is.na(marendy), is.na(marendm),
                           !is.na(cobeginy) | !is.na(cobeginm) |
                             coalesce(cohabitation_current_record, 0) == 1 |
                             coalesce(cohabitation_record, 0) == 1,
                           !coalesce(cohabitation_ended_record == 1, FALSE),
                           is.na(coendy), is.na(coendm)) |>
                    pull(su_id)) ~ 2,
    TRUE ~ maritlst
  )) |>
  left_join(r3_interview, by = "su_id") |>
  rename(update_month = int_month, update_year = int_year)

# A married or cohabiting Round 3 status fills or adds the current union.
partnership_history <- partnership_history |>
  mutate(row_id = row_number())

partnership_history <- partnership_history |>
  left_join(
    partnership_history |>
      inner_join(r3_status |>
                   filter(current_status %in% c(1, 2)) |>
                   left_join(filter(current_partnership_details,
                                    source_round == 3), by = "su_id"),
                 by = "su_id") |>
      filter(
        (current_status == 1 &
           (!is.na(marbeginy) | !is.na(marbeginm) |
              coalesce(marriage_record, 0) == 1) &
           !coalesce(marriage_ended_record == 1, FALSE) &
           is.na(marendy) & is.na(marendm) &
           (is.na(mstatus) | mstatus == 1)) |
          (current_status == 2 &
             (!is.na(cobeginy) | !is.na(cobeginm) |
                coalesce(cohabitation_current_record, 0) == 1 |
                coalesce(cohabitation_record, 0) == 1) &
             !coalesce(cohabitation_ended_record == 1, FALSE) &
             is.na(coendy) & is.na(coendm) &
             (coalesce(cohabitation_current_record, 0) == 1 |
                coalesce(marriage_record, 0) != 1))
      ) |>
      group_by(su_id) |>
      slice_max(
        order_by = round * 10000 +
          if_else(current_status == 1,
                  coalesce(marbeginy, 0), coalesce(cobeginy, 0)),
        n = 1, with_ties = FALSE
      ) |>
      ungroup() |>
      select(row_id, current_status, starts_with("current_partner_"),
             update_month, update_year),
    by = "row_id"
  ) |>
  mutate(
    marbeginm = if_else(coalesce(current_status == 1, FALSE),
                        coalesce(marbeginm, current_partner_marbeginm),
                        marbeginm),
    marbeginy = if_else(coalesce(current_status == 1, FALSE),
                        coalesce(marbeginy, current_partner_marbeginy),
                        marbeginy),
    livebfmr = if_else(coalesce(current_status == 1, FALSE),
                       coalesce(livebfmr, current_partner_livebfmr), livebfmr),
    cobeginm = case_when(
      coalesce(current_status == 2, FALSE) ~
        coalesce(cobeginm, current_partner_cobeginm),
      coalesce(current_status == 1 & current_partner_livebfmr == 1, FALSE) ~
        coalesce(cobeginm, current_partner_livebfmrm),
      TRUE ~ cobeginm
    ),
    cobeginy = case_when(
      coalesce(current_status == 2, FALSE) ~
        coalesce(cobeginy, current_partner_cobeginy),
      coalesce(current_status == 1 & current_partner_livebfmr == 1, FALSE) ~
        coalesce(cobeginy, current_partner_livebfmry),
      TRUE ~ cobeginy
    ),
    pgender = if_else(current_status %in% c(1, 2),
                      coalesce(current_partner_pgender, pgender), pgender),
    page = if_else(current_status %in% c(1, 2),
                   coalesce(current_partner_page, page), page),
    pagerel = if_else(current_status %in% c(1, 2),
                      coalesce(current_partner_pagerel, pagerel), pagerel),
    fstsexy = if_else(current_status %in% c(1, 2),
                      coalesce(fstsexy, current_partner_fstsexy), fstsexy),
    marriage_record = if_else(coalesce(current_status == 1, FALSE),
                              1, marriage_record),
    marriage_ended_record = if_else(coalesce(current_status == 1, FALSE), NA,
                                    marriage_ended_record),
    cohabitation_record = if_else(
      coalesce(current_status == 2, FALSE) |
        coalesce(current_status == 1 & current_partner_livebfmr == 1, FALSE), 1,
      cohabitation_record
    ),
    cohabitation_current_record = if_else(
      coalesce(current_status == 2, FALSE), 1,
      cohabitation_current_record
    ),
    cohabitation_ended_record = if_else(
      coalesce(current_status == 2, FALSE), NA,
      cohabitation_ended_record
    ),
    mstatus = case_when(
      current_status == 1 ~ 1,
      current_status == 2 ~ 5,
      TRUE ~ mstatus
    ),
    round = if_else(current_status %in% c(1, 2), 3, round),
    int_month = if_else(current_status %in% c(1, 2),
                        update_month, int_month),
    int_year = if_else(current_status %in% c(1, 2),
                       update_year, int_year)
  ) |>
  select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
         cobeginm, cobeginy, coendm, coendy, int_month, int_year, pgender,
         round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end, page, pagerel,
         fstsexy, status_implied, loop_number, marriage_end_type,
         current_status)

partnership_history <- bind_rows(
  partnership_history,
  r3_status |>
    filter(current_status %in% c(1, 2)) |>
    left_join(filter(current_partnership_details, source_round == 3),
              by = "su_id") |>
    anti_join(partnership_history |>
                filter(!is.na(current_status)) |>
                distinct(su_id),
              by = "su_id") |>
    transmute(
      su_id, round = 3, status_implied = TRUE,
      marriage_record = if_else(current_status == 1, 1, NA),
      cohabitation_record = if_else(
        current_status == 2 |
          coalesce(current_status == 1 & current_partner_livebfmr == 1, FALSE),
        1, NA
      ),
      cohabitation_current_record = if_else(current_status == 2, 1, NA),
      mstatus = if_else(current_status == 1, 1, 5),
      marbeginm = if_else(current_status == 1, current_partner_marbeginm, NA),
      marbeginy = if_else(current_status == 1, current_partner_marbeginy, NA),
      livebfmr = if_else(current_status == 1, current_partner_livebfmr, NA),
      cobeginm = case_when(
        current_status == 2 ~ current_partner_cobeginm,
        coalesce(current_status == 1 & current_partner_livebfmr == 1, FALSE) ~
          current_partner_livebfmrm
      ),
      cobeginy = case_when(
        current_status == 2 ~ current_partner_cobeginy,
        coalesce(current_status == 1 & current_partner_livebfmr == 1, FALSE) ~
          current_partner_livebfmry
      ),
      pgender = current_partner_pgender, page = current_partner_page,
      pagerel = current_partner_pagerel, fstsexy = current_partner_fstsexy,
      int_month = update_month, int_year = update_year
    )
) |>
  select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
         cobeginm, cobeginy, coendm, coendy, int_month, int_year, pgender,
         round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end, page, pagerel,
         fstsexy, status_implied, loop_number, marriage_end_type)

# A loop repeating the current spouse fills the current marriage.
partnership_history <- partnership_history |>
  mutate(row_id = row_number())

r3_loop_updates <- partnership_history |>
  filter(
    su_id %in% filter(loop_current_spouses, source_round == 3)$su_id,
    coalesce(marriage_record, 0) == 1 |
      !is.na(marbeginm) | !is.na(marbeginy),
    !coalesce(marriage_ended_record == 1, FALSE),
    is.na(marendm), is.na(marendy),
    is.na(mstatus) | mstatus == 1
  ) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 + coalesce(marbeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(su_id, row_id) |>
  inner_join(
    loop_current_spouses |>
      filter(source_round == 3) |>
      select(su_id, update_pgender, update_page, update_pagerel, update_fstsexy,
             update_marbeginm, update_marbeginy, update_livebfmr,
             update_cobeginm, update_cobeginy, update_cohabitation_record,
             update_cohabitation_ended_record),
    by = "su_id"
  ) |>
  left_join(r3_interview, by = "su_id") |>
  transmute(row_id,
            update_pgender, update_page, update_pagerel, update_fstsexy,
            update_marbeginm, update_marbeginy,
            update_livebfmr, update_cobeginm, update_cobeginy,
            update_cohabitation_record,
            update_cohabitation_ended_record,
            update_int_month = int_month, update_int_year = int_year)

partnership_history <- bind_rows(
  partnership_history |> filter(!row_id %in% r3_loop_updates$row_id),
  partnership_history |>
    inner_join(r3_loop_updates, by = "row_id") |>
    mutate(
      pgender = coalesce(update_pgender, pgender),
      page = coalesce(update_page, page),
      pagerel = coalesce(update_pagerel, pagerel),
      fstsexy = coalesce(update_fstsexy, fstsexy),
      marbeginm = coalesce(marbeginm, update_marbeginm),
      marbeginy = coalesce(marbeginy, update_marbeginy),
      livebfmr = coalesce(livebfmr, update_livebfmr),
      cobeginm = coalesce(cobeginm, update_cobeginm),
      cobeginy = coalesce(cobeginy, update_cobeginy),
      cohabitation_record = coalesce(update_cohabitation_record,
                                     cohabitation_record),
      cohabitation_ended_record = coalesce(
        update_cohabitation_ended_record, cohabitation_ended_record
      ),
      marriage_record = 1,
      marriage_ended_record = NA,
      mstatus = 1,
      round = 3,
      int_month = update_int_month,
      int_year = update_int_year
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           loop_number, marriage_end_type, row_id)
) |>
  arrange(row_id) |>
  select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
         cobeginm, cobeginy, coendm, coendy, int_month, int_year, pgender,
         round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end, page, pagerel,
         fstsexy, status_implied, loop_number, marriage_end_type)

# The history and marital status after Round 3 feed the Round 3 typologies
# in 02.
saveRDS(partnership_history, "../tmp/nshap_partnership_history_round3.rds")
saveRDS(r3_status, "../tmp/nshap_marital_status_round3.rds")

#### Round 4 ####
partnership_history <- partnership_history |>
  mutate(row_id = row_number())

# An end reported for the previous spouse closes the latest marriage.
r4_marriage_closures <- partnership_history |>
  filter(su_id %in%
           filter(prior_partner_update, source_round == 4,
                  marriage_ended, !married_partner)$su_id,
         !is.na(marbeginy) | !is.na(marbeginm) |
           coalesce(marriage_record, 0) == 1,
         !coalesce(marriage_ended_record == 1, FALSE),
         is.na(mstatus) | mstatus == 1,
         is.na(marendy), is.na(marendm)) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 + coalesce(marbeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(su_id, row_id) |>
  inner_join(filter(prior_partner_update, source_round == 4), by = "su_id")
partnership_history <- bind_rows(
  partnership_history |> filter(!row_id %in% r4_marriage_closures$row_id),
  partnership_history |>
    inner_join(r4_marriage_closures |>
                 left_join(r4_interview, by = "su_id") |>
                 transmute(row_id, new_end_type, prior_pgender,
                           new_marendm, new_marendy, w1m_sepdiv,
                           update_month = int_month, update_year = int_year),
               by = "row_id") |>
    mutate(
      pgender = coalesce(pgender, prior_pgender),
      marendm = coalesce(new_marendm, marendm),
      marendy = coalesce(new_marendy, marendy),
      mstatus = case_when(
        new_end_type == 1 ~ 4,
        new_end_type == 2 ~ 2,
        new_end_type == 3 ~ 3
      ),
      marriage_ended_record = 1,
      lived_together_after_end = if_else(w1m_sepdiv %in% 2, TRUE,
                                         lived_together_after_end),
      round = 4,
      int_month = update_month,
      int_year = update_year
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           loop_number, marriage_end_type, row_id)
) |>
  arrange(row_id)

# An unmatched ending is added as an ended marriage.
r4_added_rows <- prior_partner_update |>
  filter(source_round == 4, marriage_ended, !married_partner) |>
  anti_join(r4_marriage_closures, by = "su_id") |>
  transmute(
    su_id, round = 4, marriage_record = 1, pgender = prior_pgender,
    marriage_ended_record = 1,
    marendm = new_marendm, marendy = new_marendy,
    mstatus = case_when(
      new_end_type == 1 ~ 4,
      new_end_type == 2 ~ 2,
      new_end_type == 3 ~ 3
    )
  )

# Marrying the previous partner converts a cohabitation or adds a marriage.
r4_converted_cohabs <- partnership_history |>
  filter(su_id %in%
           filter(prior_partner_update, source_round == 4,
                  married_partner, new_livebfmr == 1)$su_id,
         !is.na(cobeginy) | !is.na(cobeginm) |
           coalesce(cohabitation_current_record, 0) == 1 |
           coalesce(cohabitation_record, 0) == 1,
         !coalesce(cohabitation_ended_record == 1, FALSE),
         is.na(coendy), is.na(coendm),
         is.na(marbeginy), is.na(marbeginm),
         is.na(marendy), is.na(marendm)) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 + coalesce(cobeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(su_id, row_id) |>
  inner_join(filter(prior_partner_update, source_round == 4,
                    married_partner), by = "su_id")
partnership_history <- bind_rows(
  partnership_history |> filter(!row_id %in% r4_converted_cohabs$row_id),
  partnership_history |>
    inner_join(r4_converted_cohabs |>
                 left_join(r4_interview, by = "su_id") |>
                 transmute(row_id, prior_pgender,
                           new_marbeginm, new_marbeginy,
                           new_cobeginm, new_cobeginy, marriage_ended,
                           new_end_type, new_marendm, new_marendy,
                           update_month = int_month, update_year = int_year),
               by = "row_id") |>
    mutate(
      pgender = coalesce(pgender, prior_pgender),
      marbeginm = coalesce(new_marbeginm, marbeginm),
      marbeginy = coalesce(new_marbeginy, marbeginy),
      cobeginm = coalesce(new_cobeginm, cobeginm),
      cobeginy = coalesce(new_cobeginy, cobeginy),
      marriage_record = 1,
      marriage_ended_record = if_else(marriage_ended, 1,
                                      marriage_ended_record),
      cohabitation_record = 1,
      cohabitation_current_record = NA,
      cohabitation_ended_record = 1,
      livebfmr = 1,
      marendm = if_else(marriage_ended & !is.na(new_marendm),
                        new_marendm, marendm),
      marendy = if_else(marriage_ended & !is.na(new_marendy),
                        new_marendy, marendy),
      mstatus = case_when(
        marriage_ended & new_end_type == 1 ~ 4,
        marriage_ended & new_end_type == 2 ~ 2,
        marriage_ended & new_end_type == 3 ~ 3,
        marriage_ended ~ NA,
        TRUE ~ 1
      ),
      round = 4,
      int_month = update_month,
      int_year = update_year
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           loop_number, marriage_end_type, row_id)
) |>
  arrange(row_id)
r4_added_rows <- bind_rows(
  r4_added_rows,
  prior_partner_update |>
    filter(source_round == 4, married_partner) |>
    anti_join(r4_converted_cohabs, by = "su_id") |>
    transmute(
      su_id, round = 4, marriage_record = 1, pgender = prior_pgender,
      marriage_ended_record = if_else(marriage_ended, 1, NA),
      marbeginm = new_marbeginm, marbeginy = new_marbeginy,
      livebfmr = new_livebfmr,
      cobeginm = if_else(coalesce(new_livebfmr, 2) == 1,
                         new_cobeginm, NA),
      cobeginy = if_else(coalesce(new_livebfmr, 2) == 1,
                         new_cobeginy, NA),
      cohabitation_record = if_else(new_livebfmr == 1, 1, NA),
      cohabitation_ended_record = if_else(new_livebfmr == 1, 1, NA),
      marendm = if_else(marriage_ended, new_marendm, NA),
      marendy = if_else(marriage_ended, new_marendy, NA),
      mstatus = case_when(
        marriage_ended & new_end_type == 1 ~ 4,
        marriage_ended & new_end_type == 2 ~ 2,
        marriage_ended & new_end_type == 3 ~ 3,
        marriage_ended ~ NA,
        TRUE ~ 1
      )
    )
)

# An end for the previous cohabiting partner closes the latest cohabitation.
r4_cohab_closures <- partnership_history |>
  filter(su_id %in%
           filter(prior_partner_update, source_round == 4,
                  prior_cohabitation_ended)$su_id,
         !is.na(cobeginy) | !is.na(cobeginm) |
           coalesce(cohabitation_current_record, 0) == 1 |
           coalesce(cohabitation_record, 0) == 1,
         !coalesce(cohabitation_ended_record == 1, FALSE),
         is.na(coendy), is.na(coendm),
         is.na(marbeginy), is.na(marbeginm),
         is.na(marendy), is.na(marendm),
         coalesce(marriage_record, 0) != 1) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 + coalesce(cobeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(su_id, row_id) |>
  inner_join(filter(prior_partner_update, source_round == 4,
                    prior_cohabitation_ended),
             by = "su_id")
partnership_history <- bind_rows(
  partnership_history |> filter(!row_id %in% r4_cohab_closures$row_id),
  partnership_history |>
    inner_join(r4_cohab_closures |>
                 left_join(r4_interview, by = "su_id") |>
                 transmute(row_id, prior_pgender,
                           new_coendm, new_coendy, new_partner_died,
                           update_month = int_month, update_year = int_year),
               by = "row_id") |>
    mutate(
      pgender = coalesce(pgender, prior_pgender),
      coendm = coalesce(new_coendm, coendm),
      coendy = coalesce(new_coendy, coendy),
      partner_died = coalesce(new_partner_died, partner_died),
      cohabitation_record = 1,
      cohabitation_current_record = NA,
      cohabitation_ended_record = 1,
      round = 4,
      int_month = update_month,
      int_year = update_year
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           loop_number, marriage_end_type, row_id)
) |>
  arrange(row_id)
r4_added_rows <- bind_rows(
  r4_added_rows,
  prior_partner_update |>
    filter(source_round == 4, cohabitation_ended) |>
    anti_join(r4_cohab_closures, by = "su_id") |>
    transmute(su_id, round = 4, cohabitation_record = 1,
              cohabitation_ended_record = 1, pgender = prior_pgender,
              cobeginm = new_cobeginm, cobeginy = new_cobeginy,
              coendm = new_coendm, coendy = new_coendy,
              partner_died = new_partner_died)
)

# A romantic partner who now cohabits is added only if no cohabitation is
# going.
r4_added_rows <- bind_rows(
  r4_added_rows,
  prior_partner_update |>
    filter(source_round == 4, new_cohabitation) |>
    anti_join(partnership_history |>
                filter(!is.na(cobeginy) | !is.na(cobeginm) |
                         coalesce(cohabitation_current_record, 0) == 1 |
                         coalesce(cohabitation_record, 0) == 1,
                       !coalesce(cohabitation_ended_record == 1, FALSE),
                       is.na(coendy), is.na(coendm),
                       is.na(marbeginy), is.na(marbeginm),
                       is.na(marendy), is.na(marendm),
                       coalesce(marriage_record, 0) != 1) |>
                distinct(su_id),
              by = "su_id") |>
    transmute(su_id, round = 4, cohabitation_record = 1,
              cohabitation_current_record = 1, pgender = prior_pgender,
              cobeginm = new_cobeginm, cobeginy = new_cobeginy)
)

partnership_history <- bind_rows(
  partnership_history |> select(su_id, scid, mstatus, marbeginm, marbeginy,
                                marendm, marendy,
                                livebfmr, cobeginm,
                                cobeginy, coendm,
                                coendy, int_month,
                                int_year, pgender,
                                round, partner_died,
                                marriage_record,
                                marriage_ended_record,
                                cohabitation_record,
                                cohabitation_current_record,
                                cohabitation_ended_record,
                                lived_together_after_end,
                                page, pagerel, fstsexy,
                                status_implied,
                                loop_number,
                                marriage_end_type),
  r4_added_rows |> left_join(r4_interview, by = "su_id")
)

# A loop repeating the current spouse fills the current marriage.
partnership_history <- partnership_history |>
  mutate(row_id = row_number())

r4_loop_updates <- partnership_history |>
  filter(
    su_id %in% filter(loop_current_spouses, source_round == 4)$su_id,
    coalesce(marriage_record, 0) == 1 |
      !is.na(marbeginm) | !is.na(marbeginy),
    !coalesce(marriage_ended_record == 1, FALSE),
    is.na(marendm), is.na(marendy),
    is.na(mstatus) | mstatus == 1
  ) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 + coalesce(marbeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(su_id, row_id) |>
  inner_join(
    loop_current_spouses |>
      filter(source_round == 4) |>
      select(su_id, update_pgender, update_page, update_pagerel, update_fstsexy,
             update_marbeginm, update_marbeginy, update_livebfmr,
             update_cobeginm, update_cobeginy, update_cohabitation_record,
             update_cohabitation_ended_record),
    by = "su_id"
  ) |>
  left_join(r4_interview, by = "su_id") |>
  transmute(row_id,
            update_pgender, update_page, update_pagerel, update_fstsexy,
            update_marbeginm, update_marbeginy,
            update_livebfmr, update_cobeginm, update_cobeginy,
            update_cohabitation_record,
            update_cohabitation_ended_record,
            update_int_month = int_month, update_int_year = int_year)

partnership_history <- bind_rows(
  partnership_history |> filter(!row_id %in% r4_loop_updates$row_id),
  partnership_history |>
    inner_join(r4_loop_updates, by = "row_id") |>
    mutate(
      pgender = coalesce(update_pgender, pgender),
      page = coalesce(update_page, page),
      pagerel = coalesce(update_pagerel, pagerel),
      fstsexy = coalesce(update_fstsexy, fstsexy),
      marbeginm = coalesce(marbeginm, update_marbeginm),
      marbeginy = coalesce(marbeginy, update_marbeginy),
      livebfmr = coalesce(livebfmr, update_livebfmr),
      cobeginm = coalesce(cobeginm, update_cobeginm),
      cobeginy = coalesce(cobeginy, update_cobeginy),
      cohabitation_record = coalesce(update_cohabitation_record,
                                     cohabitation_record),
      cohabitation_ended_record = coalesce(
        update_cohabitation_ended_record, cohabitation_ended_record
      ),
      marriage_record = 1,
      marriage_ended_record = NA,
      mstatus = 1,
      round = 4,
      int_month = update_int_month,
      int_year = update_int_year
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           loop_number, marriage_end_type, row_id)
) |>
  arrange(row_id) |>
  select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
         cobeginm, cobeginy, coendm, coendy, int_month, int_year, pgender,
         round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end, page, pagerel,
         fstsexy, status_implied, loop_number, marriage_end_type)

partnership_history <- bind_rows(
  partnership_history,
  bind_rows(loop_marriages, loop_cohabs) |>
    filter(source_round == 4) |>
    select(su_id, loop_number, lived_together_after_end, marriage_record,
           marriage_ended_record, pgender, page, pagerel, fstsexy,
           marbeginm, marbeginy, marendm, marendy, livebfmr,
           cohabitation_record, cohabitation_ended_record,
           marriage_end_type, cobeginm, cobeginy,
           cohabitation_current_record, coendm, coendy, partner_died) |>
    arrange(su_id, loop_number) |>
    mutate(round = 4) |>
    left_join(r4_interview, by = "su_id")
)

#### Remove double-reported marriages ####
# Repeats of a marriage across rounds keep only the fullest row.
partnership_history <- partnership_history |>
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
         fstsexy, status_implied, loop_number, marriage_end_type)

#### Add current partnerships missing from the histories ####
# Status comes from the latest round that reports one.
latest_current_partnership <- bind_rows(
  read_dta("../data/nshap_w1_core.dta",
           col_select = c(su_id, maritlst, int_start)) |>
    transmute(su_id, interview_round = 1, maritlst = as.numeric(maritlst),
              int_month = as.integer(int_start) %% 12 + 1,
              int_year = 1960 + as.integer(int_start) %/% 12),
  read_dta("../data/nshap_w2_core.dta",
           col_select = c(su_id, maritlst, int_start)) |>
    transmute(su_id, interview_round = 2, maritlst = as.numeric(maritlst),
              int_month = as.integer(int_start) %% 12 + 1,
              int_year = 1960 + as.integer(int_start) %/% 12),
  read_dta("../data/nshap_w3_core.dta",
           col_select = c(su_id, maritlst, int_start)) |>
    transmute(su_id, interview_round = 3, maritlst = as.numeric(maritlst),
              int_month = as.integer(int_start) %% 12 + 1,
              int_year = 1960 + as.integer(int_start) %/% 12),
  read_dta("../data/2024_03_20_nshap_r4_raw_plus_lbq.dta",
           col_select = c(su_id, maritlst)) |>
    transmute(su_id, interview_round = 4,
              maritlst = as.numeric(maritlst)) |>
    left_join(r4_interview, by = "su_id")
) |>
  filter(!is.na(maritlst) & maritlst > 0) |>
  group_by(su_id) |>
  summarise(maritlst_latest = maritlst[which.max(interview_round)],
            latest_round = max(interview_round),
            latest_interview_month = int_month[which.max(interview_round)],
            latest_interview_year = int_year[which.max(interview_round)],
            .groups = "drop") |>
  left_join(current_partnership_details,
            by = c("su_id", "latest_round" = "source_round"))

latest_current_partnership <- latest_current_partnership |>
  mutate(reconcile_status = case_when(
    # Cohabiting counts as married if they say they are still married or the
    # dates match.
    maritlst_latest == 2 &
      su_id %in% (partnership_history |>
                    filter(!is.na(marbeginy) | !is.na(marbeginm) |
                             coalesce(marriage_record, 0) == 1,
                           !coalesce(marriage_ended_record == 1, FALSE),
                           is.na(marendy), is.na(marendm),
                           is.na(mstatus) | mstatus == 1) |>
                    inner_join(latest_current_partnership |>
                                 select(su_id, latest_round,
                                        current_partner_cobeginy),
                               by = "su_id") |>
                    left_join(
                      bind_rows(
                        read_dta("../data/nshapw3_main.dta",
                                 col_select = c(su_id, w1m_still)) |>
                          mutate(latest_round = 3),
                        read_dta(
                          "../data/2024_03_20_nshap_r4_raw_plus_lbq.dta",
                          col_select = c(su_id, w1m_still)
                        ) |>
                          mutate(latest_round = 4)
                      ) |>
                        zap_labels(),
                      by = c("su_id", "latest_round")
                    ) |>
                    filter(w1m_still == 1 |
                             marbeginy == current_partner_cobeginy |
                             cobeginy == current_partner_cobeginy) |>
                    pull(su_id)) ~ 1,
    # Married with only an unmarried partner counts as cohabiting.
    maritlst_latest == 1 &
      !su_id %in% (partnership_history |>
                     filter(!is.na(marbeginy) | !is.na(marbeginm) |
                              coalesce(marriage_record, 0) == 1,
                            !coalesce(marriage_ended_record == 1, FALSE),
                            is.na(marendy), is.na(marendm),
                            is.na(mstatus) | mstatus == 1) |>
                     pull(su_id)) &
      su_id %in% (partnership_history |>
                    filter(coalesce(marriage_record, 0) != 1,
                           is.na(marbeginy), is.na(marbeginm),
                           is.na(marendy), is.na(marendm),
                           !is.na(cobeginy) | !is.na(cobeginm) |
                             coalesce(cohabitation_current_record, 0) == 1 |
                             coalesce(cohabitation_record, 0) == 1,
                           !coalesce(cohabitation_ended_record == 1, FALSE),
                           is.na(coendy), is.na(coendm)) |>
                    pull(su_id)) ~ 2,
    TRUE ~ maritlst_latest
  ))

# A married or cohabiting status fills the current union.
partnership_history <- partnership_history |>
  mutate(row_id = row_number())

latest_marriage_updates <- partnership_history |>
  inner_join(latest_current_partnership |>
               filter(reconcile_status == 1), by = "su_id") |>
  filter((!is.na(marbeginm) | !is.na(marbeginy) |
            coalesce(marriage_record, 0) == 1),
         !coalesce(marriage_ended_record == 1, FALSE),
         is.na(marendm), is.na(marendy),
         is.na(mstatus) | mstatus == 1) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 + coalesce(marbeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(row_id, starts_with("current_partner_"), latest_round,
         latest_interview_month, latest_interview_year)

partnership_history <- bind_rows(
  partnership_history |>
    filter(!row_id %in% latest_marriage_updates$row_id),
  partnership_history |>
    inner_join(latest_marriage_updates, by = "row_id") |>
    mutate(
      marbeginm = coalesce(marbeginm, current_partner_marbeginm),
      marbeginy = coalesce(marbeginy, current_partner_marbeginy),
      livebfmr = coalesce(livebfmr, current_partner_livebfmr),
      cobeginm = if_else(coalesce(current_partner_livebfmr == 1, FALSE),
                         coalesce(cobeginm, current_partner_livebfmrm),
                         cobeginm),
      cobeginy = if_else(coalesce(current_partner_livebfmr == 1, FALSE),
                         coalesce(cobeginy, current_partner_livebfmry),
                         cobeginy),
      pgender = coalesce(current_partner_pgender, pgender),
      page = coalesce(current_partner_page, page),
      pagerel = coalesce(current_partner_pagerel, pagerel),
      fstsexy = coalesce(fstsexy, current_partner_fstsexy),
      cohabitation_record = if_else(
        coalesce(current_partner_livebfmr == 1, FALSE), 1, cohabitation_record
      ),
      marriage_record = 1,
      marriage_ended_record = NA,
      mstatus = 1,
      round = latest_round,
      int_month = latest_interview_month,
      int_year = latest_interview_year,
      selected_current_marriage = TRUE
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           loop_number, marriage_end_type, row_id,
           selected_current_marriage)
) |>
  arrange(row_id)

latest_cohabitation_updates <- partnership_history |>
  inner_join(latest_current_partnership |>
               filter(reconcile_status == 2), by = "su_id") |>
  filter((!is.na(cobeginm) | !is.na(cobeginy) |
            coalesce(cohabitation_record, 0) == 1),
         coalesce(marriage_record, 0) != 1 |
           coalesce(cohabitation_current_record, 0) == 1,
         !coalesce(cohabitation_ended_record == 1, FALSE),
         is.na(coendm), is.na(coendy)) |>
  group_by(su_id) |>
  slice_max(order_by = round * 10000 +
              1000 * coalesce(cohabitation_current_record, 0) +
              coalesce(cobeginy, 0),
            n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(row_id, starts_with("current_partner_"), latest_round,
         latest_interview_month, latest_interview_year)

partnership_history <- bind_rows(
  partnership_history |>
    filter(!row_id %in% latest_cohabitation_updates$row_id),
  partnership_history |>
    inner_join(latest_cohabitation_updates, by = "row_id") |>
    mutate(
      cobeginm = coalesce(cobeginm, current_partner_cobeginm),
      cobeginy = coalesce(cobeginy, current_partner_cobeginy),
      pgender = coalesce(current_partner_pgender, pgender),
      page = coalesce(current_partner_page, page),
      pagerel = coalesce(current_partner_pagerel, pagerel),
      fstsexy = coalesce(fstsexy, current_partner_fstsexy),
      cohabitation_record = 1,
      cohabitation_current_record = 1,
      cohabitation_ended_record = NA,
      mstatus = if_else(coalesce(marriage_record, 0) != 1, 5, mstatus),
      round = latest_round,
      int_month = latest_interview_month,
      int_year = latest_interview_year,
      selected_current_cohabitation = TRUE
    ) |>
    select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy,
           livebfmr, cobeginm, cobeginy, coendm, coendy, int_month,
           int_year, pgender, round, partner_died, marriage_record,
           marriage_ended_record, cohabitation_record,
           cohabitation_current_record, cohabitation_ended_record,
           lived_together_after_end, page, pagerel, fstsexy, status_implied,
           loop_number, marriage_end_type, row_id,
           selected_current_marriage, selected_current_cohabitation)
) |>
  arrange(row_id) |>
  select(su_id, scid, mstatus, marbeginm, marbeginy, marendm, marendy, livebfmr,
         cobeginm, cobeginy, coendm, coendy, int_month, int_year, pgender,
         round, partner_died, marriage_record, marriage_ended_record,
         cohabitation_record, cohabitation_current_record,
         cohabitation_ended_record, lived_together_after_end, page, pagerel,
         fstsexy, status_implied, loop_number, marriage_end_type,
         selected_current_marriage, selected_current_cohabitation)

partnership_history <- bind_rows(
  partnership_history,
  latest_current_partnership |>
    filter(
      # A current marriage, or a widowed status with no partner who died, is
      # added only if no marriage is going.
      ((reconcile_status == 1 |
          (reconcile_status == 5 &
             !su_id %in% filter(partnership_history,
                                coalesce(mstatus, 0) == 4 |
                                  coalesce(marriage_end_type, 0) == 1 |
                                  coalesce(partner_died, 0) == 1)$su_id)) &
         !su_id %in% filter(partnership_history,
                            !is.na(marbeginy) | !is.na(marbeginm) |
                              coalesce(marriage_record, 0) == 1,
                            !coalesce(marriage_ended_record == 1, FALSE),
                            !(mstatus %in% 2:4))$su_id) |
        # A current cohabitation is added only if none is going.
        (reconcile_status == 2 &
           !su_id %in% filter(partnership_history,
                              !is.na(cobeginy) | !is.na(cobeginm) |
                                coalesce(cohabitation_record, 0) == 1,
                              !coalesce(cohabitation_ended_record == 1, FALSE),
                              coalesce(cohabitation_current_record, 0) == 1 |
                                (is.na(coendy) & is.na(coendm) &
                                   coalesce(marriage_record, 0) != 1))$su_id) |
        # Separated or divorced adds a marriage only with no relationship at
        # all.
        (reconcile_status %in% 3:4 &
           !su_id %in% filter(partnership_history,
                              !is.na(marbeginy) | !is.na(marbeginm) |
                                !is.na(marendy) | !is.na(marendm) |
                                coalesce(marriage_record, 0) == 1 |
                                !is.na(cobeginy) | !is.na(cobeginm) |
                                !is.na(coendy) | !is.na(coendm) |
                                coalesce(cohabitation_record, 0) == 1 |
                                coalesce(cohabitation_current_record, 0) == 1
                              )$su_id) |
        (reconcile_status == 6 & !su_id %in% partnership_history$su_id)
    ) |>
    transmute(
      su_id, status_implied = TRUE,
      marriage_record = if_else(reconcile_status %in% c(1, 3:5), 1, NA),
      marriage_ended_record = if_else(reconcile_status %in% 3:5, 1, NA),
      cohabitation_record = if_else(
        reconcile_status == 2 |
          (reconcile_status == 1 &
             coalesce(current_partner_livebfmr == 1, FALSE)),
        1, NA
      ),
      cohabitation_current_record = if_else(reconcile_status == 2, 1, NA),
      mstatus = case_when(
        reconcile_status == 1 ~ 1,
        reconcile_status == 2 ~ 5,
        reconcile_status == 3 ~ 3,
        reconcile_status == 4 ~ 2,
        reconcile_status == 5 ~ 4
      ),
      marbeginm = if_else(reconcile_status == 1, current_partner_marbeginm, NA),
      marbeginy = if_else(reconcile_status == 1, current_partner_marbeginy, NA),
      livebfmr = if_else(reconcile_status == 1, current_partner_livebfmr, NA),
      cobeginm = case_when(
        reconcile_status == 2 ~ current_partner_cobeginm,
        reconcile_status == 1 &
          coalesce(current_partner_livebfmr == 1, FALSE) ~
          current_partner_livebfmrm
      ),
      cobeginy = case_when(
        reconcile_status == 2 ~ current_partner_cobeginy,
        reconcile_status == 1 &
          coalesce(current_partner_livebfmr == 1, FALSE) ~
          current_partner_livebfmry
      ),
      pgender = if_else(reconcile_status %in% 1:2,
                        current_partner_pgender, NA),
      pagerel = if_else(reconcile_status %in% 1:2,
                        current_partner_pagerel, NA),
      fstsexy = if_else(reconcile_status %in% 1:2,
                        current_partner_fstsexy, NA),
      page = if_else(reconcile_status %in% 1:2,
                     current_partner_page, NA),
      selected_current_marriage = reconcile_status == 1,
      selected_current_cohabitation = reconcile_status == 2,
      round = latest_round,
      int_month = latest_interview_month,
      int_year = latest_interview_year
    )
)

# Next-round roster deaths of the cohabiting partner, earliest report kept.
roster_partner_deaths <- bind_rows(
  read_dta("../data/nshap_w1_core.dta",
           col_select = c(su_id, maritlst, splineno, int_start)) |>
    zap_labels() |>
    # splineno .c missing, 1-6 roster line
    transmute(su_id, maritlst, line = splineno,
              prior_year = 1960 + as.integer(int_start) %/% 12) |>
    inner_join(
      read_dta("../data/nshap_w2_main_results.dta",
               col_select = c(SU_ID, matches("^W1ROS(A[1-5]|B)_STLLIV$"))) |>
        zap_labels() |>
        # stlliv 1 living, 2 not living, negative codes missing
        pivot_longer(-SU_ID, values_to = "living") |>
        mutate(line = match(substr(name, 6, 7),
                            c("A1", "A2", "A3", "A4", "A5", "B_"))),
      by = c("su_id" = "SU_ID", "line")
    ),
  read_dta("../data/nshap_w2_core.dta", col_select = c(su_id, maritlst)) |>
    zap_labels() |>
    left_join(read_dta("../data/nshap_w2_main_results.dta",
                       col_select = c(SU_ID, spouseln)) |>
                zap_labels(),
              by = c("su_id" = "SU_ID")) |>
    left_join(r2_interview |> select(su_id, prior_year = int_year),
              by = "su_id") |>
    inner_join(
      read_dta("../data/nshapw3_main.dta",
               col_select = c(su_id, matches("^w1ros(a[1-5]|b)_stlliv$"))) |>
        zap_labels() |>
        pivot_longer(-su_id, values_to = "living") |>
        mutate(line = match(substr(name, 6, 7),
                            c("a1", "a2", "a3", "a4", "a5", "b_"))),
      # Round 2 spouseln -5 missing, 1-6
      by = c("su_id", "spouseln" = "line")
    ),
  read_dta("../data/nshap_w3_core.dta", col_select = c(su_id, maritlst)) |>
    zap_labels() |>
    left_join(read_dta("../data/nshapw3_main.dta",
                       col_select = c(su_id, spouseln)) |>
                zap_labels(),
              by = "su_id") |>
    left_join(r3_interview |> select(su_id, prior_year = int_year),
              by = "su_id") |>
    inner_join(
      read_dta("../data/2024_03_20_nshap_r4_raw_plus_lbq.dta",
               col_select = c(su_id,
                              matches("^w1ros([7-9]|1[0-2])_stlliv$"))) |>
        zap_labels() |>
        pivot_longer(-su_id, values_to = "living") |>
        # Round 4 numbers the Round 3 roster lines from 7.
        mutate(line = as.numeric(sub("w1ros([0-9]+)_stlliv", "\\1",
                                     name)) - 6),
      by = c("su_id", "spouseln" = "line")
    )
) |>
  filter(maritlst == 2, living == 2) |>
  summarise(prior_year = min(prior_year), .by = su_id)

#### mstatus, scid, and end reason ####
nshap_par_hisr1234 <- partnership_history |>
  left_join(latest_current_partnership |>
              select(su_id, maritlst_latest, reconcile_status, latest_round,
                     latest_interview_month, latest_interview_year),
            by = "su_id") |>
  mutate(
    # An end date after the interview is removed, but the ending is kept.
    future_marriage_end = coalesce(marendy > int_year, FALSE) |
      coalesce(marendy == int_year & marendm > int_month, FALSE),
    marriage_ended_record = if_else(future_marriage_end,
                                    1, marriage_ended_record),
    marendm = if_else(future_marriage_end, NA, marendm),
    marendy = if_else(future_marriage_end, NA, marendy),
    # Missing status takes the end type, else married, or never married.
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
    cobeginy = if_else(has_mar & !has_coh, NA, cobeginy)
  ) |>
  # A repeated marriage keeps the fullest row and is ended if any row is.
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
  ungroup() |>
  # scid is 1+ for marriages, 101+ cohabitations, 201+ respondent-only rows.
  group_by(su_id) |>
  mutate(
    scid = case_when(
      has_mar ~
        rank(if_else(has_mar, coalesce(marbeginy, marendy, int_year) * 100 +
                       coalesce(marbeginm, 0), NA),
             ties.method = "first", na.last = "keep"),
      has_coh & !has_mar ~
        100 + rank(if_else(has_coh & !has_mar,
                           coalesce(cobeginy, coendy, int_year) * 100 +
                             coalesce(cobeginm, 0), NA),
                   ties.method = "first", na.last = "keep"),
      TRUE ~ 200 + rank(if_else(!has_mar & !has_coh, round, NA),
                        ties.method = "first", na.last = "keep")
    ),
    # Extra unions still going at the latest status end at an unknown date.
    intact_marriage = has_mar &
      !coalesce(marriage_ended_record == 1, FALSE) &
      is.na(marendy) & is.na(marendm) &
      (is.na(mstatus) | mstatus == 1),
    # The current marriage picked from the latest status is kept, else the
    # last one.
    last_intact_marriage = max(if_else(
      intact_marriage &
        (coalesce(selected_current_marriage, FALSE) |
           !any(intact_marriage &
                  coalesce(selected_current_marriage, FALSE))),
      scid, -Inf
    )),
    mstatus = case_when(
      intact_marriage & scid == last_intact_marriage &
        reconcile_status == 3 ~ 3,
      intact_marriage & scid == last_intact_marriage &
        reconcile_status == 4 ~ 2,
      intact_marriage & scid == last_intact_marriage &
        reconcile_status == 5 ~ 4,
      intact_marriage & reconcile_status != 1 & mstatus == 1 ~ NA,
      intact_marriage & reconcile_status == 1 &
        scid != last_intact_marriage & mstatus == 1 ~ NA,
      TRUE ~ mstatus
    ),
    marriage_ended_record = case_when(
      intact_marriage & reconcile_status != 1 ~ 1,
      intact_marriage & reconcile_status == 1 &
        scid != last_intact_marriage ~ 1,
      TRUE ~ marriage_ended_record
    ),
    intact_cohabitation = has_coh &
      !coalesce(cohabitation_ended_record == 1, FALSE) &
      (coalesce(cohabitation_current_record, 0) == 1 |
         (!has_mar & is.na(coendm) & is.na(coendy))),
    last_intact_cohabitation = max(if_else(
      intact_cohabitation &
        (coalesce(selected_current_cohabitation, FALSE) |
           !any(intact_cohabitation &
                  coalesce(selected_current_cohabitation, FALSE))),
      scid, -Inf
    )),
    cohabitation_current_record = case_when(
      intact_cohabitation & reconcile_status == 2 &
        scid == last_intact_cohabitation ~ 1,
      intact_cohabitation ~ NA,
      TRUE ~ cohabitation_current_record
    ),
    cohabitation_ended_record = case_when(
      intact_cohabitation &
        !(reconcile_status == 2 & scid == last_intact_cohabitation) ~ 1,
      TRUE ~ cohabitation_ended_record
    ),
    # A row closed or retyped by the latest status takes that interview.
    round = if_else(
      (intact_marriage & coalesce(marriage_ended_record == 1, FALSE)) |
        (intact_cohabitation & coalesce(cohabitation_ended_record == 1, FALSE)),
      latest_round, round
    ),
    int_month = if_else(
      (intact_marriage & coalesce(marriage_ended_record == 1, FALSE)) |
        (intact_cohabitation & coalesce(cohabitation_ended_record == 1, FALSE)),
      latest_interview_month, int_month
    ),
    int_year = if_else(
      (intact_marriage & coalesce(marriage_ended_record == 1, FALSE)) |
        (intact_cohabitation & coalesce(cohabitation_ended_record == 1, FALSE)),
      latest_interview_year, int_year
    )
  ) |>
  ungroup() |>
  left_join(roster_partner_deaths, by = "su_id") |>
  mutate(
    # A roster death ends a cohabitation going at the previous interview.
    partner_died = if_else(
      !has_mar & has_coh & is.na(partner_died) &
        coalesce(cobeginy <= prior_year, FALSE) &
        coalesce(coendy >= prior_year, TRUE) &
        (coalesce(cohabitation_ended_record, 0) == 1 |
           !is.na(coendy) | !is.na(coendm)),
      1, partner_died
    ),
    end_reason = case_when(
      has_mar & mstatus == 4 ~ "widowed",
      has_mar & mstatus %in% c(2, 3) ~ "divorced_separated",
      has_mar & (!is.na(marendy) | !is.na(marendm) |
                   coalesce(marriage_ended_record, 0) == 1) ~
        "ended_unknown",
      has_mar ~ NA,
      has_coh & partner_died == 1 ~ "partner_died",
      # A cohabitation whose partner did not die ended for another reason.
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
    ),
    # Earliest partnership year, or the first-sex year if none was reported.
    beginy_est = case_when(
      !is.na(marbeginy) & !is.na(cobeginy) ~ pmin(marbeginy, cobeginy),
      !is.na(marbeginy) ~ marbeginy,
      !is.na(cobeginy) ~ cobeginy,
      !is.na(fstsexy) & fstsexy >= 1900 ~ fstsexy
    ),
    # An age of 0 is an entry error.
    page = if_else(page > 0, page, NA),
    # First-sex years below 1900 are codes.
    fstsexy = if_else(fstsexy >= 1900, fstsexy, NA),
    # Respondent-only rows have no marital status.
    mstatus = if_else(has_mar | has_coh, mstatus, NA),
    # On marriage rows the stop date serves only as the marriage end.
    marendm = if_else(mar_ended, coalesce(marendm, coendm), marendm),
    marendy = if_else(mar_ended, coalesce(marendy, coendy), marendy),
    coendm = if_else(has_mar, NA, coendm),
    coendy = if_else(has_mar, NA, coendy),
    # A status-implied row that gained a start date counts as reported.
    status_implied = coalesce(status_implied, FALSE) &
      is.na(marbeginy) & is.na(marbeginm) &
      is.na(cobeginy) & is.na(cobeginm),
    lived_together_after_end = coalesce(lived_together_after_end, FALSE)
  ) |>
  # Respondents with no partnerships keep one placeholder row.
  group_by(su_id) |>
  filter(has_mar | has_coh | (!any(has_mar | has_coh) & row_number() == 1)) |>
  ungroup() |>
  arrange(su_id, scid) |>
  select(su_id, scid, round, mstatus, marbeginm, marbeginy,
         marendm, marendy, livebfmr, cobeginm, cobeginy, coendm, coendy,
         fstsexy, beginy_est, pgender, page, pagerel, has_mar, has_coh,
         mar_ended, coh_ended, end_reason, status_implied,
         lived_together_after_end, int_month, int_year, maritlst_latest)

#### Partnership-history trajectories (7/11/14 categories) ####
nshap_par_hisr1234 <- nshap_par_hisr1234 |>
  left_join(
    nshap_par_hisr1234 |>
      group_by(su_id) |>
      summarise(
        n_marriages = sum(has_mar),
        n_nonmarital_cohabitations = sum(has_coh & !has_mar),
        n_divorced_separated = sum(has_mar & end_reason == "divorced_separated",
                                   na.rm = TRUE),
        n_widowed = sum(has_mar & end_reason == "widowed", na.rm = TRUE),
        n_ended_unknown = sum(has_mar & end_reason == "ended_unknown",
                              na.rm = TRUE),
        any_intact_marriage = any(has_mar & !mar_ended),
        any_intact_cohabitation = any(has_coh & !coh_ended),
        .groups = "drop"
      ) |>
      transmute(
        su_id,
        part_history_14 = case_when(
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
        part_history_11 = case_when(
          n_marriages == 0 & n_nonmarital_cohabitations == 0 ~
            "Never partnered",
          n_marriages == 0 & any_intact_cohabitation ~
            "Cohabiting, never married",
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
        part_history_7 = case_when(
          n_marriages == 0 & n_nonmarital_cohabitations == 0 ~
            "Never partnered",
          n_marriages == 0 & any_intact_cohabitation ~ "Currently cohabiting",
          n_marriages == 0 ~ "Formerly cohabited",
          any_intact_marriage & n_marriages == 1 ~ "Continuously married",
          any_intact_marriage ~ "Remarried",
          !any_intact_marriage & any_intact_cohabitation ~
            "Currently cohabiting",
          !any_intact_marriage & n_widowed >= 1 ~ "Ever Widowed",
          !any_intact_marriage ~ "Divorced/separated"
        )
      ),
    by = "su_id"
  )

saveRDS(nshap_par_hisr1234, "output/nshap_par_hisr1234.rds")

write_dta(
  nshap_par_hisr1234 |>
    mutate(
      su_id = labelled(su_id, label = "Respondent identifier"),
      scid = labelled(scid, label = "Record number within respondent"),
      round = labelled(
        round, c("Round 1" = 1, "Round 2" = 2, "Round 3" = 3, "Round 4" = 4),
        label = "Round of the latest update contributing to the row"
      ),
      mstatus = labelled(
        mstatus,
        c("married" = 1, "divorced" = 2, "separated" = 3, "widowed" = 4,
          "never married this partner" = 5),
        label = "Marital status of the relationship on that row"
      ),
      marbeginm = labelled(marbeginm, label = "Reported marriage start month"),
      marbeginy = labelled(marbeginy, label = "Reported marriage start year"),
      marendm = labelled(marendm, label = "Reported marriage end month"),
      marendy = labelled(marendy, label = "Reported marriage end year"),
      livebfmr = labelled(
        livebfmr, c("yes" = 1, "no" = 2),
        label = "Lived together before marriage"
      ),
      cobeginm = labelled(
        cobeginm, label = "Reported cohabitation start month"
      ),
      cobeginy = labelled(
        cobeginy, label = "Reported cohabitation start year"
      ),
      coendm = labelled(
        coendm, label = "Reported end month of a non-marital cohabitation"
      ),
      coendy = labelled(
        coendy, label = "Reported end year of a non-marital cohabitation"
      ),
      fstsexy = labelled(
        fstsexy, label = "Reported year of first sex with this partner"
      ),
      beginy_est = labelled(
        beginy_est,
        label = "Earliest reported partnership year, first-sex year fallback"
      ),
      pgender = labelled(
        pgender, c("male" = 1, "female" = 2), label = "Partner gender"
      ),
      page = labelled(
        page, label = "Partner age reported at the interview that supplied it"
      ),
      pagerel = labelled(
        pagerel, c("older" = 1, "younger" = 2, "same age" = 3),
        label = "Partner age relative to the respondent"
      ),
      has_mar = labelled(
        as.integer(has_mar), c("no" = 0, "yes" = 1),
        label = "Row contains a marriage"
      ),
      has_coh = labelled(
        as.integer(has_coh), c("no" = 0, "yes" = 1),
        label = "Row contains cohabitation, including premarital cohabitation"
      ),
      mar_ended = labelled(
        as.integer(mar_ended), c("no" = 0, "yes" = 1),
        label = "Marriage had ended by the row's latest update"
      ),
      coh_ended = labelled(
        as.integer(coh_ended), c("no" = 0, "yes" = 1),
        label = "Cohabitation had ended or transitioned to marriage"
      ),
      end_reason = labelled(
        end_reason,
        label = "Relationship ending category, missing if it has not ended"
      ),
      int_month = labelled(
        int_month, label = "Interview month of the latest update"
      ),
      int_year = labelled(
        int_year, label = "Interview year of the latest update"
      ),
      maritlst_latest = labelled(
        maritlst_latest,
        c("married" = 1, "living with a partner" = 2, "separated" = 3,
          "divorced" = 4, "widowed" = 5, "never married" = 6),
        label = "Respondent's latest reported marital status"
      ),
      part_history_14 = labelled(
        part_history_14, label = "Final partnership history in 14 categories"
      ),
      part_history_11 = labelled(
        part_history_11, label = "Final partnership history in 11 categories"
      ),
      part_history_7 = labelled(
        part_history_7, label = "Final partnership history in 7 categories"
      ),
      status_implied = labelled(
        as.integer(status_implied), c("no" = 0, "yes" = 1),
        label = "Row added from a marital-status report, no start date reported"
      ),
      lived_together_after_end = labelled(
        as.integer(lived_together_after_end), c("no" = 0, "yes" = 1),
        label = paste("Respondent reported living with this former spouse",
                      "after the marriage ended")
      )
    ),
  "output/nshap_par_hisr1234.dta"
)
