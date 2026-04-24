# data --------------------------------------------------------------------

load(file = here::here("data/proposals.RData"))

# prepare treaty arts data for Council ------------------------------------

expand_arts <- function(row){

  row_subset <- row |>
    select(celex, article, paragraph, line, point, tire, sentence) |>
    select(
      where(
        ~!all(is.na(.x))
      )
    )

  build = str_c(row_subset$celex, "-")

  df <- tibble(
    celex_long = build,
    celex_depth = 1,
    treaty = row$treaty,
    year_from = row$from_year,
    year_until = row$until_year,
    rule = row$Council_role,
    main_rule = row$principal_procedure
  )

  if (ncol(row_subset) == 1){
    return(df)
  }

  for (i in 2:ncol(row_subset)){

    build = str_c(
      build,
      as.character(row_subset[1,i]),
      sep = ""
    )

    df <- bind_rows(df,
                    tibble(celex_long = build,
                           celex_depth = i,
                           treaty = row$treaty,
                           year_from = row$from_year,
                           year_until = row$until_year,
                           rule = row$Council_role,
                           main_rule = row$principal_procedure))

  }

  return(df)

}

out <- list()

for (j in 1:nrow(treaty_arts_standard_council)){

  out[[j]] <- expand_arts(treaty_arts_standard_council[j,])

}

treaty_rules <- out |>
  bind_rows() |>
  mutate(celex_long = str_remove(celex_long, "-$")) |>
  distinct()

treaty_rules_long <- treaty_rules |>
  rowwise() |>
  mutate(year = list(seq(year_from, year_until))) |>
  unnest(year) |>
  select(-year_from, -year_until)

# Council: match Treaty LBs to target acts --------------------------------

proposals_lbs_allmatches <- proposals |>
  separate_longer_delim(lbs_standard, delim = "~~~") |>
  left_join(treaty_rules_long,
            by = c("lbs_standard" = "celex_long", "doc_year" = "year"),
            relationship = "many-to-many") |>
  group_by(id_euprop, lbs_standard) |>
  mutate(match_no = 1:n()) |>
  ungroup()

proposals_rule_prelim <- proposals_lbs_allmatches |>
  arrange(id_euprop, lbs_standard, desc(celex_depth), desc(main_rule)) |>
  group_by(id_euprop, lbs_standard) |>
  slice(1) |>
  ungroup()

empirical_pairs <- proposals_rule_prelim |>
  select(id_euprop, doc_year, date_doc, lbs_standard, rule) |>
  filter(!is.na(rule)) |>
  count(lbs_standard, rule, sort = T) |>
  mutate(n_unique = n_distinct(rule), .by = lbs_standard) |>
  filter(n_unique == 1) |>
  transmute(lbs_standard, empirical_rule = rule)

proposals_rule_prelim <- proposals_rule_prelim |>
  left_join(empirical_pairs) |>
  mutate(rule = coalesce(rule, empirical_rule))

proposals_rule_prelim <- proposals_rule_prelim |>
  mutate(
    rule = case_when(
      lbs_standard %in% c("11957E100A","11992E100A") ~ "vote",
      lbs_standard %in% c("11957E189C","11992E189C","12008E294") ~ "vote",
      lbs_standard %in% c("11957E043", "11992E043") & doc_year > 1966 ~ "vote",
      T ~ rule
    )
  )

proposals_Council_rule <- proposals_rule_prelim |>
  summarize(
    rule_council = case_when(
      all(rule == "unanimity") ~ "unanimity",
      all(rule == "vote") ~ "vote",
      all(rule == "none") ~ "none",
      all(is.na(rule)) ~ "unknown",
      any(rule == "unanimity") ~ "unanimity",
      any(rule == "vote") ~ "vote",
      any(rule == "none") ~ "none",
      any(is.na(rule)) ~ "unknown",
      T ~ "ambiguous"
    ),
    .by = id_euprop
  )

proposals <- left_join(proposals, proposals_Council_rule)

# prepare treaty arts for EP ----------------------------------------------

expand_arts <- function(row){

  row_subset <- row |>
    select(celex, article, paragraph, line, point, tire, sentence) |>
    select(
      where(
        ~!all(is.na(.x))
      )
    )

  build = str_c(row_subset$celex, "-")

  df <- tibble(
    celex_long = build,
    celex_depth = 1,
    treaty = row$treaty,
    year_from = row$from_year,
    year_until = row$until_year,
    rule = row$EP_role,
    main_rule = row$principal_procedure
  )

  if (ncol(row_subset) == 1){
    return(df)
  }

  for (i in 2:ncol(row_subset)){

    build = str_c(
      build,
      as.character(row_subset[1,i]),
      sep = ""
    )

    df <- bind_rows(df,
                    tibble(celex_long = build,
                           celex_depth = i,
                           treaty = row$treaty,
                           year_from = row$from_year,
                           year_until = row$until_year,
                           rule = row$EP_role,
                           main_rule = row$principal_procedure))

  }

  return(df)

}

out <- list()

for (j in 1:nrow(treaty_arts_standard)){

  out[[j]] <- expand_arts(treaty_arts_standard[j,])

}

treaty_rules <- out |>
  bind_rows() |>
  mutate(celex_long = str_remove(celex_long, "-$")) |>
  distinct()

treaty_rules_long <- treaty_rules |>
  rowwise() |>
  mutate(year = list(seq(year_from, year_until))) |>
  unnest(year) |>
  select(-year_from, -year_until)

# EP: match Treaty LBs to target acts -------------------------------------

proposals_lbs_allmatches <- proposals |>
  separate_longer_delim(lbs_standard, delim = "~~~") |>
  left_join(treaty_rules_long,
            by = c("lbs_standard" = "celex_long", "doc_year" = "year"),
            relationship = "many-to-many") |>
  group_by(id_euprop, lbs_standard) |>
  mutate(match_no = 1:n()) |>
  ungroup()

proposals_rule_prelim <- proposals_lbs_allmatches |>
  arrange(id_euprop, lbs_standard, desc(celex_depth), desc(main_rule)) |>
  group_by(id_euprop, lbs_standard) |>
  slice(1) |>
  ungroup()

empirical_pairs <- proposals_rule_prelim |>
  select(id_euprop, doc_year, date_doc, lbs_standard, rule) |>
  filter(!is.na(rule)) |>
  count(lbs_standard, rule, sort = T) |>
  mutate(n_unique = n_distinct(rule), .by = lbs_standard) |>
  filter(n_unique == 1) |>
  transmute(lbs_standard, empirical_rule = rule)

proposals_rule_prelim <- proposals_rule_prelim |>
  left_join(empirical_pairs) |>
  mutate(rule = coalesce(rule, empirical_rule))

proposals_rule_prelim <- proposals_rule_prelim |>
  mutate(
    rule = case_when(
      lbs_standard %in% c("11992E189B","11997E251","12002E251","12008E294") ~ "codecision",
      lbs_standard %in% c("11957E189C","11992E189C","11997E252","12002E252") ~ "cooperation",
      T ~ rule
    )
  )

proposals_EP_rule <- proposals_rule_prelim |>
  summarize(
    rule_ep = case_when(
      all(rule == "none") ~ "none",
      all(is.na(rule)) ~ "unknown",
      all(rule == "codecision") ~ "codecision",
      all(rule == "cooperation") ~ "cooperation",
      all(rule == "consult") ~ "consult",
      all(rule == "consent") ~ "consent",
      all(rule == "other") ~ "other",
      any(rule == "consent") ~ "consent",
      any(rule == "codecision") ~ "codecision",
      any(rule == "cooperation") ~ "cooperation",
      any(rule == "consult") ~ "consult",
      any(rule == "none") ~ "none",
      T ~ "ambiguous"
    ),
    .by = id_euprop
  )

proposals <- left_join(proposals, proposals_EP_rule)

save(proposals, file = here::here("data/proposals.RData"))
