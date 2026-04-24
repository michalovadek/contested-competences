# globals -----------------------------------------------------------------

source("code/globals.R")

# data --------------------------------------------------------------------

load(file = here::here("data/acts_data_rich.RData"))

# prepare treaty arts data for Council ------------------------------------

treaty_arts_standard <- treaty_arts |>
  filter(str_detect(Council_role, "dec_|0")) |>
  select(celex, treaty, from_year, until_year, article, paragraph, line, point, tire, sentence, EP_role, Council_role, principal_procedure) |>
  mutate(until_year = ifelse(is.na(until_year) & treaty == "Rome", "1993", until_year),
         until_year = ifelse(is.na(until_year) & treaty == "Accession73", "1980", until_year)) |>
  mutate(article = str_c("A", article),
         paragraph = str_c("P", paragraph),
         line = str_c("L", line),
         point = str_c("PT", point, ")", sep = ""),
         tire = str_c("TIRE", tire),
         sentence = str_c("F", sentence)) |>
  mutate(Council_role = case_when(Council_role == "dec_unanimity" ~ "unanimity",
                                  Council_role %in% c("dec_QMV", "dec_majority", "dec_9qualified_votes") ~ "vote",
                                  Council_role == "0" ~ "none",
                                  T ~ "other"),
         EP_role = case_when(EP_role %in% c("codecision1", "codecision2", "OLP") ~ "codecision",
                             EP_role %in% c("cooperation") ~ "cooperation",
                             EP_role %in% c("assent", "consent") ~ "consent",
                             EP_role %in% c("consultation","opinion") ~ "consult",
                             EP_role %in% c("0") | is.na(EP_role) ~ "none",
                             T ~ "none"))

# only keep Council "none" if no other rule present
remove_celex_nones <- treaty_arts_standard |>
  distinct(celex, Council_role) |> 
  group_by(celex) |> 
  mutate(has_not_none = any(Council_role %in% c("vote", "unanimity")) & any(Council_role == "none")) |> 
  ungroup() |> 
  filter(has_not_none == TRUE,
         Council_role == "none")

treaty_arts_standard_council <- treaty_arts_standard |>
  left_join(remove_celex_nones) |>
  filter(is.na(has_not_none)) |>
  select(-has_not_none)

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

acts_data_rich_lbs_allmatches <- acts_data_rich |>
  separate_longer_delim(lbs_standard, delim = "~~~") |>
  left_join(treaty_rules_long,
            by = c("lbs_standard" = "celex_long", "doc_year" = "year"),
            relationship = "many-to-many") |>
  group_by(celex, lbs_standard) |>
  mutate(match_no = 1:n()) |>
  ungroup()

# keep top result after ordering by depth, then main_rule
acts_rule_prelim <- acts_data_rich_lbs_allmatches |>
  arrange(celex, lbs_standard, desc(celex_depth), desc(main_rule)) |>
  group_by(celex, lbs_standard) |>
  slice(1) |>
  ungroup()

# if an LB is exclusively associated with a rule, use that for NAs
empirical_pairs <- acts_rule_prelim |>
  select(celex, doc_year, date_doc, lbs_standard, rule, authors) |>
  filter(!is.na(rule)) |>
  count(lbs_standard, rule, sort = T) |>
  mutate(n_unique = n_distinct(rule), .by = lbs_standard) |>
  filter(n_unique == 1) |>
  transmute(lbs_standard, empirical_rule = rule)

acts_rule_prelim <- acts_rule_prelim |>
  left_join(empirical_pairs) |>
  mutate(rule = coalesce(rule, empirical_rule))

acts_rule_prelim <- acts_rule_prelim |>
  mutate(
    rule = case_when(
      lbs_standard %in% c("11957E100A","11992E100A") ~ "vote",
      lbs_standard %in% c("11957E189C","11992E189C","12008E294") ~ "vote",
      lbs_standard %in% c("11957E043", "11992E043") & doc_year > 1966 ~ "vote",
      T ~ rule
    )
  )

acts_Council_rule <- acts_rule_prelim |>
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
    .by = celex
  )

acts_data_rich <- left_join(acts_data_rich, acts_Council_rule)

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

acts_data_rich_lbs_allmatches <- acts_data_rich |>
  separate_longer_delim(lbs_standard, delim = "~~~") |>
  left_join(treaty_rules_long,
            by = c("lbs_standard" = "celex_long", "doc_year" = "year"),
            relationship = "many-to-many") |>
  group_by(celex, lbs_standard) |>
  mutate(match_no = 1:n()) |>
  ungroup()

acts_rule_prelim <- acts_data_rich_lbs_allmatches |>
  arrange(celex, lbs_standard, desc(celex_depth), desc(main_rule)) |>
  group_by(celex, lbs_standard) |>
  slice(1) |>
  ungroup()

empirical_pairs <- acts_rule_prelim |>
  select(celex, doc_year, date_doc, lbs_standard, rule, authors) |>
  filter(!is.na(rule)) |>
  count(lbs_standard, rule, sort = T) |>
  mutate(n_unique = n_distinct(rule), .by = lbs_standard) |>
  filter(n_unique == 1) |>
  transmute(lbs_standard, empirical_rule = rule)

acts_rule_prelim <- acts_rule_prelim |>
  left_join(empirical_pairs) |>
  mutate(rule = coalesce(rule, empirical_rule))

acts_rule_prelim <- acts_rule_prelim |>
  mutate(
    rule = case_when(
      lbs_standard %in% c("11992E189B","11997E251","12002E251","12008E294") ~ "codecision",
      lbs_standard %in% c("11957E189C","11992E189C","11997E252","12002E252") ~ "cooperation",
      T ~ rule
    )
  )

acts_EP_rule <- acts_rule_prelim |>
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
    .by = celex
  )

acts_data_rich <- left_join(acts_data_rich, acts_EP_rule)

save(acts_data_rich, file = here::here("data/acts_data_rich.RData"))
