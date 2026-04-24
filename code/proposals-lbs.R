# manual proposal lbs -----------------------------------------------------

missing_manual <- readxl::read_excel(here::here("data/manual/manual-proposals-treaty-lbs.xlsx"))

# drop identical docs, corrigenda and modifications that do not alter the LB
proposals_lbs_missing <- missing_manual |>
  filter(is.na(identical), is.na(corrigendum), is.na(modification)) |>
  select(celex, no_proposal, format, language, title, having_regard, lbcelex, lbart, lbsuffix) |>
  fill(celex, no_proposal, format, language, title, having_regard) |>
  mutate(id_proposal = str_c(celex, "~", str_pad(no_proposal, 2, pad = "0")),
         .before = 1) |>
  mutate(lb = str_c(lbcelex, str_pad(lbart, 3, pad = "0")),
         lb = ifelse(!is.na(lbsuffix), str_c(lb, "-", lbsuffix), lb)) |>
  mutate(lb = str_remove(lb, "000"),
         lb = str_remove(lb, "^0.*")) |>
  mutate(across(where(is.character), ~na_if(., ""))) |>
  group_by(id_proposal) |>
  reframe(format = unique(format),
          language = unique(language),
          title = unique(title),
          lbs = str_c(unique(lb), collapse = "~~~")) |>
  ungroup()

not_proposals <- readxl::read_excel(here::here("data/manual/missing-proposals-treaty-lbs.xlsx")) |>
  filter(!is.na(celex)) |>
  filter(!celex %in% missing_manual$celex) |>
  distinct(celex)

# data --------------------------------------------------------------------

load(here::here("data/proposal_lbs.RData"))
load(here::here("data/text/title/celex_titles.RData"))
load(file = here::here("data/proposal_date.RData"))

# combine manual and downloaded -------------------------------------------

proposal_lbs <- proposal_lbs |>
  filter(!proposal %in% missing_manual$celex) |>
  filter(!proposal %in% not_proposals$celex) |>
  left_join(celex_titles, by = c("proposal"="celex")) |>
  mutate(proposal = str_c(proposal, "~01")) |>
  rename(id_proposal = proposal) |>
  filter(!id_proposal %in% proposals_lbs_missing$id_proposal,
         !is.na(title))

proposal_lbs <- bind_rows(proposals_lbs_missing |> select(-format), proposal_lbs) |>
  arrange(id_proposal)

proposal_lbs <- proposal_lbs |>
  mutate(title = str_squish(title)) |>
  mutate(title = str_remove_all(title, "#")) |>
  mutate(title = str_squish(title)) |>
  mutate(title = str_remove(title, "\\.$")) |>
  mutate(title = str_remove_all(title, "\\([P|p]r[ée]sent[ée]e?s? par la Commission au Conseil\\)|\\([Pp]roposition de la Commission au Conseil\\)|\\(note d'information de la Commission au Conseil\\)|\\(([Ss]ubmitted|[Pp]resented|[Pp]roposed) to the Council by the Commission\\)|\\(([Ss]ubmitted|[Pp]resented|[Pp]roposed) by the Commission pursuant to Article 250.{0,6}\\)|\\(([Ss]ubmitted|[Pp]resented|[Pp]roposed) by the Commission to the Council\\)|\\(([Ss]ubmitted|[Pp]resented|[Pp]roposed) by the Commission to the Council\\)|\\(Proposition de décision de la Commission au Conseil\\)")) |>
  mutate(title = str_squish(title),
         title_working = str_to_lower(title))

# clean up ----------------------------------------------------------------

proposal_lbs <- proposal_lbs |>
  filter(!str_detect(title_working, "corrigend"))

proposal_lbs <- proposal_lbs |>
  filter(!str_detect(title_working, "commission opinion|avis [d|l]e la commission|avis motiv|opinion of the commission"))

proposal_lbs <- proposal_lbs |>
  filter(!str_detect(title_working, "(?<!security )council resolution|^draft for a resolution|^resolution of the council|^draft resolution|resolution d[e|u] conseil|proposal for a resolution of the council|draft resolution of the council|(projet|proposition) de resolution"))

proposal_lbs <- proposal_lbs |>
  filter(!str_detect(title_working, "^modification|(amended|modified) (proposal|draft|recommendation)|(proposition|projet|recommandation) modif")) |>
  filter(!str_detect(lbs, "119(57|92)E149|1[:digit:]{4}E250-P2|120[:digit:]{2}E293-P2|120[:digit:]{2}E294-P6|1(2002|1997|2006)E251-P2L2") | is.na(lbs))

# drop proposals with no identifiable Treaty LB
proposal_lbs <- proposal_lbs |>
  filter(!is.na(lbs))

# standardize lbs ---------------------------------------------------------

proposal_lbs_rows <- proposal_lbs |>
  separate_rows(lbs, sep = "~~~") |>
  standardize_lb(before = 5)

proposal_lbs_rows <- proposal_lbs_rows |>
  rowwise() |>
  mutate(lbs_standard = correct_para(lbs_standard)) |>
  ungroup() |>
  mutate(lbs_standard = str_replace(lbs_standard, "(?<=-.{2,10})FR(?=[:digit:])", "F"))

proposal_lbs_rows <- proposal_lbs_rows |>
  mutate(lbs_standard = case_when(
    str_detect(lbs_standard, "E300-P2F1") ~ str_replace(lbs_standard, "P2F1", "P2L1F1"),
    T ~ lbs_standard
  ))

proposal_lbs_rows <- proposal_lbs_rows |>
  mutate(lbs_nosuffix = str_remove(lbs_standard, "-.*"), .before = 4) |>
  left_join(equi_table |> drop_na() |> distinct(Lisbon, celex),
            by = c("lbs_nosuffix"="celex")) |>
  relocate(lbs_lisbon = Lisbon, .after = lbs_nosuffix) |>
  mutate(lbs_lisbon = ifelse(is.na(lbs_lisbon) & str_detect(lbs_nosuffix, "^12008[E|M]"), lbs_nosuffix, lbs_lisbon))

lbs_only <- proposal_lbs_rows |>
  group_by(id_proposal) |>
  reframe(lbs = paste(sort(unique(lbs)), collapse = "~~~"),
          lbs_standard = paste(sort(unique(lbs_standard)), collapse = "~~~"),
          lbs_nosuffix = paste(sort(unique(lbs_nosuffix)), collapse = "~~~"),
          lbs_lisbon = paste(sort(unique(lbs_lisbon)), collapse = "~~~")) |>
  ungroup() |>
  mutate(across(where(is.character), ~na_if(., "")))

proposal_lbs <- proposal_lbs |>
  select(-lbs) |>
  left_join(lbs_only) |>
  arrange(id_proposal, lbs)

proposal_lbs <- proposal_lbs |>
  mutate(year = as.integer(str_sub(id_proposal, 2, 5)),
         language = ifelse(is.na(language), 0L, 1L),
         .before = 2) |>
  rename(manual = language) |>
  select(-title_working)

# earliest date if several; assumes celex date applies to all proposals in doc
proposal_lbs <- proposal_lbs |>
  mutate(id_celex = str_remove(id_proposal, "~.*"), .after = "id_proposal") |>
  left_join(proposal_date, by = c("id_celex" = "proposal")) |>
  relocate(proposal_date, .after = "year") |>
  rename(date_doc = proposal_date)

# merge with euprops ------------------------------------------------------

# approximate COM()-style id (may be SEC instead)
proposal_lbs_tomatch <- proposal_lbs |>
  mutate(id_euprop = str_c("COM(", year, ")", str_sub(id_proposal,8,11)),
         date_doc = as.Date(date_doc)) |>
  filter(str_detect(id_proposal, "~01$"))

proposals <- euprops_clean |>
  rename(title_euprop = title) |>
  left_join(proposal_lbs_tomatch) |>
  distinct(id_euprop, .keep_all = TRUE) |>
  mutate(title = coalesce(title, title_euprop)) |>
  select(-title_euprop) |>
  relocate(title, .before = celex_adopted) |>
  select(-id_proposal, -id_celex, -year, -manual) |>
  mutate(doc_year = as.integer(str_sub(date_doc, 1, 4)), .before = date_doc) |>
  arrange(date_doc, type)

# amending var from titles ------------------------------------------------

proposals <-  proposals |>
  mutate(lower = str_squish(str_to_lower(title))) |>
  mutate(amending = as.integer(str_detect(lower, "amending|modifiant|repealing|abrogeant|\\(recast|\\(refonte"))) |>
  select(-lower)

proposals <- proposals |>
  filter(doc_year < 2025)

save(proposals, file = here::here("data/proposals.RData"))
