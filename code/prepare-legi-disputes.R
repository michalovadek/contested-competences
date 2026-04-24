# acts data ---------------------------------------------------------------

load(here::here("data/acts_data_rich.RData"))

# Treaty regime -----------------------------------------------------------

load(file = "data/treaty_panels.RData")

acts_allvars <- acts_data_rich |>
  left_join(treaty_days_panel |> rename(treaty_act = treaty),
            by = c("date_doc"="date")) |>
  left_join(treaty_days_panel |> rename(treaty_proposal = treaty) |> mutate(date = as.Date(date)),
            by = c("date_proposal"="date")) |>
  mutate(treaty_dif = treaty_act != treaty_proposal)

# incentives --------------------------------------------------------------

median_proc_rank <- acts_allvars |>
  filter(!str_detect(procedure, "unknown"),
         procedure != "none-none") |>
  group_by(doc_year) |>
  summarise(across(starts_with("proc_rank_"),
                   ~median(., na.rm = T),
                   .names = "median_{.col}"))

acts_allvars <- acts_allvars |>
  left_join(median_proc_rank) |>
  mutate(
    com_proc_perform = proc_rank_com - median_proc_rank_com,
    ep_proc_perform = proc_rank_ep - median_proc_rank_ep,
    council_proc_perform = proc_rank_council - median_proc_rank_council
  )

# court data for DV -------------------------------------------------------

disputed_acts <- readxl::read_excel("data/manual/court-disputes-coding.xlsx") |>
  filter(choice_of_LB_raised=="1" & legal_basis=="1", applicant != "NPA",
         action_type %in% c("OPIN","ANNUL")) |>
  filter(!str_detect(disputed_act, "\\b[:lower:]{2,}\\b")) |>
  separate_longer_delim(disputed_act, delim = " ") |>
  distinct(disputed_act) |>
  filter(!is.na(disputed_act), disputed_act != "NA", disputed_act != "") |>
  mutate(disputed_act = str_remove(disputed_act, "-.*")) |>
  distinct(disputed_act) |>
  arrange(disputed_act)

disp_acts_manual <- c(
  "31982D0253"
)

dv_from_cases <- unique(append(disp_acts_manual, disputed_acts$disputed_act))

acts_allvars <- acts_allvars |>
  mutate(court_dispute = as.integer(celex %in% dv_from_cases))

# Jupille data ------------------------------------------------------------

jup_vars <- readxl::read_xls(here::here("data/jupille_sample_20010725.xls")) |>
  transmute(
    celex = ifelse(str_detect(ACTCELEX, "^0"),
                   str_c("320", ACTCELEX),
                   str_c("319", ACTCELEX)),
    jup_n_dgs = `NUMDG...7`,
    jup_dispute = LBDISPUT,
    jup_change_proc = PPCHNG
  ) |>
  distinct(celex, .keep_all = T)

acts_allvars <- acts_allvars |>
  left_join(jup_vars)

# JURI DV -----------------------------------------------------------------

juri_acts <- readxl::read_excel("data/manual/juri-files.xlsx") |>
  drop_na()

acts_allvars <- acts_allvars |>
  mutate(juri_opinion = as.integer(celex %in% juri_acts$adopted_act))

# ordinal DV --------------------------------------------------------------

# LB change < proc change < court dispute, corrected with Jupille data
acts_allvars <- acts_allvars |>
  mutate(dispute_ordinal = case_when(
    court_dispute == 1 ~ 3L,
    change_proc == 1 ~ 2L,
    change_lb == 1 ~ 1L,
    T ~ 0L
  )) |>
  mutate(dispute_ordinal = case_when(
    jup_dispute == 1 & court_dispute != 1 & jup_change_proc == 1 ~ 2L,
    jup_dispute == 1 & court_dispute != 1 & jup_change_proc == 0 ~ 1L,
    jup_dispute == 1 & court_dispute != 1 & is.na(jup_change_proc) ~ 1L,
    juri_opinion == 1 & court_dispute != 1 ~ 1L,
    jup_dispute == 0 & court_dispute != 1 ~ 0L,
    T ~ dispute_ordinal
  ))

acts_allvars$dispute_binary <- as.integer(acts_allvars$dispute_ordinal > 0)

# ambiguity ---------------------------------------------------------------

acts_allvars$eurovoc_n <- str_count(acts_allvars$code_directory, "~~~") + 1

# EUPLEX data -------------------------------------------------------------

euplex <- read_csv(here::here("data/euplex.csv")) |>
  select(-1)

euplex_clean <- euplex |>
  select(doc_uri_celex, doc_amending,
         doc_struct_size, doc_articles, doc_avg_depth, doc_word_entropy_l) |>
  filter(!is.na(doc_uri_celex)) |>
  distinct() |>
  rename(celex = doc_uri_celex) |>
  rename_with(.fn = ~str_replace(., "doc_", "euplx_"))

acts_allvars <- acts_allvars |>
  left_join(euplex_clean)

# Commission presidents ---------------------------------------------------

source("code/commission-presidents.R")

acts_allvars <- acts_allvars |>
  left_join(
    com_pres_days,
    by = c("date_doc"="date")
  ) |>
  left_join(
    com_pres_days |> rename_with(.fn = ~str_c("p_", .)) |> mutate(p_date = as.Date(p_date)),
    by = c("date_proposal"="p_date")
  )

# ParlGov + Manifesto -----------------------------------------------------

eu_countries <- c("Austria","Belgium","Bulgaria","Croatia","Cyprus","Czech Republic",
                  "Denmark","Estonia","Finland","France","Germany","Greece","Hungary",
                  "Ireland","Italy","Latvia","Lithuania","Luxembourg","Malta",
                  "Netherlands","Poland","Portugal","Romania","Slovakia","Slovenia",
                  "Spain","Sweden","United Kingdom")

load(file = "data/ms_years_panel.RData")

cabinets <- read_csv("data/view_cabinet.csv") |>
  filter(country_name %in% eu_countries,
         start_date > as.Date("1947-01-01"))
parties <- read_csv("data/view_party.csv") |>
  filter(country_name %in% eu_countries)

cabs_ids <- cabinets |>
  left_join(
    select(parties, party_id, cmp)
  )

# weighted rile by party seat share per government
cabs_rile <- cabs_ids |>
  group_by(country_name, party_id, start_date) |>
  reframe(cabinet_party = unique(cabinet_party),
          seat_share = seats / election_seats_total,
          rile = mean(left_right, na.rm = T)) |>
  group_by(country_name, start_date, cabinet_party) |>
  mutate(
    share_in_gov = seat_share / sum(seat_share)
  ) |>
  summarise(
    rile_w = weighted.mean(rile, w = share_in_gov)
  ) |>
  ungroup() |>
  filter(cabinet_party == 1) |>
  select(-cabinet_party)

parlgov_rile <- tibble(country_name = eu_countries,
       from = as.Date("1947-01-01"),
       to = as.Date("2030-01-01")) |>
  rowwise() |>
  mutate(date = list(seq(from, to, by = "day"))) |>
  unnest(date) |>
  select(-from, -to) |>
  left_join(cabs_rile, by = c("date"="start_date", "country_name")) |>
  group_by(country_name) |>
  fill(rile_w) |>
  ungroup() |>
  filter(date > as.Date("1952-01-01"))

member_info <- ms_date_panel |>
  separate_longer_delim(ms_composition, delim = "~~~") |>
  rename(ms = ms_composition) |>
  mutate(ms = ifelse(ms == "Czechia", "Czech Republic", ms)) |>
  select(-n_ms) |>
  mutate(member = 1L)

eu_parlgov_rile <- parlgov_rile |>
  left_join(member_info, by = c("date", "country_name"="ms")) |>
  filter(!is.na(member)) |>
  group_by(date) |>
  summarise(
    across(.cols = starts_with("rile_"),
           .fns = list(mean = ~mean(., na.rm = T),
                       sd = ~sd(., na.rm = T),
                       min = ~min(., na.rm = T),
                       max = ~max(., na.rm = T)),
           .names = "pg_{.col}_{.fn}")
  ) |>
  mutate(pg_rile_range = pg_rile_w_max - pg_rile_w_min)

# date_doc_150 shifts to a more realistic point of contestation
acts_allvars <- acts_allvars |>
  mutate(date_doc_150 = as.Date(date_doc)-150) |>
  left_join(eu_parlgov_rile, by = c("date_doc_150"="date"))

library(manifestoR)

# Replicators: obtain your own key from https://manifesto-project.wzb.eu/ and
# set MANIFESTO_APIKEY in your .Renviron (gitignored).
mp_setapikey(key = Sys.getenv("MANIFESTO_APIKEY"))

mpds <- mp_maindataset()

mpds |>
  filter(countryname %in% eu_countries) |>
  select(edate, party, partyabbrev, rile, pervote, absseat) |>
  left_join(cabs_ids, by = c("party"="cmp", "edate"="election_date"))

# merged CMP by Wratil ----------------------------------------------------

wratil <- haven::read_dta("data/parties_cmp2019_online.dta")

cmp_wratil <- wratil |>
  transmute(
    country = as.character(as_factor(country)),
    date,
    cabinet_name,
    cmp_eu = gov_eu_cmp_static,
    cmp_lr = gov_lr_cmp_static
  ) |>
  left_join(member_info, by = c("date", "country"="ms")) |>
  filter(!is.na(member)) |>
  group_by(date) |>
  summarise(
    across(.cols = starts_with("cmp_"),
           .fns = list(mean = ~mean(., na.rm = T),
                       sd = ~sd(., na.rm = T),
                       min = ~min(., na.rm = T),
                       max = ~max(., na.rm = T)),
           .names = "{.col}_{.fn}")
  ) |>
  mutate(cmp_eu_range = cmp_eu_max - cmp_eu_min,
         cmp_lr_range = cmp_lr_max - cmp_lr_min)

acts_allvars <- acts_allvars |>
  left_join(cmp_wratil, by = c("date_doc_150"="date"))

save(acts_allvars, file = "data/acts_allvars.RData")
