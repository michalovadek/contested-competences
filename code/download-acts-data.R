# packages ----------------------------------------------------------------

library(eurlex)

# download basic info on acts ---------------------------------------------

acts_data_3 <- elx_make_query("any", sector = 3,
                              include_sector = TRUE,
                              include_directory = TRUE,
                              include_date = TRUE,
                              include_date_force = TRUE,
                              include_date_endvalid = TRUE,
                              include_author = TRUE) |>
  elx_run_query()

acts_data_4 <- elx_make_query("any", sector = 4,
                              include_sector = TRUE,
                              include_directory = TRUE,
                              include_date = TRUE,
                              include_date_force = TRUE,
                              include_date_endvalid = TRUE,
                              include_author = TRUE) |>
  elx_run_query()

acts_data_raw <- bind_rows(acts_data_3, acts_data_4)

# clean up basic data -----------------------------------------------------

# require celex number, drop corrigenda
acts_data_raw <- acts_data_raw |>
  mutate(across(.cols = everything(),
                .fns = str_squish)) |>
  filter(!is.na(celex), celex != "",
         !str_detect(celex, "R\\([:digit:]{2}\\)$"))

acts_data_raw <- acts_data_raw |>
  mutate(across(.cols = c(date, dateforce, dateendvalid),
                .fns = ~ ifelse(between(as.Date(.), as.Date("1952-01-01"), as.Date(Sys.Date()+700)),
                                .,
                                NA)))

# one row per celex
acts_data <- acts_data_raw |>
  group_by(celex) |> 
  reframe(
    code_sector = unique(sector),
    code_directory = paste(unique(directory)[!is.na(unique(directory))], collapse = "~~~"),
    authors = paste(unique(author)[!is.na(unique(author))], collapse = "~~~"),
  ) |> 
  ungroup() |> 
  distinct(celex, code_sector, code_directory, authors) |> 
  mutate(across(.cols = c(code_directory, authors), .fns = ~ifelse(. == "~~~",
                                                                   NA,
                                                                   .)))

date_doc <- acts_data_raw |>
  distinct(celex, date) |> 
  group_by(celex) |> 
  reframe(date_doc = date[which.min(as.Date(date))]) |> 
  ungroup()

date_force <- acts_data_raw |> 
  distinct(celex, dateforce) |> 
  group_by(celex) |> 
  reframe(date_force = dateforce[which.min(as.Date(dateforce))]) |> 
  ungroup()

date_endval <- acts_data_raw |> 
  distinct(celex, dateendvalid) |> 
  group_by(celex) |> 
  reframe(date_endval = dateendvalid[which.max(as.Date(dateendvalid))]) |> 
  ungroup()

acts_data <- acts_data |>
  left_join(date_doc) |>
  left_join(date_force) |>
  left_join(date_endval)

# download lbs and proposals ----------------------------------------------

lbs_3 <- elx_make_query("any", sector = 3,
                        include_lbs = TRUE) |>
  elx_run_query()

proposals_3 <- elx_make_query("any", sector = 3,
                              include_proposal = TRUE) |>
  elx_run_query()

lbs_4 <- elx_make_query("any", sector = 4,
                        include_lbs = TRUE) |>
  elx_run_query()

proposals_4 <- elx_make_query("any", sector = 4,
                              include_proposal = TRUE) |>
  elx_run_query()

lbs_raw <- bind_rows(lbs_3, lbs_4)
proposals_raw <- bind_rows(proposals_3, proposals_4)

# clean up legal basis ----------------------------------------------------

lbs_raw <- lbs_raw |>
  select(-work,-lbs) |>
  mutate(across(.cols = everything(),
                .fns = str_squish)) |>
  filter(!is.na(celex), !is.na(lbcelex), celex != "", lbcelex != "") |>
  mutate(lbsuffix = str_remove_all(lbsuffix, "^[:punct:]|-"),
         lbsuffix = ifelse(str_detect(lbsuffix, "^[:digit:]"), str_c("A",lbsuffix), lbsuffix))

lbs_raw <- lbs_raw |>
  mutate(lbsuffix = str_remove_all(lbsuffix, "(?<=[:alpha:])0+(?=[:digit:]+)"))

lbs_raw <- lbs_raw |>
  mutate(lbsuffix = case_when(lbsuffix == "A6P1b" ~ "A6P1B",
                              lbsuffix == "A103nonies" ~ "A103h",
                              T ~ lbsuffix))

lbs <- lbs_raw |>
  mutate(lb = ifelse(is.na(lbsuffix),
                     lbcelex,
                     str_c(lbcelex,lbsuffix,sep = "-"))) |>
  distinct(celex,lb) |>
  group_by(celex) |>
  reframe(lbs = paste(sort(lb), collapse = "~~~")) |>
  ungroup()

acts_data <- acts_data |>
  left_join(lbs)

# clean up proposals ------------------------------------------------------

proposals_raw <- proposals_raw |>
  mutate(across(.cols = everything(),
                .fns = str_squish)) |>
  filter(!is.na(celex), !is.na(proposal), celex != "", proposal != "",
         str_detect(proposal, "^5[:digit:]{4}"))

# earliest proposal date per celex
proposal_date <- elx_make_query("any", sector = 5,
                                include_date = TRUE) |>
  elx_run_query() |>
  mutate(across(.cols = everything(),
                .fns = str_squish)) |>
  distinct(celex, date) |>
  filter(!is.na(celex), !is.na(date), celex != "", date != "") |>
  mutate(across(.cols = c(date),
                .fns = ~ ifelse(between(as.Date(.), as.Date("1952-01-01"), as.Date("2030-01-01")),
                                .,
                                NA))) |>
  filter(!is.na(date)) |>
  group_by(celex) |>
  reframe(proposal_date = date[which.min(as.Date(date))]) |>
  ungroup() |>
  rename(proposal = celex)

save(proposal_date, file = here::here("data/proposal_date.RData"))

proposals_raw <- proposals_raw |>
  left_join(proposal_date)

proposals <- proposals_raw |>
  group_by(celex) |>
  reframe(proposals = paste(proposal, collapse = "~~~"),
            date_proposal = proposal_date[which.min(as.Date(proposal_date))])

acts_data <- acts_data |>
  left_join(proposals)

# drop proposal dates later than act date
acts_data <- acts_data |>
  mutate(date_proposal = ifelse(as.Date(date_doc) < as.Date(date_proposal),
                                NA,
                                date_proposal))

# minor fixes -------------------------------------------------------------

acts_data <- acts_data |>
  mutate(across(everything(), ~na_if(., ""))) |>
  mutate(across(everything(), ~na_if(., " ")))

acts_data <- acts_data |>
  filter(!celex %in% c("31968R5759"))

save(acts_data, file = here::here("data/acts_data.RData"))
