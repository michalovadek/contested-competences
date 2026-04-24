# data --------------------------------------------------------------------

euprops_raw <- haven::read_dta("data/EUPROPS_v1_0.dta") |>
  mutate(across(where(is.character), str_squish)) |>
  mutate(across(where(is.character), ~na_if(., ""))) |>
  mutate(across(where(is.character), ~na_if(., "NA")))

# fake CELEX codes for unknown adopts -------------------------------------

missing_acts <- readxl::read_excel("data/manual/missing-acts-data.xlsx") |>
  filter(str_detect(celex, "0000.*\\(")) |>
  transmute(EUPROPID = proposals, celex)

euprops_raw <- euprops_raw |>
  left_join(missing_acts) |>
  mutate(adoptedlaws = coalesce(adoptedlaws, celex)) |>
  select(-celex)

# proposal-level manual LB corrections ------------------------------------

euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0515"] <- "11957E043"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1976)0164"] <- "11957E043"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0521"] <- "11957E043"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0339"] <- "11957E100"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0558-01"] <- "11957E100"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1976)0514"] <- "11957E100"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0558-02"] <- "11957E100"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0558-03"] <- "11957E100"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1973)1726-01"] <- "11957E113"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1973)1726-02"] <- "11957E113"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1973)0142-04"] <- "11957E238;11972B108"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0695"] <- "11957E113"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1974)0860-01"] <- "11965F024"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1973)0455"] <- "11957E113;21972A0722(05)-N6A2P2"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0247"] <- "11957A050"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0608"] <- "11972B/ACT-ANNEX7CHAPTER6P3cL2"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(1975)0695"] <- "11957E113;11957E235"
euprops_raw$legalbase[euprops_raw$EUPROPID=="COM(2014)0586"] <- "12012E0207-P2;12012E0294"

euprops_raw$adopted[euprops_raw$EUPROPID=="COM(1975)0545"] <- "1976-10-21"

# LB-level correction -----------------------------------------------------

euprops_raw_lbs <- euprops_raw |>
  separate_longer_delim(legalbase, delim = ";") |>
  mutate(across(where(is.character), str_squish)) |>
  mutate(across(where(is.character), ~na_if(., ""))) |>
  mutate(across(where(is.character), ~na_if(., "NA")))

euprops_raw_lbs <- euprops_raw_lbs |>
  rowwise() |>
  mutate(legalbase = correct_para(legalbase)) |>
  ungroup()

# normalize inconsistent 11972B coding
euprops_raw_lbs <- euprops_raw_lbs |>
  mutate(legalbase = str_remove(legalbase, "(?<=11972B)/(TXT|ACT)")) |>
  mutate(legalbase = case_when(
    !str_detect(legalbase, "ANNEX|PRO") & str_detect(legalbase, "11972B-A[:digit:]") ~ str_remove(legalbase, "-A"),
    T ~ legalbase
  )) |>
  mutate(legalbase = case_when(
    !str_detect(legalbase, "ANNEX|PRO") & str_detect(legalbase, "11972B[:digit:]") & !str_detect(legalbase, "-") ~ str_replace(legalbase, "(?=[P|L])", "-"),
    T ~ legalbase
  )) |>
  mutate(legalbase = case_when(
    str_detect(legalbase, "(?<=11972B)[:digit:]{3}") ~ legalbase,
    str_detect(legalbase, "(?<=11972B)[:digit:]{2}") ~ str_replace(legalbase, "(?<=11972B)", "0"),
    str_detect(legalbase, "(?<=11972B)[:digit:]{1}") ~ str_replace(legalbase, "(?<=11972B)", "00"),
    T ~ legalbase
  )) |>
  mutate(legalbase = str_replace(legalbase, "ANNEXPROTOCOL|AnnexProt|AnnexProtocol", "ANNEXPROT"))

euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11951K078-SEPTIMO"] <- "11951K078-P7"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11951K078QUINTO"] <- "11951K078-P5"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11957E092-P3D"] <- "11957E092-P3PTD)"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11957E054-P3G"] <- "11957E054-P3PTG)"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11972B-115P3"] <- "11972B115-P3"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11972B-119P3"] <- "11972B119-P3"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11972TXT-A33P2"] <- "11972B033-L2"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11972TXT-A62P1"] <- "11972B062-P1"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11972B-ANNEX-A33P2"] <- "11972B033-L2"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11972B-ANNEXA55P6"] <- "11972B055-P6"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11972B-ANNEXA62P1"] <- "11972B062-P1"
euprops_raw_lbs$legalbase[euprops_raw_lbs$legalbase == "11972B-PROTOCOL17P5"] <- "11972B/PRO/17-P5"

euprops_raw_lbs <- euprops_raw_lbs |>
  rowwise() |>
  mutate(legalbase = correct_para(legalbase)) |>
  ungroup()

# collapse, rename, standardize -------------------------------------------

euprops_raw_lbs <- euprops_raw_lbs |>
  mutate(legalbase = ifelse(nchar(legalbase) < 6, NA_character_, legalbase)) |>
  mutate(legalbase = ifelse(!str_detect(legalbase, "^[1234][12]"), NA_character_, legalbase))

euprops_standard_lbs <- euprops_raw_lbs |>
  rename(lbs = legalbase) |>
  standardize_lb(before = 3) |>
  rowwise() |>
  mutate(lbs_standard = correct_para(lbs_standard)) |>
  ungroup() |>
  mutate(lbs_standard = str_replace(lbs_standard, "(?<=-.{2,10})FR(?=[:digit:])", "F"))

euprops_standard_lbs <- euprops_standard_lbs |>
  mutate(lbs_standard = case_when(
    str_detect(lbs_standard, "E300-P2F1") ~ str_replace(lbs_standard, "P2F1", "P2L1F1"),
    T ~ lbs_standard
  ))

euprops_standard_lbs <- euprops_standard_lbs |>
  mutate(lbs_nosuffix = str_remove(lbs_standard, "-.*"), .before = 4) |>
  left_join(equi_table |> drop_na() |> distinct(Lisbon, celex),
            by = c("lbs_nosuffix"="celex")) |>
  relocate(lbs_lisbon = Lisbon, .after = lbs_nosuffix) |>
  mutate(lbs_lisbon = ifelse(is.na(lbs_lisbon) & str_detect(lbs_nosuffix, "^12008[E|M]"), lbs_nosuffix, lbs_lisbon))

euprops_lbs_collapsed <- euprops_standard_lbs |>
  group_by(EUPROPID) |>
  reframe(lbs = paste(sort(unique(lbs)), collapse = "~~~"),
          lbs_standard = paste(sort(unique(lbs_standard)), collapse = "~~~"),
          lbs_nosuffix = paste(sort(unique(lbs_nosuffix)), collapse = "~~~"),
          lbs_lisbon = paste(sort(unique(lbs_lisbon)), collapse = "~~~")) |>
  ungroup() |>
  mutate(across(where(is.character), ~na_if(., ""))) |>
  rename(id_euprop = EUPROPID)

euprops_clean <- euprops_raw |>
  transmute(id_euprop = EUPROPID,
            type,
            date_doc = proposed,
            title,
            celex_adopted = adoptedlaws,
            date_adopted = adopted,
            withdrawn) |>
  left_join(euprops_lbs_collapsed)

save(euprops_clean, file = "data/euprops_clean.RData")
