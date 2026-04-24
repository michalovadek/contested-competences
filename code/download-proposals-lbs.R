# packages ----------------------------------------------------------------

library(eurlex)
library(tidyverse)

# download ----------------------------------------------------------------

proposal_lbs_raw <- elx_make_query("any", sector = 5, include_lbs = TRUE) |>
  elx_run_query()

missing_proposal_lbs <- proposal_lbs_raw |>
  filter(is.na(lbs)) |>
  distinct(celex) |>
  filter(str_detect(celex, "[D|P]C"))

# clean up ----------------------------------------------------------------

# require celex, drop corrigenda, keep sector 5 and Treaty LBs only
proposal_lbs_raw <- proposal_lbs_raw |>
  mutate(across(.cols = everything(),
                .fns = str_squish)) |>
  filter(!is.na(celex), celex != "", !is.na(lbcelex),
         !str_detect(celex, "R\\([:digit:]{2}\\)$"),
         str_detect(celex, "^5[:digit:]{4}"),
         str_detect(lbcelex, "^1"))

proposal_lbs_raw <- proposal_lbs_raw |>
  mutate(lbsuffix = str_remove_all(lbsuffix, "^[:punct:]|-"),
         lbsuffix = ifelse(str_detect(lbsuffix, "^[:digit:]"), str_c("A",lbsuffix), lbsuffix))

proposal_lbs_raw <- proposal_lbs_raw |>
  mutate(lbsuffix = str_remove_all(lbsuffix, "(?<=[:alpha:])0+(?=[:digit:]+)"))

proposal_lbs_raw <- proposal_lbs_raw |>
  mutate(lbsuffix = case_when(lbsuffix == "A6P1b" ~ "A6P1B",
                              lbsuffix == "A103nonies" ~ "A103h",
                              T ~ lbsuffix))

proposal_lbs <- proposal_lbs_raw |>
  mutate(lb = ifelse(is.na(lbsuffix),
                     lbcelex,
                     str_c(lbcelex,lbsuffix,sep = "-"))) |>
  distinct(celex,lb) |>
  group_by(celex) |>
  summarise(lbs = paste(sort(unique(lb)), collapse = "~~~")) |>
  ungroup() |>
  rename(proposal = celex)

proposal_lbs <- bind_rows(proposal_lbs, missing_proposal_lbs |> rename(proposal = celex)) |>
  distinct(proposal, lbs)

save(proposal_lbs, file = here::here("data/proposal_lbs.RData"))
