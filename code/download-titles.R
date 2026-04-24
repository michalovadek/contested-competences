# data --------------------------------------------------------------------

load(here::here("data/text/title/celex_titles.RData"))
load(here::here("data/acts_data_rich.RData"))
load(here::here("data/proposal_lbs.RData"))

proposals <- proposal_lbs |>
  filter(str_detect(proposal, "[D|P]C"))

folder_title <- paste(here::here(), "/data/text/title", sep = "")

celexs <- sort(
  unique(
    c(acts_data_rich$celex[!is.na(acts_data_rich$celex)],
      unlist(stringr::str_split(acts_data_rich$proposals[!is.na(acts_data_rich$proposals)],"~~~")),
      proposals$proposal
    )
  )
)

celex_files <- tibble::tibble(celex = celexs,
                              url = str_c("http://publications.europa.eu/resource/celex/", celex)) |>
  arrange(dplyr::desc(celex))

downloaded_titles <- celex_titles |>
  drop_na() |>
  select(celex)

celex_files <- celex_files |>
  filter(!celex %in% downloaded_titles$celex)

celex_files <- celex_files |>
  filter(str_detect(celex, "^[1-9][12][09][:digit:]{2}[:upper:]+[:digit:]+")) |>
  filter(!str_detect(celex, "(SEC|JC|COM|COUNCIL)\\("))

# get titles --------------------------------------------------------------

# NAs expected where language is not EN, FR, DE
elx_fetch_title <- possibly(
  .f = function(url){
    out <- elx_fetch_data(url, type = "title")
    return(out)
  },
  otherwise = NA_character_
)

celex_files$title <- map_chr(celex_files$url, elx_fetch_title)

celex_files <- celex_files |>
  select(celex, title)

# NAs dropped here are retried on next run
celex_titles <- celex_titles |>
  drop_na() |>
  bind_rows(celex_files) |>
  drop_na()

save(celex_titles, file = here::here("data/text/title/celex_titles.RData"))

# create amending variable ------------------------------------------------

# amending covers repeals and recasts
celex_amending <- celex_titles |>
  mutate(lower = str_squish(str_to_lower(title))) |>
  mutate(amending = as.integer(str_detect(lower, "amending|modifiant|repealing|abrogeant|\\(recast|\\(refonte"))) |>
  select(celex, amending)

load(here::here("data/acts_data_rich.RData"))

acts_data_rich <- acts_data_rich |>
  left_join(celex_amending)

save(acts_data_rich, file = here::here("data/acts_data_rich.RData"))
