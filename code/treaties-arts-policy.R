# data --------------------------------------------------------------------

rawdat <- readxl::read_excel(here::here("data/manual/treaties-arts.xlsx")) |>
  filter(treaty %in% c("Amsterdam", "ECSC", "Euratom", "Lisbon",
                       "Maastricht", "Merger", "Nice", "Rome", "SEA"))

policy_areas <- readxl::read_excel(here::here("data/manual/treaties-arts-policy-coding.xlsx"))

articles_areas <- rawdat |>
  mutate(across(where(is.character), ~na_if(., "NA"))) |>
  distinct(celex, treaty, part, title, chapter, section) |>
  left_join(policy_areas)

save(articles_areas, file = here::here("data/articles_areas.RData"))
