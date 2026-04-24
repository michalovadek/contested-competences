# packages ----------------------------------------------------------------

library(tidyverse)

# equivalence table -------------------------------------------------------

equi_table <- readxl::read_xlsx(here::here("data/manual/treaties-equivalence-table.xlsx")) |>
  select(Lisbon, Nice, Amsterdam, Maastricht, SEA, Rome) |>
  pivot_longer(cols = -Lisbon, names_to = "Treaty", values_to = "celex")

# drop duplicate provision mappings
equi_table <- equi_table |>
  mutate(celex = case_when(Lisbon == "12008M016" ~ NA_character_,
                           Lisbon == "12008E290" & Treaty %in% c("Rome") ~ NA_character_,
                           Lisbon == "12008E286" & Treaty %in% c("SEA") ~ NA_character_,
                           Lisbon == "12008M052" ~ NA_character_,
                           T ~ celex))
