# data --------------------------------------------------------------------

load(here::here("data/acts_data.RData"))

# add variables -----------------------------------------------------------

acts_data_rich <- acts_data |>
  mutate(doc_year = case_when(!is.na(date_doc) ~ as.integer(str_sub(date_doc, 1, 4)),
                              T ~ as.integer(str_sub(celex, 2, 5))),
         doc_type = case_when(str_sub(celex, 6, 6) %in% c("R") ~ "Regulation",
                              str_sub(celex, 6, 6) %in% c("H","K") ~ "Recommendation",
                              str_sub(celex, 6, 6) %in% c("D","S") ~ "Decision",
                              str_sub(celex, 6, 6) %in% c("L") ~ "Directive",
                              T ~ "Other"))

# delegated acts ----------------------------------------------------------

acts_treaty <- acts_data_rich |>
  separate_rows(lbs, sep = "~~~") |>
  filter(str_detect(lbs, "^1")) |>
  distinct(celex)

acts_data_rich <- acts_data_rich |>
  mutate(delegated = ifelse(celex %in% acts_treaty$celex, "primary", "delegated"))

# merge in missing data from manual ---------------------------------------

manual <- readxl::read_excel(here::here("data/manual/missing-acts-data.xlsx")) |>
  select(-title)

manual <- manual |>
  mutate(doc_year = as.integer(str_extract(celex, "[12][90][:digit:]{2}")))

coalesce_join <- function(x, y,
                          by = NULL, suffix = c(".x", ".y"),
                          join = dplyr::full_join, ...) {

  joined <- join(x, y, by = by, suffix = suffix, ...)

  cols <- union(names(x), names(y))

  to_coalesce <- names(joined)[!names(joined) %in% cols]
  suffix_used <- suffix[ifelse(endsWith(to_coalesce, suffix[1]), 1, 2)]

  to_coalesce <- unique(substr(
    to_coalesce,
    1,
    nchar(to_coalesce) - nchar(suffix_used)
  ))

  coalesced <- purrr::map_dfc(to_coalesce, ~dplyr::coalesce(
    joined[[paste0(.x, suffix[1])]],
    joined[[paste0(.x, suffix[2])]]
  ))

  names(coalesced) <- to_coalesce

  dplyr::bind_cols(joined, coalesced)[cols]

}

# manual takes precedence over the rest
acts_data_rich <- manual |>
  coalesce_join(acts_data_rich, by = "celex")

# limit dataset to primary acts -------------------------------------------

acts_data_rich <- filter(acts_data_rich, doc_type != "Other")

acts_data_rich <- filter(acts_data_rich,
                         str_detect(authors, "High Authority|European Commission|Council of the European Union|European Parliament|European Council"))

prop_delegated <- acts_data_rich |>
  group_by(doc_year, delegated) |>
  count() |>
  ungroup() |>
  pivot_wider(names_from = delegated, values_from = n, values_fill = 0L) |>
  transmute(year = doc_year,
            n_primary = primary,
            n_delegated = delegated,
            prop_delegated = delegated/(primary+delegated))

save(prop_delegated, file = "data/prop_delegated.RData")

acts_data_rich <- filter(acts_data_rich, delegated == "primary")

acts_data_rich <- acts_data_rich |>
  filter(doc_year < 2025)

save(acts_data_rich, file = here::here("data/acts_data_rich.RData"))
