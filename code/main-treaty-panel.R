# Treaty panel ------------------------------------------------------------

treaties <- dplyr::tribble(
  ~year, ~treaty, ~date_force,
  1952L, "Paris", "1952-07-23",
  1958L, "Rome", "1958-01-01",
  1987L, "SEA", "1987-07-01",
  1994L, "Maastricht", "1993-11-01",
  1999L, "Amsterdam", "1999-05-01",
  2003L, "Nice", "2003-02-01",
  2010L, "Lisbon", "2009-12-01"
)

treaty_years_panel <- dplyr::tibble(year = 1952:(now_year+5)) |>
  dplyr::left_join(treaties |> select(-date_force)) |>
  tidyr::fill(treaty)

treaty_days_panel <- dplyr::tibble(date = as.character(seq.Date(from = as.Date("1952-01-01"),
                                                                to = as.Date(paste(now_year+5, "-01-01", sep = "")),
                                                                by = "day"))) |>
  dplyr::left_join(treaties |> select(-year), by = c("date"="date_force")) |>
  tidyr::fill(treaty) |>
  tidyr::drop_na()

save(treaty_years_panel, treaty_days_panel, file = "data/treaty_panels.RData")
