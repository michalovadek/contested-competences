# basic table ------------------------------------------------------------

com_pres_basic <- tribble(
  ~com_pres_term, ~com_pres, ~com_pres_start, ~com_pres_end, ~com_pres_country, ~com_pres_party, ~com_pres_party_group,
  "Monnet I", "Monnet", "1952-08-10", "1955-06-02", "France", NA, "Centre",
  "Mayer I", "Mayer", "1955-06-03", "1958-01-13", "France", "Radical-Socialist Party", "Centre",
  "Hallstein I", "Hallstein", "1958-01-01", "1962-01-08", "Germany", "Christian Democratic Union", "Right",
  "Hallstein II", "Hallstein", "1962-01-09", "1967-07-05", "Germany", "Christian Democratic Union", "Right",
  "Rey I", "Rey", "1967-07-06", "1970-07-01", "Belgium", "Party for Freedom and Progress", "Centre",
  "Malfatti I", "Malfatti", "1970-07-02", "1972-03-21", "Italy", "Christian Democracy", "Right",
  "Mansholt I", "Mansholt", "1972-03-22", "1973-01-05", "Netherlands", "Labour Party", "Left",
  "Ortoli I", "Ortoli", "1973-01-06", "1977-01-05", "France", "Union of Democrats for the Republic", "Right",
  "Jenkins I", "Jenkins", "1977-01-06", "1981-01-05", "United Kingdom", "Labour Party", "Left",
  "Thorn I", "Thorn", "1981-01-06", "1985-01-05", "Luxembourg", "Democratic Party", "Centre",
  "Delors I", "Delors", "1985-01-06", "1989-01-05", "France", "Socialist Party", "Left",
  "Delors II", "Delors", "1989-01-06", "1993-01-05", "France", "Socialist Party", "Left",
  "Delors III", "Delors", "1993-01-06", "1995-01-22", "France", "Socialist Party", "Left",
  "Santer I", "Santer", "1995-01-23", "1999-03-14", "Luxembourg", "Christian Social People's Party", "Right",
  "Marin I", "Marin", "1999-03-15", "1999-09-15", "Spain", "Socialist Worker's Party", "Left",
  "Prodi I", "Prodi", "1999-09-16", "2004-11-21", "Italy", "Democrats", "Centre",
  "Barroso I", "Barroso", "2004-11-22", "2010-02-09", "Portugal", "Social Democratic Party", "Right",
  "Barroso II", "Barroso", "2010-02-10", "2014-10-31", "Portugal", "Social Democratic Party", "Right",
  "Juncker I", "Juncker", "2014-11-01", "2019-11-30", "Luxembourg", "Christian Social People's Party", "Right",
  "Von der Leyen I", "Von der Leyen", "2019-12-01", "2024-11-30", "Germany", "Christian Democratic Union", "Right"
)

# panel -------------------------------------------------------------------

all_days <- seq.Date(
  as.Date("1952-01-01"),
  Sys.Date(),
  "day"
)

com_pres_days <- tibble(date = all_days) |>
  mutate(date = as.character(date)) |>
  left_join(com_pres_basic, by = c("date"="com_pres_start")) |>
  fill(-com_pres_end) |>
  select(-com_pres_end)

# month-level: if multiple presidents, pick the one with most days in month
com_pres_months <- com_pres_days |>
  mutate(month = str_sub(date, 1, 7)) |>
  group_by(month, com_pres_term) |>
  reframe(
    n_days = n()
  ) |>
  drop_na() |>
  mutate(prop = n_days / 28,
         com_prop_month = ifelse(prop > 1, 1, prop)) |>
  arrange(month, -n_days) |>
  distinct(month, .keep_all = T) |>
  select(month, com_pres_term, com_prop_month)

# year-level: if multiple presidents, pick the one with most days in year
com_pres_years <- com_pres_days |>
  mutate(year = str_sub(date, 1, 4)) |> 
  group_by(year, com_pres_term) |> 
  reframe(
    n_days = n()
  ) |> 
  drop_na() |> 
  mutate(prop = n_days / 365,
         com_prop_year = ifelse(prop > 1, 1, prop)) |> 
  arrange(year, -n_days) |> 
  distinct(year, .keep_all = T) |> 
  select(year, com_pres_term, com_prop_year)
