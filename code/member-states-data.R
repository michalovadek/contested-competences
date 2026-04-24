# yearly panel ------------------------------------------------------------

enlargements <- dplyr::tibble(
  year = c(1952,1973,1981,1986,1995,2004,2007,2013,2020),
  date = as.Date(c("1952-07-23", "1973-01-01", "1981-01-01", "1986-01-01",
                   "1995-01-01", "2004-05-01", "2007-01-01", "2013-07-01", "2020-01-31")),
  n_ms = c(6,9,10,12,15,25,27,28,27),
  ms_composition = c(
    "Belgium~~~France~~~Germany~~~Italy~~~Luxembourg~~~Netherlands",
    "Belgium~~~France~~~Germany~~~Italy~~~Luxembourg~~~Netherlands~~~Denmark~~~Ireland~~~United Kingdom",
    "Belgium~~~France~~~Germany~~~Italy~~~Luxembourg~~~Netherlands~~~Denmark~~~Ireland~~~United Kingdom~~~Greece",
    "Belgium~~~France~~~Germany~~~Italy~~~Luxembourg~~~Netherlands~~~Denmark~~~Ireland~~~United Kingdom~~~Greece~~~Portugal~~~Spain",
    "Belgium~~~France~~~Germany~~~Italy~~~Luxembourg~~~Netherlands~~~Denmark~~~Ireland~~~United Kingdom~~~Greece~~~Portugal~~~Spain~~~Austria~~~Finland~~~Sweden",
    "Belgium~~~France~~~Germany~~~Italy~~~Luxembourg~~~Netherlands~~~Denmark~~~Ireland~~~United Kingdom~~~Greece~~~Portugal~~~Spain~~~Austria~~~Finland~~~Sweden~~~Cyprus~~~Czechia~~~Estonia~~~Hungary~~~Latvia~~~Lithuania~~~Malta~~~Poland~~~Slovakia~~~Slovenia",
    "Belgium~~~France~~~Germany~~~Italy~~~Luxembourg~~~Netherlands~~~Denmark~~~Ireland~~~United Kingdom~~~Greece~~~Portugal~~~Spain~~~Austria~~~Finland~~~Sweden~~~Cyprus~~~Czechia~~~Estonia~~~Hungary~~~Latvia~~~Lithuania~~~Malta~~~Poland~~~Slovakia~~~Slovenia~~~Bulgaria~~~Romania",
    "Belgium~~~France~~~Germany~~~Italy~~~Luxembourg~~~Netherlands~~~Denmark~~~Ireland~~~United Kingdom~~~Greece~~~Portugal~~~Spain~~~Austria~~~Finland~~~Sweden~~~Cyprus~~~Czechia~~~Estonia~~~Hungary~~~Latvia~~~Lithuania~~~Malta~~~Poland~~~Slovakia~~~Slovenia~~~Bulgaria~~~Romania~~~Croatia",
    "Belgium~~~France~~~Germany~~~Italy~~~Luxembourg~~~Netherlands~~~Denmark~~~Ireland~~~Greece~~~Portugal~~~Spain~~~Austria~~~Finland~~~Sweden~~~Cyprus~~~Czechia~~~Estonia~~~Hungary~~~Latvia~~~Lithuania~~~Malta~~~Poland~~~Slovakia~~~Slovenia~~~Bulgaria~~~Romania~~~Croatia"
  )
)

ms_years_panel <- dplyr::tibble(year = 1952:(now_year+5)) |>
  dplyr::left_join(enlargements |> select(-date)) |>
  tidyr::fill(n_ms,ms_composition) |>
  dplyr::mutate(dplyr::across(.cols = c(year,n_ms),
                              .fns = ~as.integer(.)))

ms_date_panel <- dplyr::tibble(date = seq.Date(from = as.Date("1952-01-01"),
                              to = as.Date(paste(now_year+5, "-01-01", sep = "")),
                              by = "day")) |>
  left_join(enlargements |> select(-year)) |>
  fill(n_ms) |>
  fill(ms_composition) |>
  drop_na()

save(ms_years_panel,ms_date_panel, file = "data/ms_years_panel.RData")

# year of accession -------------------------------------------------------

ms_year_accession <- ms_years_panel |>
  separate_longer_delim(ms_composition, delim = "~~~") |>
  group_by(ms_composition) |>
  slice(1) |>
  ungroup() |>
  rename(ms = ms_composition,
         year_accession = year) |>
  mutate(ms_iso3 = countrycode::countrycode(ms,
                                            origin = "country.name.en",
                                            destination = "iso3c",
                                            custom_match = c(
                                              "Croatia" = "CRO",
                                              "Denmark" = "DEN",
                                              "Germany" = "GER",
                                              "Greece" = "GRE",
                                              "Lithuania" = "LIT",
                                              "Latvia" = "LAT",
                                              "Netherlands" = "NED",
                                              "Portugal" = "POR",
                                              "Bulgaria" = "BUL",
                                              "Austria" = "AUT",
                                              "Romania" = "ROM"
                                            )))

# member state centroids --------------------------------------------------

library(rnaturalearth)
library(sf)

eu_countries <- c(
  "Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia",
  "Denmark", "Estonia", "Finland", "France", "Germany", "Greece", "Hungary",
  "Ireland", "Italy", "Latvia", "Lithuania", "Luxembourg", "Malta",
  "Netherlands", "Poland", "Portugal", "Romania", "Slovakia", "Slovenia",
  "Spain", "Sweden", "United Kingdom"
)

world <- ne_countries(scale = "medium", returnclass = "sf")

eu_countries_sf <- world[world$geounit %in% eu_countries, ] |>
  group_by(sovereignt) |>
  summarise(geometry = st_union(geometry))

centroids <- st_centroid(eu_countries_sf)

centroids_df <- centroids |>
  st_as_sf() |>
  st_coordinates() |>
  as.data.frame() |>
  cbind(centroids$sovereignt) |>
  rename(country = `centroids$sovereignt`,
         longitude = X,
         latitude = Y) |>
  left_join(ms_year_accession, by = c("country"="ms"))

kmeans_result <- kmeans(centroids_df[, c("longitude", "latitude", "year_accession")],
                        centers = 4, nstart = 25)

centroids_df$cluster_kmeans <- kmeans_result$cluster

ms_geo <- centroids_df |>
  mutate(cluster_manual = case_when(
    country %in% c("Ireland", "United Kingdom", "Netherlands", "Belgium", "Luxembourg") ~ "West",
    country %in% c("France","Portugal", "Spain", "Italy", "Greece", "Croatia", "Malta", "Cyprus") ~ "South",
    country %in% c("Denmark", "Sweden", "Finland", "Estonia", "Lithuania", "Latvia") ~ "North",
    T ~ "East"
  ))

geodes_mat <- geosphere::distm(as.matrix(centroids_df[,c(1,2)]))

rownames(geodes_mat) <- centroids_df$ms_iso3
colnames(geodes_mat) <- centroids_df$ms_iso3

ms_pair_geodist <- geodes_mat |>
  as.data.frame() |>
  rownames_to_column(var = "country_1") |>
  pivot_longer(cols = -country_1, names_to = "country_2", values_to = "geodist")

save(ms_pair_geodist, ms_geo, file = "data/ms_geodata.RData")

# gdp per year ------------------------------------------------------------

load(file = "data/ms_gdp.RData")

# bilateral trade flows ---------------------------------------------------

library(comtradr)

eu_countries_iso3 <- c("AUT", "BEL", "BGR", "HRV", "CYP", "CZE", "DNK", "EST", "FIN", "FRA",
                       "DEU", "GRC", "HUN", "IRL", "ITA", "LVA", "LTU", "LUX", "MLT", "NLD",
                       "POL", "PRT", "ROU", "SVK", "SVN", "ESP", "SWE", "GBR")

eu_trade <- comtradr::ct_get_data(
  reporter = eu_countries_iso3,
  partner = eu_countries_iso3,
  start_date = 2005,
  end_date = 2016
)

eu_trade_total <- eu_trade |>
  group_by(reporter_desc, partner_desc) |>
  summarise(
    mean_year_trade = mean(primary_value, na.rm = T)
  ) |>
  ungroup() |>
  mutate(reporter = countrycode::countrycode(reporter_desc,
                                            origin = "country.name.en",
                                            destination = "iso3c",
                                            custom_match = c(
                                              "Croatia" = "CRO",
                                              "Denmark" = "DEN",
                                              "Germany" = "GER",
                                              "Greece" = "GRE",
                                              "Lithuania" = "LIT",
                                              "Latvia" = "LAT",
                                              "Netherlands" = "NED",
                                              "Portugal" = "POR",
                                              "Bulgaria" = "BUL",
                                              "Austria" = "AUT",
                                              "Romania" = "ROM"
                                            )),
         partner = countrycode::countrycode(partner_desc,
                                            origin = "country.name.en",
                                            destination = "iso3c",
                                            custom_match = c(
                                              "Croatia" = "CRO",
                                              "Denmark" = "DEN",
                                              "Germany" = "GER",
                                              "Greece" = "GRE",
                                              "Lithuania" = "LIT",
                                              "Latvia" = "LAT",
                                              "Netherlands" = "NED",
                                              "Portugal" = "POR",
                                              "Bulgaria" = "BUL",
                                              "Austria" = "AUT",
                                              "Romania" = "ROM"
                                            )))

save(eu_trade_total, file = "data/eu_trade_total.RData")
