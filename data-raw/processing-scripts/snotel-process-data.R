library(tidyverse)

source(here::here("data-raw", "data-pull", "snotel-data-pull.R"))

# Standardized window, same as weather_data (see weather-data-pull.R). snotel_download()
# returns each station's full period of record (back to 1978), so it is clipped here.
start_date <- as.Date("1996-01-01")
end_date   <- as.Date("2026-09-30")

# snow_df (sourced above) is wide: one row per site per day with one column per
# measurement. Below it is reshaped into the same two-table format used by
# temperature_data / temperature_gage (and the other water data sets):
#   snow_data - long format, one row per site, day, variable and statistic
#   snow_gage - one row per SNOTEL site

# Column definitions for snow_df (one row per site per day):
#
# Station metadata, from snotelr::snotel_info() and repeated on every row of a site:
#   network      - station network (SNTL = SNOTEL)
#   state        - state abbreviation
#   site_name    - station name
#   description  - station name with HUC code of the watershed
#   start        - first date of the station's period of record (Date). Parsed from
#                  a month-year, so always the 1st of a month
#   end          - last date of the station's period of record (Date). For active
#                  stations snotelr sets this to Sys.Date() (the day the script is
#                  run), so it changes every time this script is run
#   latitude     - decimal degrees
#   longitude    - decimal degrees
#   elev         - station elevation (m); snotelr converts from feet and rounds
#   county       - county
#   site_id      - NRCS SNOTEL station id
#
# Daily observations, from the NRCS report generator (full period of record,
# POR_BEGIN to POR_END). Converted to metric by snotelr::snotel_metric():
#   date                     - observation date
#   snow_water_equivalent    - snow water equivalent (mm). WTEQ in the raw report
#   snow_depth               - snow depth (mm). SNWD in the raw report
#   precipitation_cumulative - cumulative precipitation for the water year; resets
#                              to 0 on Oct 1 (mm). PREC in the raw report
#   temperature_max          - daily maximum air temperature (deg C). TMAX
#   temperature_min          - daily minimum air temperature (deg C). TMIN
#   temperature_mean         - daily mean air temperature (deg C). TAVG
#   precipitation            - daily precipitation (mm). PRCP in the raw report
#
# Note: start/end describe the station's period of record, not data availability;
# individual days can still have NA values.

# monitoring site table ----
# SNOTEL stations are not on a stream, so:
#   location   - name of the HUC12 watershed the station sits in (from `description`)
#   river_mile - NA
#   huc8       - first 8 digits of the HUC12 code in `description` (NRCS's own
#                assignment). Not a spatial join against rivermile::klamath_hucs
#                because 3 of the 12 sites (442 Diamond Lake, 479 Fish Lk., 756
#                Silver Creek) are outside the Klamath Basin and would get NA
snow_gage <- snow_df |>
  distinct(site_id, site_name, description, latitude, longitude) |>
  mutate(gage_name = str_squish(tolower(site_name)),
         gage_id = as.character(site_id),
         agency = "usda natural resources conservation service",
         river_mile = NA_real_,
         huc8 = as.numeric(substr(str_extract(description, "[0-9]{12}"), 1, 8)),
         location = tolower(str_squish(str_remove(description, "\\s*\\([0-9]+\\)\\s*$")))) |>
  select(gage_name, gage_id, agency, latitude, longitude, river_mile, huc8, location) |>
  glimpse()

# water data table ----
# Maps each snow_df measurement column onto variable_name / unit / statistic.
# SWE, snow depth and cumulative precipitation are the daily reading, so
# statistic = "value". precipitation is the daily accumulation, so "total".
# Temperature is air temperature (not water temperature as in temperature_data),
# hence variable_name = "air temperature".
snow_measure_lookup <- tribble(
  ~measure,                   ~variable_name,             ~unit,     ~statistic,
  "snow_water_equivalent",    "snow water equivalent",    "mm",      "value",
  "snow_depth",               "snow depth",               "mm",      "value",
  "precipitation_cumulative", "cumulative precipitation", "mm",      "value",
  "precipitation",            "precipitation",            "mm",      "total",
  "temperature_max",          "air temperature",          "celsius", "maximum",
  "temperature_min",          "air temperature",          "celsius", "minimum",
  "temperature_mean",         "air temperature",          "celsius", "mean"
)

snow_data <- snow_df |>
  mutate(gage_id = as.character(site_id),
         date = as.Date(date)) |>
  select(gage_id, date, all_of(snow_measure_lookup$measure)) |>
  pivot_longer(cols = all_of(snow_measure_lookup$measure),
               names_to = "measure",
               values_to = "value",
               values_drop_na = TRUE) |> # days without a reading are dropped (as in temperature_data)
  left_join(snow_measure_lookup, by = "measure") |>
  left_join(snow_gage |> select(gage_id, gage_name, location), by = "gage_id") |>
  select(location, gage_name, gage_id, variable_name, value, unit, statistic, date) |>
  glimpse()

# keep only the standard window
snow_data <- snow_data |>
  filter(date >= start_date, date <= end_date)

# QC plots

snow_data |>
  filter(variable_name == "snow water equivalent") |>
  ggplot() +
  geom_line(aes(x = date, y = value)) +
  facet_wrap(~location + variable_name) +
  theme_minimal()

snow_data |>
  filter(variable_name == "air temperature") |>
  ggplot() +
  geom_line(aes(x = date, y = value, color = statistic), alpha = 0.5) +
  facet_wrap(~location + variable_name) +
  theme_minimal()

snow_data |>
  filter(variable_name == "snow depth") |>
  ggplot() +
  geom_line(aes(x = date, y = value)) +
  facet_wrap(~location + variable_name) +
  theme_minimal()

snow_data |>
  filter(variable_name == "precipitation") |>
  ggplot() +
  geom_line(aes(x = date, y = value)) +
  facet_wrap(~location + variable_name) +
  theme_minimal()

snow_data |>
  filter(variable_name == "cumulative precipitation") |>
  ggplot() +
  geom_line(aes(x = date, y = value)) +
  facet_wrap(~location + variable_name) +
  theme_minimal()

# save rda files
usethis::use_data(snow_data, overwrite = TRUE)
usethis::use_data(snow_gage, overwrite = TRUE)
