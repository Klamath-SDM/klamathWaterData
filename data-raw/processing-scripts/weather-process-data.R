library(tidyverse)
library(janitor)
library(rivermile)
library(sf)

# These data is originally retrieved on weather-data-pull.R and script is being sourced here
# Daily weather from NOAA NCEI (GHCN-Daily) at four stations around the Klamath Basin:
#   USW00094236 Klamath Falls International Airport, OR
#   USW00024259 Montague Siskiyou Airport, CA
#   USR0000COAK Oak Knoll, CA (temperature only)
#   USW00024286 Crescent City McNamara Airport, CA
# Both datasets are saved into weather_data.rda and weather_gage.rda
#
# Cleaning steps (see data-raw/data-exploration/weather-data-exploration.R for the
# comparison with Jim's weather files that these choices come from):
#  1. reshape to one row per station, day and variable, and split NOAA's flags
#  2. drop values that failed NOAA's quality checks
#  3. fill in TAVG as (TMAX + TMIN) / 2 where NOAA has none (see below)
#  4. format to the same columns as the other *_data / *_gage datasets in this package
#
# Units are left as pulled (units = "metric" in weather-data-pull.R): mm for precipitation
# and snow, degrees Celsius for temperature (same as temperature_data in this package).
# Jim's weather files are in inches and degrees Fahrenheit; the comparison with them is done in
# data-raw/data-exploration/weather-data-exploration.R, which pulls in standard units.
# The unit column says which units a value is in.

source("data-raw/data-pull/weather-data-pull.R")

### NCEI weather ----

# pulling raw data
# wide table: one row per station per day, one column per variable plus its _ATTRIBUTES flags
weather_raw <- ncei_weather_raw |>
  janitor::clean_names() |>
  glimpse()

# GAGE data
weather_gage_raw <- ncei_weather_gage |>
  janitor::clean_names() |>
  glimpse()

#### reshape and split flags ----
# One row per station, day and variable. Each variable has an _attributes column holding
# "measurement flag,quality flag,source flag" (and, for some variables, the observation time
# as a 4th piece). Only the quality flag is used here: blank means the value passed all of
# NOAA's quality checks, a letter is the check it failed (GHCN-Daily readme, QFLAG).
weather_long <- map_dfr(data_types, function(v) {
  v_col <- tolower(v)
  if (!v_col %in% names(weather_raw)) return(NULL)   # variable not reported by any station

  weather_raw |>
    transmute(gage_id = station,
              gage_name = name,
              date = as.Date(date),
              parameter = v,                                          # NOAA variable code
              value = as.numeric(.data[[v_col]]),
              attributes = .data[[paste0(v_col, "_attributes")]]) |>
    filter(!is.na(value)) |>                                          # days with no reading
    separate(attributes, c("measurement_flag", "qc_flag", "source_flag", "obs_time"),
             sep = ",", fill = "right") |>
    mutate(qc_failed = !is.na(qc_flag) & qc_flag != "")
}) |>
  glimpse()

#### quality control ----
# values that failed a NOAA quality check are dropped (about 60 of ~156,000 values, almost all
# TMAX/TMIN, and most of them at Oak Knoll)
weather_long |>
  filter(qc_failed) |>
  count(gage_name, parameter, qc_flag)

weather_passed <- weather_long |>
  filter(!qc_failed) |>
  mutate(value_source = "NOAA") |>
  glimpse()

#### TAVG ----
# NOAA publishes TAVG at the three airports only until mid-2005 (Oak Knoll has it for the
# whole record). Where NOAA has none, TAVG is computed as (TMAX + TMIN) / 2 for the days that
# have both, and marked in value_source so computed values can be told apart from NOAA's.
# Days with only TMAX or only TMIN get no TAVG, because the average needs both.
#
# NOAA's own TAVG is always kept and never overwritten, at every station. Why this matters:
# in the years NOAA does publish TAVG at the airports (1998-2005), it is the same
# (TMAX + TMIN) / 2 rounded UP to a whole degree Fahrenheit (e.g. 41 where the average is
# 40.5). In the Celsius data used here that shows up as NOAA's TAVG differing from the average
# of TMAX and TMIN by up to about 0.35 deg C. So there are two possible values for those
# days, and one rule is applied everywhere: use NOAA's published value. Jim's weather files
# (deg F) do this at Montague and Crescent City, but at Klamath Falls he used the exact
# (TMAX + TMIN) / 2 for 1998-04 to 2005-07, so about 1,300 Klamath Falls TAVG values differ
# from his file. Mixing the two definitions inside one dataset would make the stations
# inconsistent with each other, so his Klamath Falls choice is not copied.
# (The comparison is in data-raw/data-exploration/weather-data-exploration.R, step 7, which
# still has a switch, match_jim_kfalls_tavg, to reproduce it.)
tavg_computed <- weather_passed |>
  filter(parameter %in% c("TMAX", "TMIN")) |>
  select(gage_id, gage_name, date, parameter, value) |>
  pivot_wider(names_from = parameter, values_from = value) |>
  filter(!is.na(TMAX), !is.na(TMIN)) |>
  transmute(gage_id, gage_name, date,
            parameter = "TAVG",
            value = (TMAX + TMIN) / 2,
            value_source = "computed (TMAX+TMIN)/2")

# keep every NOAA value, then add computed TAVG only for station-days that have no TAVG
# from NOAA (anti_join drops the computed value wherever NOAA's exists)
weather_filled <- weather_passed |>
  select(gage_id, gage_name, date, parameter, value, value_source)

weather_filled <- bind_rows(
  weather_filled,
  tavg_computed |>
    anti_join(filter(weather_filled, parameter == "TAVG"), by = c("gage_id", "date"))
) |>
  glimpse()

#### monitoring site table ----
# location is the town/area each station is in
weather_location <- tribble(
  ~gage_id,      ~location,
  "USW00094236", "klamath falls",
  "USW00024259", "montague",
  "USR0000COAK", "oak knoll",
  "USW00024286", "crescent city"
)

# huc8 determined by spatial join against rivermile::klamath_hucs (point-in-polygon on
# lat/long), same as the other gages. Stations outside the Klamath Basin HUCs (Crescent City is
# on the coast) get NA. Not run through gage_data_format()/find_nearest_river_miles()
# since these are not river gages.
weather_gage <- weather_gage_raw |>
  transmute(gage_id = station,
            gage_name = tolower(name),
            agency = "noaa national centers for environmental information (ncei)",  # data provider (GHCN-Daily)
            latitude = latitude,
            longitude = longitude,
            elevation_m = elevation) |>
  left_join(weather_location, by = "gage_id") |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) |>
  st_join(klamath_hucs |> st_transform(4326), join = st_intersects) |>
  st_drop_geometry() |>
  select(location, gage_name, gage_id, agency, latitude, longitude, huc8, elevation_m) |>
  mutate(huc8 = as.numeric(huc8)) |>
  glimpse()

#### water data table ----
# NOAA variable code -> the package's variable_name / statistic / unit
weather_variables <- tribble(
  ~parameter, ~variable_name,    ~statistic, ~unit,
  "PRCP",     "precipitation",   "total",    "mm",
  "SNOW",     "snowfall",        "total",    "mm",
  "SNWD",     "snow depth",      "observed", "mm",
  "TMAX",     "temperature",     "max",      "celsius",
  "TMIN",     "temperature",     "min",      "celsius",
  "TAVG",     "temperature",     "mean",     "celsius"
)

weather_data <- weather_filled |>
  left_join(weather_variables, by = "parameter") |>
  left_join(select(weather_gage, gage_id, location), by = "gage_id") |>
  mutate(gage_name = tolower(gage_name)) |>
  select(location, gage_name, gage_id, variable_name, value, unit, statistic, date, value_source) |>
  arrange(location, variable_name, statistic, date) |>
  glimpse()

# checks: no variable left unmapped, and one value per station, variable, statistic and day
stopifnot(!anyNA(weather_data$variable_name), !anyNA(weather_data$location))
stopifnot(!anyDuplicated(weather_data[c("gage_id", "variable_name", "statistic", "date")]))

# coverage by station and variable
weather_data |>
  group_by(location, variable_name, statistic) |>
  summarise(n_days = n(), first = min(date), last = max(date),
            n_computed = sum(value_source != "NOAA"), .groups = "drop") |>
  print(n = Inf)

# save rda files
usethis::use_data(weather_data, overwrite = TRUE)
usethis::use_data(weather_gage, overwrite = TRUE)
