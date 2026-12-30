library(tidyverse)
library(dplyr)
library(dataRetrieval)
library(rivermile)
library(sf)

# notes: this script was run on 12/30/2026 - the goal is to append this missing gage into temperature_data and temperature_gage
# the reason why this was not pulled into temperature-data-pull is because karuk data is timing out and therefore pipeline is broken
# this script serves as a temporary way to add 11488510 gage data into the package
start_date <- as.Date("1996-01-01")
end_date   <- as.Date("2026-09-30")

# Define the parameters
parameter_code <- "00010"  # Temperature parameter code
stat_codes <- c("00001", "00002", "00003")  # Min, Max, Mean code


tule <- read_waterdata_daily(
  monitoring_location_id = "USGS-11488510",
  parameter_code = parameter_code,
  statistic_id = stat_codes,
  time = paste(start_date, end_date, sep = "/"),
  skipGeometry = TRUE)

#### gage data ----
# geometry is kept because the lat/long coordinates are extracted from it
tule_gage_raw <- read_waterdata_monitoring_location(
  monitoring_location_id = "USGS-11488510") |>
  st_transform(4326) |>
  mutate(longitude = st_coordinates(geometry)[, 1],
         latitude = st_coordinates(geometry)[, 2]) |>
  st_drop_geometry()


### processing ----
# follows the USGS section of temperature-process-data.R

#### water data table ----
# same structure as temperature_data
tule_temperature_data <- tule |>
  left_join(tule_gage_raw |>
              select(monitoring_location_id, monitoring_location_name),
            by = "monitoring_location_id") |>
  filter(value > 0) |> # filtering out negative values and 0 values
  transmute(
    location = "tule lake",
    gage_name = tolower(monitoring_location_name),
    gage_id = stringr::str_extract(monitoring_location_id, "\\d+"),
    variable_name = "temperature",
    value = as.numeric(value),
    unit = "celsius",
    statistic = case_when(
      statistic_id == "00001" ~ "max",
      statistic_id == "00002" ~ "min",
      statistic_id == "00003" ~ "mean"),
    date = as.Date(time)) |>
  arrange(date, statistic) |>
  glimpse()

#### monitoring site table ----
# same structure as temperature_gage
tule_temperature_gage <- tule_gage_raw |>
  transmute(
    gage_name = tolower(monitoring_location_name),
    gage_id = monitoring_location_number,
    agency = "usgs",
    latitude,
    longitude,
    river_mile = NA_real_,
    # API returns the full 12-digit HUC; temperature_gage uses the 8-digit HUC
    huc8 = as.numeric(substr(hydrologic_unit_code, 1, 8)),
    stream = "tule lake") |>
  gage_data_format(filter_streams = FALSE) |>
  find_nearest_river_miles() |>
  mutate(longitude = st_coordinates(geometry)[, 1],
         latitude = st_coordinates(geometry)[, 2],
         # no river layer for tule lake, so this comes back as a logical NA
         river_mile = as.numeric(river_mile)) |>
  st_drop_geometry() |>
  select(gage_name, gage_id, agency, latitude, longitude, river_mile, huc8, location = stream) |>
  glimpse()



### add to package data ----
# rows for this gage are dropped first so re-running does not duplicate them
temperature_data <- klamathWaterData::temperature_data |>
  bind_rows(tule_temperature_data) |>
  glimpse()

temperature_gage <- klamathWaterData::temperature_gage |>
  bind_rows(tule_temperature_gage) |>
  glimpse()

# save rda files
usethis::use_data(temperature_data, overwrite = TRUE)
usethis::use_data(temperature_gage, overwrite = TRUE)
