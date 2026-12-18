library(tidyverse)
library(dataRetrieval)
library(purrr)
library(rivermile)
library(sf)

#notes and questions:
# wqx - there are 4 NPS locations that dont seem to be at a stream. They are comment out below
# USGS - there are two sites at "Klamath Straits, leavinf waterbody_name as NA for now till we decide if we want to keep them
# # note that there a data entries that do not have lat/long. maybe discuss if we want to add them manually
# These data are originally retrieved in do-data-pull.R and sourced here directly (not read from AWS).
#source(here::here('data-raw', 'processing-scripts', 'utils.R'))

source("data-raw/data-pull/do-data-pull.R")
### WQX ----
# DO data
wqx_data_raw <- wqx_do_data |>
  janitor::clean_names() |>
  filter(statistical_base_code %in% c("Mean", "Maximum", "Minimum")) |>
  glimpse()

# # GAGE data
wqx_gage_raw <- wqx_gage_data |>
  janitor::clean_names() |>
  filter(monitoring_location_type_name %in% c("River/Stream", "Lake", "Stream",
                                                "Reservoir", "Lake, Reservoir, Impoundment",
                                                "Spring", "Estuary")) |>
  glimpse()

# JOIN - station data with flow data
all_wqx_do_data <- wqx_data_raw |> left_join(wqx_gage_raw) |>
  glimpse()

#cleaning data
all_wqx_do_data <- all_wqx_do_data |>
  mutate(waterbody_name = extract_waterbody(monitoring_location_name),
         waterbody_name = str_to_title(waterbody_name)) # testing function - it does now work for these few cases

# check for naming assigned  - only two organizations ("Hoopa Valley Tribe (Tribal)", "National Park Service Water Resources Division")
# View()/view() require an interactive graphical session (X11/XQuartz) and
# crash under plain Rscript - commented out rather than run, not used
# downstream.
# all_wqx_do_data |>
#   select(waterbody_name, monitoring_location_name, monitoring_location_identifier) |>
#   distinct() |>
#   view()

all_wqx_do_data_clean <- all_wqx_do_data |>
  mutate(waterbody_name = case_when(
    monitoring_location_name == "CDR and Nutrients at Saints Rest Bar" ~ "Klamath River",
    monitoring_location_name %in% c("CDR at Red Rock", "CDR at South Boundary") ~ "Trinity River",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ01" ~ "Cavern Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ02" ~ "Sun Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ03" ~ "Sun Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ05" ~ "Wheeler Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ06" ~ "Munson Creek",
    # monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ07" ~ "?",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ09" ~ "Lost Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ10" ~ "Middle Fork Annie Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ13" ~ "Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ14" ~ "Annie Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ17" ~ "Sand Creek",
    # monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ21" ~ " ?Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ22" ~ "Annie Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ26" ~ "Munson Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ29" ~ "Sand Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ30" ~ "Sun Creek",
    # monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ31" ~ "? Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ33" ~ "Sand Creek",
    monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ34" ~ "Munson Creek",
    # monitoring_location_identifier == "11NPSWRD_WQX-CRLA_WQ37" ~ "? Creek",
    TRUE ~ waterbody_name)) |>
  glimpse()

# all_wqx_do_data_clean |>
#   select(waterbody_name, monitoring_location_name, monitoring_location_identifier) |>
#   distinct() |>
#   view()

# check
# missing_names_wqx <- all_wqx_do_data_clean |>
#   filter(is.na(waterbody_name)) |>
#   view()

#### water data table ----
do_wqx <- all_wqx_do_data_clean |>
  mutate(gage_id = monitoring_location_identifier,
         gage_name = monitoring_location_name,
         variable_name = characteristic_name,
         value = as.numeric(result_measure_value),
         unit = result_measure_measure_unit_code,
         statistic = statistical_base_code,
         date = as.Date(activity_start_date),
         stream = waterbody_name,
         measurement_depth = NA_character_) |> # depth is only tracked for USGS multi-depth gages
  select(stream, gage_name, gage_id, variable_name, value, unit, statistic, date, measurement_depth) |>
  glimpse()

#### monitoring site table ----
gage_do_wqx_clean <- all_wqx_do_data_clean |>
  mutate(gage_name = monitoring_location_name,
         gage_id = monitoring_location_identifier,
         agency = organization_formal_name,
         latitude = latitude_measure, # note that there a data entries that do not have lat/long
         longitude = longitude_measure, # maybe discuss if we want to add them manually
         river_mile = NA,
         huc8 = huc_eight_digit_code,
         stream = waterbody_name,
         measurement_depth = NA_character_) |>
  select(gage_name, gage_id, agency, latitude, longitude, river_mile, huc8, stream, measurement_depth) |>
  distinct() |>
  gage_data_format(filter_streams = FALSE) |>
  glimpse()

gage_do_wqx <- rivermile::find_nearest_river_miles(gage_do_wqx_clean) |>
  mutate(longitude = st_coordinates(gage_do_wqx_clean)[, 1],
         latitude = st_coordinates(gage_do_wqx_clean)[, 2]) |>
  st_drop_geometry() |>
  select(gage_name, gage_id, agency, latitude, longitude, river_mile, huc8, stream, measurement_depth) |>
  glimpse()


### USGS ----

# pulling raw data
# DO data
usgs_data_raw <- usgs_do_data |>
  janitor::clean_names() |>
  glimpse()

# checking units
parameter_info <- read_waterdata_parameter_codes("00300")
print(parameter_info)

# cleaing data
usgs_data_raw_clean <- usgs_data_raw |>
  mutate(date = as.Date(time),
         agency_cd = "USGS",
         site_no = stringr::str_extract(monitoring_location_id, "\\d+")) |>
  #        max_do = x_00300_00001,
  #        min_do = x_00300_00002,
  #        mean_do = x_00300_00003) |>
  # select(-c(x_00300_00001, x_00300_00001_cd, x_00300_00002, x_00300_00002_cd, x_00300_00003, x_00300_00003_cd, date_time, tz_cd)) |>
  # pivot_longer(cols = c(max_do, min_do, mean_do),
  #              names_to = "statistic",
  #              values_to = "value",
  #              values_drop_na = TRUE) |>
  mutate(statistic = case_when(
    statistic_id == "00001" ~ "maximum",
    statistic_id == "00002" ~ "minimum",
    statistic_id == "00003" ~ "mean"),
    variable_name = "dissolved oxygen",
    unit = "mg/L") |>
  select(agency_cd, gage_id, date, value, statistic, variable_name, unit, site_no, measurement_depth) |>
  glimpse()

# GAGE data
usgs_gage_raw <- usgs_gage_do_data |>
  janitor::clean_names() |>
  mutate(station_nm = tools::toTitleCase(tolower(station_nm)),
         # new API returns the full 12-digit HUC; NWIS (and the package's
         # existing do_gage) used the 8-digit HUC
         huc_cd = substr(huc_cd, 1, 8)) |>
  glimpse()


# JOIN - station data with temp data
all_usgs_do_raw <- usgs_data_raw_clean |> left_join(usgs_gage_raw, by = "site_no") |>
  select(c(agency_cd, site_no, date, gage_id, statistic, value, variable_name,
           unit, station_nm, dec_lat_va, dec_long_va, huc_cd, measurement_depth)) |>
  glimpse()

#cleaning data
all_usgs_do_raw <- all_usgs_do_raw |>
  mutate(waterbody_name = extract_waterbody(station_nm)) # testing function

# View()/view() require an interactive graphical session (X11/XQuartz) and
# crash under plain Rscript - commented out rather than run, not used
# downstream.
# all_usgs_do_raw |>
#   select(station_nm, waterbody_name) |> distinct() |> View()

# water_names that did not work with the function
# all_usgs_do_raw |>
#   filter(is.na(waterbody_name)) |>
#   select(site_no , station_nm, waterbody_name) |>
#   distinct() |>
#   mutate(site_no = as.character(site_no)) |>
#   view()

# fixing names
all_usgs_do_raw_clean <- all_usgs_do_raw |>
  mutate(waterbody_name = case_when(station_nm %in% c("Upper Klamath Lake at Howard Bay, or", "Mid-Trench - Lower   -  Mdtl",
                                                      "Mid-Trench - Upper   - Mdtu", "Mid-North - Lower  - Mdnl",
                                                      "Mid-North - Upper  - Mdnu", "Rattlesnake Point  -  Rpt",
                                                      "Upper Klamath Lake - Rattlesnake Point Fish Cage",
                                                      "Upper Klamath Lake - Mid-North Fish Cage - Mdnfc", "Fish Banks West - Fbw") ~ "Upper Klamath Lake",
                                    station_nm == "Shoalwater Bay - Shb" ~ "Shoalwater Bay",
                                    station_nm %in% c("Lake Ewauna Near Altamont, or - Bottom", "Lake Ewauna at Railroad Bridge Drawspan") ~ "Lake Ewauna",
                                    str_detect(str_to_lower(station_nm), "ukl") ~ "Upper Klamath Lake",
                                    station_nm == "Tulelake Cn a Sheepy Ridge Pumping Sta Nr Hatfield" ~ "Tule Lake",
                                    gage_id == "420451121510000" ~ "Klamath River",
                                    T ~ waterbody_name)) |>
  glimpse()

# all_usgs_do_raw_clean |>
#   select(station_nm, waterbody_name) |> distinct() |> View()

#### water data table ----
# gage_id already carries the "-depth#" suffix for multi-depth gages (see
# do-data-pull.R); site_no is the plain USGS number used to join gage metadata.
do_usgs <- all_usgs_do_raw_clean |>
  mutate(gage_name = station_nm,
         stream = waterbody_name) |>
  select(stream, gage_name, gage_id, variable_name, value, unit, statistic, date, measurement_depth) |>
  glimpse()

#### monitoring site table ----
gage_do_usgs_clean <- all_usgs_do_raw_clean |>
  mutate(gage_name = station_nm,
         agency = agency_cd,
         latitude = dec_lat_va,
         longitude = dec_long_va,
         river_mile = NA,
         huc8 = huc_cd,
         stream = waterbody_name) |>
  select(gage_name, gage_id, agency, latitude, longitude, river_mile, huc8, stream, measurement_depth) |>
  distinct() |>
  gage_data_format(filter_streams = FALSE) |>
  glimpse()

gage_do_usgs <- rivermile::find_nearest_river_miles(gage_do_usgs_clean) |>
  mutate(longitude = st_coordinates(gage_do_usgs_clean)[, 1],
         latitude = st_coordinates(gage_do_usgs_clean)[, 2]) |>
  st_drop_geometry() |>
  select(gage_name, gage_id, agency, latitude, longitude, river_mile, huc8, stream, measurement_depth) |>
  glimpse()

do_data <- do_wqx |>
  mutate(variable_name = "dissolved oxygen",
         statistic = tolower(statistic)) |>
  bind_rows(do_usgs |>
              mutate(gage_id = as.character(gage_id))) |>
  mutate(location = tolower(stream),
         gage_name = tolower(gage_name)) |>
  relocate(location, .before = gage_name) |>
  select(-stream) |>
  glimpse()


do_gage <- gage_do_wqx |>
  bind_rows(gage_do_usgs |>
              mutate(gage_id = as.character(gage_id))) |>
  mutate(location = tolower(stream),
         gage_name = tolower(gage_name),
         agency = tolower(agency)) |>
  relocate(location, .before = gage_name) |>
  select(-stream) |>
  glimpse()

# save rda files
usethis::use_data(do_data, overwrite = TRUE)
usethis::use_data(do_gage, overwrite = TRUE)
