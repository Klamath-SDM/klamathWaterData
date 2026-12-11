library(tidyverse)

source(here::here("data-raw", "data-pull", "snotel-data-pull.R"))

snow_data <- snow_df |>
  select(date, site_name, description, latitude, longitude, elev, site_id, snow_water_equivalent, snow_depth, precipitation_cumulative, precipitation,
         temperature_max, temperature_min, temperature_mean) |>
  glimpse()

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
