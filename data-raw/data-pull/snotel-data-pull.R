library(snotelr)
library(tidyverse)

# from snotelr documentation:
# By default all data is converted to metric. Depths of snow and snow water equivalent are reported in mm, although it must be noted that when
# stations measure snow depth (in metric) they round values to the nearest inch or cm. You can use the metric parameter to download the raw data.

# these sites were provided by Vik (USBR) as the sites that are used by USBR
# to assess snowpack
sites <- c(810, 800, 794, 756, 745, 706, 483, 479, 442, 406, 344, 395)

snow_df <- snotel_download(site_id = sites, internal = TRUE)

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


