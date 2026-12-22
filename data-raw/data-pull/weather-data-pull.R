library(tidyverse)
library(httr)

# the goal of this script is to pull daily weather data (precipitation, snow,
# temperature) from NOAA NCEI for the weather stations around the Klamath Basin.
#
# Source: NCEI Data Service API, dataset "daily-summaries" (GHCN-Daily). No API
# token or login is needed.
#   Variable codes + flags (GHCN-Daily readme):
#     https://www.ncei.noaa.gov/pub/data/ghcn/daily/readme.txt
#   API parameters:
#     https://www.ncei.noaa.gov/support/access-data-service-api-user-documentation
#
# Cleaning (reshaping, quality flags, filling TAVG) is not done here. The
# comparison with Jim's weather files is in
# data-raw/data-exploration/weather-data-exploration.R.

# Define aws bucket (klamath-sdm)
# weather_data_raw <- pins::board_s3(bucket = "klamath-sdm", region = "us-east-1", prefix = "weather/data-raw/")

# Standardized pull window
start_date <- as.Date("1996-01-01")
end_date   <- as.Date("2026-09-30")

# GHCN-Daily station IDs (from the NCEI "Past Weather" page). "USW" = airport
# weather station, "USR" = RAWS (remote automated weather station).
stations <- c(
  "USW00094236",  # KLAMATH FALLS INTERNATIONAL AIRPORT, OR US
  "USW00024259",  # MONTAGUE SISKIYOU AIRPORT, CA US
  "USR0000COAK",  # OAK KNOLL CALIFORNIA, CA US  (temperature only)
  "USW00024286"   # CRESCENT CITY MCNAMARA AIRPORT, CA US
)

# Variables to request. Units are for units = "metric" below (standard in brackets).
# Metric (deg C, mm) is used so temperature matches temperature_data in this package.
# Jim's weather files are in standard units (deg F, inches); the comparison with them
# is in data-raw/data-exploration/weather-data-exploration.R, which uses "standard".
#   PRCP  precipitation, daily total   mm  (inches)
#   SNOW  snowfall, daily total        mm  (inches)
#   SNWD  snow depth on the ground     mm  (inches)
#   TAVG  average temperature          deg C  (deg F)  - NOAA publishes it only for
#                                                 part of the record at the airports
#   TMAX  maximum temperature          deg C  (deg F)
#   TMIN  minimum temperature          deg C  (deg F)
data_types <- c("PRCP", "SNOW", "SNWD", "TAVG", "TMAX", "TMIN")


### NCEI daily weather data pull -----
#### weather data ----
# One GET request covers every station and variable. Query parameters:
#   dataset                = "daily-summaries" (GHCN-Daily)
#   stations / dataTypes   = comma-separated station IDs / variable codes
#   startDate / endDate    = inclusive, YYYY-MM-DD
#   units                  = "metric" (deg C, mm) or "standard" (deg F, inches)
#   includeAttributes      = adds a <VARIABLE>_ATTRIBUTES column per variable
#                            ("measurement flag,quality flag,source flag", and
#                            for some variables an observation time, hhmm)
#   includeStationName / includeStationLocation = adds NAME, LATITUDE, LONGITUDE, ELEVATION
resp <- GET(
  "https://www.ncei.noaa.gov/access/services/data/v1",
  query = list(
    dataset                = "daily-summaries",
    stations               = paste(stations, collapse = ","),
    dataTypes              = paste(data_types, collapse = ","),
    startDate              = format(start_date, "%Y-%m-%d"),
    endDate                = format(end_date, "%Y-%m-%d"),
    units                  = "metric",
    format                 = "csv",
    includeAttributes      = "true",
    includeStationName     = "true",
    includeStationLocation = "true"
  ),
  timeout(180)
)
stop_for_status(resp)   # stop on an HTTP error instead of reading an error page as data

# Wide table: one row per station per day, one column per variable (plus its
# _ATTRIBUTES flags). Everything is read as character; blank = no reading.
# A variable that no station reported in the window is not returned at all.
ncei_weather_raw <- read_csv(
  content(resp, as = "text", encoding = "UTF-8"),
  col_types = cols(.default = col_character())
)

####  gage data ----
# station name, coordinates (decimal degrees; longitude negative = west) and elevation (m)
ncei_weather_gage <- ncei_weather_raw |>
  distinct(STATION, NAME, LATITUDE, LONGITUDE, ELEVATION) |>
  mutate(across(c(LATITUDE, LONGITUDE, ELEVATION), as.numeric))

