library(tidyverse)   # read_csv, write_csv, dplyr verbs, tidyr::separate / pivot_*, purrr::map_dfr
library(httr)        # GET, content, stop_for_status

# ============================================================
# Weather data exploration: comparing the NOAA NCEI API pull with Jim's files
#
# The plain data pull lives in data-raw/data-pull/weather-data-pull.R. This
# script is the exploration around it: it makes its own request (with
# each station's date range from Jim's files, which reach back to 1960 - further
# than the standard pull window), reshapes the result, fills in TAVG, and
# compares everything with the csv files in data-raw/jim_weather/ (step 7).
# Run from the project root.
#
# Daily weather / climate data from NOAA NCEI (GHCN-Daily)
#
# Source: NCEI Data Service API, dataset "daily-summaries"
#   https://www.ncei.noaa.gov/access/services/data/v1
# No API token or login is needed. Everything is sent as URL query
# parameters in one GET request.
#
# Documentation:
#   Variable codes + flags (GHCN-Daily readme):
#     https://www.ncei.noaa.gov/pub/data/ghcn/daily/readme.txt
#   API parameters:
#     https://www.ncei.noaa.gov/support/access-data-service-api-user-documentation
#   Station lookup:
#     https://www.ncei.noaa.gov/pub/data/ghcn/daily/ghcnd-stations.txt
#
# Output: one tidy (long) table, one row per station x date x variable.
#
# ------------------------------------------------------------
# WHY THIS SCRIPT IS SET UP THE WAY IT IS
# ------------------------------------------------------------
# Jim supplied the same four stations as csv files
# (data-raw/jim_weather/). The goal here is to pull the data directly from
# NOAA and get the same numbers. Comparing the two (step 7) showed that, where
# both have a value, they are IDENTICAL. Every difference came from how the
# data was requested or filled in, so the script reproduces Jim's choices:
#
#  1. UNITS. Jim's files are in degrees F and inches. The API default for
#     this script used to be metric (degrees C, mm), so every value differed.
#     -> units = "standard" (step 2).
#     DECISION (units, documented here on purpose): the data pull
#     (data-raw/data-pull/weather-data-pull.R) and the package datasets
#     (weather_data, weather_gage) use METRIC (degrees C, mm) so temperature is in the same
#     units as temperature_data in this package. THIS script stays on "standard" because
#     the only way to compare with Jim's files value for value is to pull in his units.
#     That is why it has its own `units` switch and does not source the pull script.
#     Converting Jim's files to Celsius instead would add rounding differences (his values are
#     whole degrees F, and the API converts from NOAA's own stored values), so exact matches
#     would turn into near matches that are harder to read.
#     Consequences: (a) the comparison numbers in this script (equal/differ counts) are for
#     the standard-unit pull, not for weather_data; (b) to look at the packaged data in
#     Celsius, use weather_data (or set units <- "metric" below, which skips step 7);
#     (c) NOAA's airport TAVG is rounded UP to a whole degree F, which in Celsius appears
#     as up to about 0.35 deg C of difference from (TMAX + TMIN) / 2, so it is easiest to
#     see in the standard-unit pull used here.
#
#  2. DATE WINDOW. Jim clipped each station to its own date range:
#        Klamath Falls  1960-01-01 to 2026-09-18
#        Montague       2001-01-01 to 2026-09-18
#        Oak Knoll      1988-12-30 to 2026-09-20
#        Crescent City  2000-09-01 to 2026-09-19
#
#  3. TAVG (average temperature). NOAA only publishes TAVG for part of the
#     record at the airports: it stops in mid-2005 (Klamath Falls, Montague,
#     Crescent City). Jim filled the rest with (TMAX + TMIN) / 2. In the
#     years NOAA does publish it at the airports, its TAVG is that same
#     average rounded UP to a whole degree (e.g. 41 where the average is
#     40.5). Oak Knoll reports a real TAVG for its whole record.
#     -> TAVG is kept from NOAA where it exists and computed where it does
#        not, and a value_source column says which (step 5).
#     At Klamath Falls ONLY, Jim used the exact (TMAX + TMIN) / 2 even for
#     1998-04 to 2005-07, where NOAA's rounded-up TAVG exists, but kept
#     NOAA's value at Montague and Crescent City. That is inconsistent, so by
#     default this script does NOT copy it (about 1,300 Klamath Falls values
#     then differ from Jim's file). Set match_jim_kfalls_tavg <- TRUE to copy
#     it exactly.
#
# Small differences that cannot be reproduced, and why:
#  - Jim has TMAX/TMIN (and so TAVG) on 5 dates that the API no longer holds:
#    Montague 2001-03-29, 2001-04-04, 2001-04-10, 2001-05-02 and Klamath
#    Falls 2005-03-29. On those dates NOAA now returns only wind data. NOAA
#    may have revised/removed them after Jim downloaded, or Jim's files may
#    come from a different NOAA product; this is not known.
#  - 36 Jim TAVG values have no counterpart in the API pull. 20 are days where
#    only TMAX or only TMIN exists: Jim's TAVG just repeats that one number
#    (what a spreadsheet AVERAGE does with one blank cell). This script
#    leaves TAVG blank on those days because (TMAX+TMIN)/2 needs both. The
#    other 16 are days with neither TMAX nor TMIN in the API (the 5 dates
#    above plus Klamath Falls 2014-12 and a few others).
#  - Oak Knoll 2026-09-20 was a provisional, still-changing day when Jim
#    downloaded; NOAA has since revised it (Jim: 93/62/44, API now 94/69/46
#    for TMAX/TAVG/TMIN).
#  - Oak Knoll 2023-12-31 is in the API but not in Jim's file.
# ============================================================

# Define aws bucket (klamath-sdm)
# weather_data_raw <- pins::board_s3(bucket = "klamath-sdm", region = "us-east-1", prefix = "weather/data-raw/")


# ---- 1. Settings --------------------------------------------------------

# Switches --------------------------------------------------------------
# TRUE  = clip each station to the date range of Jim's file (see above) so the
#         two data sets can be compared row for row.
# FALSE = use one common window (common_start to common_end below) for all
#         stations, e.g. to get the newest data through 2026-09-30.
match_jim_window <- TRUE
common_start <- as.Date("1996-01-01")
common_end   <- as.Date("2026-09-30")

# TRUE  = at Klamath Falls, replace NOAA's (rounded-up) 1998-2005 TAVG with the
#         exact (TMAX+TMIN)/2, as Jim did. FALSE = keep NOAA's value there, same
#         as the other airports (recommended: one consistent definition).
match_jim_kfalls_tavg <- FALSE

# Units. "standard" = degrees F, inches (matches Jim's files).
# "metric" = degrees C, mm. The Jim comparison in step 7 is only meaningful
# with "standard".
# NOTE: the data pull and the package datasets are metric (see "DECISION (units..." in the
# header). This script stays on "standard" only because Jim's files are in those units.
units <- "standard"

# Stations (GHCN-Daily station IDs, as listed on the NCEI "Past Weather" page).
# ID prefix tells you the network: "USW" = first-order / airport weather
# station, "USR" = RAWS (remote automated weather station).
# start / end = the range of the matching file from Jim (used when
# match_jim_window is TRUE).
windows <- tribble(
  ~station_id,   ~station_label,                      ~jim_file,                      ~start,                  ~end,
  "USW00094236", "Klamath Falls International Airport, OR", "Kfalls airport weather.csv",   as.Date("1960-01-01"), as.Date("2026-09-18"),
  "USW00024259", "Montague Siskiyou Airport, CA",           "MONTAGUE Yreka weather.csv",   as.Date("2001-01-01"), as.Date("2026-09-18"),
  "USR0000COAK", "Oak Knoll, CA (temperature only)",        "OAK KNOLL weather.csv",        as.Date("1988-12-30"), as.Date("2026-09-20"),
  "USW00024286", "Crescent City McNamara Airport, CA",      "CRESCENT CITY weather.csv",    as.Date("2000-09-01"), as.Date("2026-09-19")
)
if (!match_jim_window) {
  windows <- windows |> mutate(start = common_start, end = common_end)
}
stations <- windows$station_id

# Variables to request (the "dataTypes" parameter). Units below are what the
# API returns for units = "standard" (metric in brackets).
#   PRCP  precipitation, daily total           inches   (mm)
#   SNOW  snowfall, daily total                inches   (mm)
#   SNWD  snow depth on the ground             inches   (mm)
#   TAVG  average temperature                  deg F    (deg C)
#         NOAA publishes it only for part of the record at the airports; see
#         "WHY THIS SCRIPT..." above and step 5.
#   TMAX  maximum temperature                  deg F    (deg C)
#   TMIN  minimum temperature                  deg F    (deg C)
# Coverage differs by station: Oak Knoll reports only TAVG/TMAX/TMIN. Snow is
# nearly empty at Montague and Klamath Falls after 1997 but populated at
# Crescent City. Other variables are available from this API if needed (wind:
# AWND, WSF2, WSF5, WDF2, WDF5; see the readme linked above).
data_types <- c("PRCP",
                "SNOW",
                "SNWD",
                "TAVG",
                "TMAX",
                "TMIN")


# ---- 2. Request the data ------------------------------------------------

# One GET request covers every station and variable, over the widest window
# needed (the earliest start to the latest end of any station). The per-station
# clipping to each station's own window happens in step 4.
#
# Parameters:
#   dataset                = which NCEI dataset; "daily-summaries" is GHCN-Daily
#   stations               = comma-separated station IDs
#   dataTypes              = comma-separated variable codes (anything not
#                            listed is left out of the response)
#   startDate / endDate    = inclusive, YYYY-MM-DD
#   units                  = "standard" (deg F, inches) or "metric" (deg C, mm)
#   format                 = "csv" (also available: json)
#   includeAttributes      = adds a <VARIABLE>_ATTRIBUTES column per variable
#                            holding the quality/source flags (step 4)
#   includeStationName     = adds the NAME column
#   includeStationLocation = adds LATITUDE, LONGITUDE, ELEVATION columns
resp <- GET(
  "https://www.ncei.noaa.gov/access/services/data/v1",
  query = list(
    dataset                = "daily-summaries",
    stations               = paste(stations, collapse = ","),
    dataTypes              = paste(data_types, collapse = ","),
    startDate              = format(min(windows$start), "%Y-%m-%d"),
    endDate                = format(max(windows$end), "%Y-%m-%d"),
    units                  = units,
    format                 = "csv",
    includeAttributes      = "true",
    includeStationName     = "true",
    includeStationLocation = "true"
  ),
  timeout(180)   # give up after 3 minutes
)

# Stop with the HTTP error if NCEI rejected the request, so an error page is
# never read in as if it were data.
stop_for_status(resp)


# ---- 3. Read the response -----------------------------------------------

# The reply is CSV text. Every column is read as character so empty columns
# aren't guessed as logical; numbers are converted explicitly in step 4.
#
# `raw` is "wide": one row per station per day, one column per variable.
# Columns in `raw`:
#   STATION          GHCN station ID (e.g. USW00094236)
#   NAME             station name
#   LATITUDE         decimal degrees north
#   LONGITUDE        decimal degrees (negative = west)
#   ELEVATION        station elevation, metres above sea level
#   DATE             calendar day, YYYY-MM-DD (local day of observation)
#   <VARIABLE>       the value for that variable (e.g. TMAX); blank = no reading
#   <VARIABLE>_ATTRIBUTES  flags joined by commas: "measurement,quality,source"
#                    plus, for some variables, a 4th piece: observation time (hhmm).
#                    e.g. ",,N" = no measurement flag, passed quality checks, source N;
#                    ",,1," = same but source 1 (a 4th piece that is empty)
# A variable no requested station reported in the window is missing entirely.
raw <- read_csv(
  content(resp, as = "text", encoding = "UTF-8"),
  col_types = cols(.default = col_character())
)


# ---- 4. Reshape to one row per station, day and variable ----------------

# Repeat the same steps for each variable, then stack the pieces.
weather <- map_dfr(data_types, function(v) {

  # Skip a variable that never came back (no station reported it)
  if (!v %in% names(raw)) return(NULL)

  raw |>
    transmute(
      station_id   = STATION,
      station_name = NAME,
      lat          = as.numeric(LATITUDE),
      long         = as.numeric(LONGITUDE),
      elevation_m  = as.numeric(ELEVATION),
      date         = as.Date(DATE),
      parameter    = v,                                  # variable code, e.g. "TMAX"
      value        = as.numeric(.data[[v]]),             # this variable's value
      attributes   = .data[[paste0(v, "_ATTRIBUTES")]]   # this variable's flags
    ) |>
    filter(!is.na(value)) |>                             # drop days with no reading
    # split "M,Q,S" or "M,Q,S,hhmm" into four columns; fill = "right" leaves
    # obs_time NA for variables that have only three pieces
    separate(attributes, c("measurement_flag", "qc_flag", "source_flag", "obs_time"),
             sep = ",", fill = "right") |>
    # TRUE if NOAA's quality checks flagged this value
    mutate(qc_failed = !is.na(qc_flag) & qc_flag != "")
})

# Clip each station to its own window (Jim's date range, or the common window
# when match_jim_window is FALSE; see step 1).
weather <- weather |>
  left_join(select(windows, station_id, start, end), by = "station_id") |>
  filter(date >= start, date <= end) |>
  select(-start, -end)


# ---- 5. Fill in TAVG ----------------------------------------------------

# NOAA's TAVG is missing at the airports after mid-2005. Compute it as
# (TMAX + TMIN) / 2 for every day that has both, then use it only where NOAA
# has no TAVG (so NOAA's own value is never overwritten, except at Klamath
# Falls when match_jim_kfalls_tavg is TRUE). Computed rows are labelled in the
# value_source column so they can be told apart from NOAA's measured/published
# values. A computed value is marked qc_failed if either TMAX or TMIN failed
# NOAA's quality checks.
weather <- weather |> mutate(value_source = "NOAA")

# stations where the computed average replaces NOAA's TAVG even if it exists
tavg_always_computed <- if (match_jim_kfalls_tavg) "USW00094236" else character()

tavg_computed <- weather |>
  filter(parameter %in% c("TMAX", "TMIN")) |>
  select(station_id, station_name, lat, long, elevation_m, date, parameter, value, qc_failed) |>
  pivot_wider(names_from = parameter, values_from = c(value, qc_failed)) |>
  filter(!is.na(value_TMAX), !is.na(value_TMIN)) |>      # need both to compute
  transmute(
    station_id, station_name, lat, long, elevation_m, date,
    parameter        = "TAVG",
    value            = (value_TMAX + value_TMIN) / 2,
    measurement_flag = NA_character_,                     # flags only describe NOAA values
    qc_flag          = NA_character_,
    source_flag      = NA_character_,
    obs_time         = NA_character_,
    qc_failed        = qc_failed_TMAX | qc_failed_TMIN,
    value_source     = "computed (TMAX+TMIN)/2"
  )

# NOAA TAVG rows that stay (all of them, except at stations in tavg_always_computed)
weather <- weather |>
  filter(!(parameter == "TAVG" & station_id %in% tavg_always_computed))

# add computed TAVG only for station-days that do not have a TAVG now
weather <- bind_rows(
  weather,
  tavg_computed |>
    anti_join(filter(weather, parameter == "TAVG"), by = c("station_id", "date"))
) |>
  arrange(station_id, parameter, date)

# Columns in `weather` (the table to save):
#   station_id        GHCN station ID
#   station_name      station name
#   lat, long         station coordinates, decimal degrees (long negative = west)
#   elevation_m       station elevation, metres above sea level
#   date              calendar day of the observation
#   parameter         variable code (PRCP, SNOW, SNWD, TAVG, TMAX, TMIN)
#   value             the measurement, in the units chosen in step 1
#                     (standard: inches / deg F; metric: mm / deg C)
#   measurement_flag  how the value was measured/derived. Blank = nothing special.
#                     Common: T = trace amount (precip/snow, value is ~0),
#                     K = converted from knots, H = hourly-based temperature or
#                     precip reported 0 with precipitation noted,
#                     B/D = precip summed from 12-hr / 6-hr totals,
#                     W = wind direction converted from 16-point code.
#                     NA for computed TAVG.
#   qc_flag           quality-assurance result. BLANK = PASSED all checks.
#                     Letters = the check that failed: D duplicate, G gap,
#                     I internal consistency, K streak/repeated value,
#                     L multiday length, M megaconsistency, N naught,
#                     O climatological outlier, R lagged range, S spatial
#                     consistency, T temporal consistency, W too warm for snow,
#                     X outside bounds, Z flagged by Datzilla investigation.
#                     NA for computed TAVG (see qc_failed).
#   source_flag       the data source the value came from (one letter/number),
#                     e.g. A = ASOS real-time (since 2006), B = ASOS 2000-2005,
#                     W = WBAN/ASOS Summary of the Day (Integrated Surface Data),
#                     1 = CF6 daily climate summary from the National Weather
#                     Service, 0 = US Cooperative Summary of the Day,
#                     U = RAWS data (Oak Knoll), S = Global Summary of the Day.
#                     Full list: GHCN-Daily readme (SFLAG). NA for computed TAVG.
#   obs_time          time of observation as hhmm (e.g. "0800"). Only some
#                     variables carry it (such as PRCP); NA for the rest.
#   qc_failed         TRUE if qc_flag is not blank. Failed values are KEPT and
#                     flagged, not deleted - decide in processing whether to drop.
#                     For computed TAVG: TRUE if TMAX or TMIN failed.
#   value_source      "NOAA" = value as published by NOAA;
#                     "computed (TMAX+TMIN)/2" = TAVG filled in by this script
#                     because NOAA has none for that day (see step 5).


# ---- 6. Check what came back --------------------------------------------

# One row per station and variable: number of days with data, first and last
# date, how many values failed quality checks, and how many are computed
# (TAVG only). Shows each station's gaps (e.g. Oak Knoll should have only
# TAVG/TMAX/TMIN; NOAA's airport TAVG ends mid-2005, so computed TAVG takes over).
weather |>
  group_by(station_name, parameter) |>
  summarise(n_days = n(),
            first = min(date),
            last = max(date),
            n_qc_failed = sum(qc_failed),
            n_computed = sum(value_source != "NOAA"),
            .groups = "drop") |>
  print(n = Inf)

# Save (switched off while this is being compared with Jim's data)
# dir.create("data-raw/weather-data", showWarnings = FALSE)
# write_csv(weather, "data-raw/weather-data/ncei_daily_weather.csv")

# Upload to the aws bucket once it is set up (see top of script)
# pins::pin_write(weather_data_raw, weather, name = "ncei_daily_weather", type = "csv")


# ---- 7. Compare with Jim's data -----------------------------------------

# Reads Jim's four csv files, puts them in the same long shape as `weather`,
# and counts, per station and variable, how many station-days:
#   equal      both have a value and they match
#   differ     both have a value and they do not match
#   jim_only   only Jim's file has a value
#   api_only   only the API pull has a value
# Only meaningful with units = "standard" (Jim's files are deg F / inches).
# The files have M/D/YYYY dates and blank cells for missing values.

jim_dir <- "data-raw/jim_weather"

if (units == "standard" && dir.exists(jim_dir)) {

  jim <- map_dfr(seq_len(nrow(windows)), function(i) {
    read_csv(file.path(jim_dir, windows$jim_file[i]),
             col_types = cols(.default = col_character())) |>
      mutate(DATE = as.Date(DATE, "%m/%d/%Y"))
  }) |>
    # the Oak Knoll file has no PRCP/SNOW/SNWD columns
    pivot_longer(any_of(data_types), names_to = "parameter", values_to = "jim_value") |>
    transmute(station_id = STATION, date = DATE, parameter,
              jim_value = suppressWarnings(as.numeric(jim_value))) |>
    filter(!is.na(jim_value))

  comparison <- full_join(
    jim,
    weather |> select(station_id, date, parameter, api_value = value, value_source),
    by = c("station_id", "date", "parameter")
  ) |>
    mutate(status = case_when(
      !is.na(jim_value) &  is.na(api_value) ~ "jim_only",
       is.na(jim_value) & !is.na(api_value) ~ "api_only",
      abs(jim_value - api_value) < 0.005    ~ "equal",
      TRUE                                  ~ "differ"
    ))

  comparison |>
    count(station_id, parameter, status) |>
    pivot_wider(names_from = status, values_from = n, values_fill = 0) |>
    print(n = Inf)

  # Everything that is not an exact match, for looking at individual days:
  not_matching <- comparison |> filter(status != "equal") |> arrange(station_id, parameter, date)
}
