library(tidyverse)
library(dplyr)
library(dataRetrieval)
library(tidyr)
library(purrr)
library(pins)

# the goal of this script is to pull Lake water surface elevation data from different sources. Pulling 1996-2025 data

#  USGS data ----
# Standardized pull window - every source below uses this same start/end date.
start_date <- as.Date("1995-01-01")
end_date   <- as.Date("2025-12-31")

#### usgs lake water surface data ----
# --- original NWIS pull (readNWISdv) - kept commented out to compare outcomes ---
# ukl_levels_1 <- dataRetrieval::readNWISdv(11505900, parameterCd = "72275", start_date , end_date)
#
# ukl_levels_2 <- dataRetrieval::readNWISdv(11504300, parameterCd = "72275", start_date , end_date)
#
# ukl_levels_3 <- dataRetrieval::readNWISdv(11505800, parameterCd = "72275", start_date , end_date)
#
# ukl_levels_4 <- dataRetrieval::readNWISdv(11507001, parameterCd = "72275", start_date , end_date)
#
# water_level_data <- bind_rows(ukl_levels_1, ukl_levels_2, ukl_levels_3, ukl_levels_4)

# --- New USGS Water Data API (read_waterdata_daily) ---
# Only 4 gages, so a single request is enough (no batching needed). Site ids need
# the "USGS-" prefix, dates go in one `time` argument as "start/end", and
# skipGeometry = TRUE returns a plain data frame. Reshaped to the NWIS column
# names that lake-level-process-data.R uses (agency_cd, site_no, date,
# x_72275_00003, x_72275_00003_cd), so the processing script is unchanged.
usgs_gages <- c("11505900", "11504300", "11505800", "11507001")

water_level_data <- dataRetrieval::read_waterdata_daily(
  monitoring_location_id = paste0("USGS-", usgs_gages),
  parameter_code = "72275",
  statistic_id = "00003",   # daily mean (NWIS default statCd)
  time = paste(start_date, end_date, sep = "/"),
  skipGeometry = TRUE) |>
  transmute(
    agency_cd = "USGS",
    site_no = str_remove(monitoring_location_id, "^USGS-"),
    date = as.Date(time),
    x_72275_00003 = as.numeric(value),    # daily mean lake surface elevation
    x_72275_00003_cd = approval_status    # new API gives "Approved"/"Provisional" words (NWIS: A/P)
  ) |>
  arrange(site_no, date) |>
  glimpse()


#### gage data ----
# --- original NWIS pull - kept commented out to compare outcomes ---
# water_level_gage_data <- readNWISsite(usgs_gages)

# --- New USGS Water Data API ---
# usgs_gages are bare site numbers here, so the "USGS-" prefix is added. Geometry
# is kept because the new service has no lat/long columns - coordinates are
# extracted from it, then geometry is dropped. Columns renamed to the NWIS names
# used by lake-level-process-data.R (agency_cd, site_no, station_nm, dec_lat_va,
# dec_long_va, huc_cd).
water_level_gage_data <- dataRetrieval::read_waterdata_monitoring_location(
  monitoring_location_id = paste0("USGS-", usgs_gages)) |>
  sf::st_transform(4326) |>
  mutate(dec_long_va = sf::st_coordinates(geometry)[, 1],
         dec_lat_va  = sf::st_coordinates(geometry)[, 2]) |>
  sf::st_drop_geometry() |>
  rename(agency_cd  = agency_code,
         site_no    = monitoring_location_number,
         station_nm = monitoring_location_name,
         huc_cd     = hydrologic_unit_code) |>
  # new API returns the 12-digit HUC; NWIS (and the processing script's huc8
  # column) use the 8-digit HUC
  mutate(huc_cd = substr(huc_cd, 1, 8))


#  USBR data----
## USBR Hydromet - gages missing from water_level_data ----
# Gerber Reservoir, Malone Reservoir, Tule Lake Sump 1A/1B, Clear Lake West
# Lobe (CLK), and Clear Lake East Lobe (LRS) are all on the "teacup diagram"
# (teacup-diagram-data-pull.R). CLK and LRS were previously pulled via the
# USBR RISE API's result/download CSV endpoint - replaced here with the same
# USBR Hydromet archive (webarccsv.pl) mechanism teacup-diagram-data-pull.R
# uses, for consistency with the other Hydromet-sourced gages. This also
# drops the RISE download's UTC-to-Pacific date conversion entirely: that
# conversion was wrong for LRS's fixed-UTC-hour daily value (it silently
# shifted every winter/PST-season reading back one calendar day, and
# duplicated/skipped a date each year at the DST transition). Hydromet's own
# archive parses dates as plain calendar dates (see mdy() in
# parse_webarccsv()), so this class of bug doesn't exist here.
source("data-raw/data-pull/data-pull-helper-functions.R")

# Pulled live rather than hand-transcribed, so coordinates stay accurate and
# reproducible if a station's location record is ever corrected upstream.
rise_klamath_locations <- fetch_rise_klamath_locations()

usbr_hydromet_elev_stations <- tribble(
  ~site,   ~parameter, ~label,
  "GER",   "FB",       "Gerber Reservoir - Forebay Elevation (ft)",
  "MAL",   "GD",       "Malone Reservoir - Gage Height (ft)",
  "TULC",  "FB",       "Tule Lake Sump 1A - Forebay Elevation (ft)",
  "TULC2", "FB",       "Tule Lake Sump 1B - Forebay Elevation (ft)",
  "CLK",   "FB",       "Clear Lake West Lobe - Forebay Elevation (ft)",
  "LRS",   "FD",       "Clear Lake East Lobe - Forebay Elevation (ft)"
) |>
  left_join(rise_klamath_locations, by = "site")

usbr_hydromet_elev_raw <- fetch_usbr_batch(
  usbr_hydromet_elev_stations,
  start_date = start_date,
  end_date   = end_date
)
# raw Hydromet export, split by sump
hydromet_email <- read_excel(
  "data-raw/raw-tule-lake-level-data/tule-lake/Tule lake elevations_Hydromet_2021_topresent.xlsx",
  col_types = c("date", "numeric", "numeric")
) |>
  rename(date = DATE, TULC = `TULC FB sump 1a`, TULC2 = `TULC2 FB sump 1b`) |>
  mutate(date = as.Date(date),
         parameter = "FB") |>
  pivot_longer(c(TULC, TULC2), names_to = "site", values_to = "value") |>
  filter(!is.na(value)) |>
  mutate(label = case_when(site == "TULC" ~ "Tule Lake Sump 1A - Forebay Elevation (ft)",
                           site == "TULC2" ~ "Tule Lake Sump 1B - Forebay Elevation (ft)"),
         latitude = case_when(site == "TULC" ~ 41.87862,
                              site == "TULC2" ~ 41.85328),
         longitude = case_when(site == "TULC" ~ -121.5453,
                               site == "TULC2" ~ -121.4925))

usbr_hydromet_elev_raw_combined <- bind_rows(usbr_hydromet_elev_raw, hydromet_email)

##### save raw data into aws bucket water-quality/data-raw/

### USGS
# lake surface elevation data
# wq_data_raw |> pins::pin_write(water_level_data,
#                                type = "csv",
#                                title = "water_level_data")
# # gage data
# wq_data_raw |> pins::pin_write(water_level_gage_data,
#                                type = "csv",
#                                title = "water_level_gage_data")
