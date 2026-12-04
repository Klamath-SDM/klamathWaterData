library(dplyr)
library(dataRetrieval)
library(tidyr)
library(purrr)

# the goal of this script is to pull pH data from different sources.

# Standardized pull window - matches lake-levels/flow/teacup-diagram pulls.
start_date <- as.Date("1996-01-01")
end_date   <- as.Date("2025-12-31")

### WQX data pull -----
#### ph data pull----
huc_code <- "180102" # huc code for Klamath basin

# DO data
wqx_ph_data <- readWQPdata(huc = huc_code,
                           characteristicName = "pH",
                           startDateLo = start_date,
                           startDateHi = end_date)

# gage data - this gage data pull can serve other parameters since it covers
# all sites with this huc code (Klamath basin); matches flow-data-pull.R and
# temperature-data-pull.R's own wqx_gage_data pulls. Pulled here directly
# rather than assumed to already exist from one of those other scripts
# having run first in the same session (ph-process-data.R depends on this).
wqx_gage_data <- whatWQPsites(huc = huc_code)

### USGS data pull -----
#### pH data pull----

# Define Klamath Basin HUC-8 codes (split into two groups)
klamath_hucs_1 <- c("18010201", "18010202", "18010203", "18010204",
                    "18010205", "18010206", "18010207", "18010208",
                    "18010209", "18010210")  # First 10 HUC-8 codes

klamath_hucs_2 <- c("18010211", "18010212")  # Remaining HUC-8 codes

# Retrieve sites for each batch - filtered to sites that actually report pH
# (parameterCd) up front, same rationale as do-data-pull.R: without this
# filter these two calls return every USGS site of any kind in these 12
# HUC8s, most with no pH data at all, and the per-site pull below would
# waste a network round-trip on each one.
# --- original NWIS site list - kept commented out to compare outcomes ---
# klamath_sites_1 <- whatNWISsites(huc = klamath_hucs_1, parameterCd = "00400")
# klamath_sites_2 <- whatNWISsites(huc = klamath_hucs_2, parameterCd = "00400")
#
# # Combine both datasets
# klamath_sites <- bind_rows(klamath_sites_1, klamath_sites_2)
#
# # Extract unique site numbers
# usgs_gages <- unique(klamath_sites$site_no)

# --- New USGS Water Data API (read_waterdata_ts_meta), same approach as do-data-pull.R ---
klamath_sites_1 <- read_waterdata_ts_meta(hydrologic_unit_code = klamath_hucs_1, parameter_code = "00400") |>
  sf::st_transform(4326) |>
  mutate(dec_long_va = sf::st_coordinates(geometry)[, 1],
         dec_lat_va  = sf::st_coordinates(geometry)[, 2]) |>
  sf::st_drop_geometry()

klamath_sites_2 <- read_waterdata_ts_meta(hydrologic_unit_code = klamath_hucs_2, parameter_code = "00400") |>
  sf::st_transform(4326) |>
  mutate(dec_long_va = sf::st_coordinates(geometry)[, 1],
         dec_lat_va  = sf::st_coordinates(geometry)[, 2]) |>
  sf::st_drop_geometry()

# Combine both datasets
klamath_sites <- bind_rows(klamath_sites_1, klamath_sites_2)

# Extract unique site ids (already in "USGS-########" format)
usgs_gages <- unique(klamath_sites$monitoring_location_id)

# View first few gages
head(usgs_gages)

# Define parameters
parameterCd <- "00400"  # pH
statCd <- c("00001", "00002", "00003")  # Min, Max, Mean pH

# Pull DV data in batches of ~50 sites per request (same batching as
# do-data-pull.R).
ph_site_batches <- split(usgs_gages, ceiling(seq_along(usgs_gages) / 50))

# --- original NWIS pull (readNWISdv) - kept commented out to compare outcomes ---
# all_ph_data <- map(ph_site_batches, function(batch) {
#   message("Pulling pH data for ", length(batch), " sites...")
#   tryCatch(
#     readNWISdv(
#       siteNumbers = batch,
#       parameterCd = parameterCd,
#       statCd = statCd,
#       startDate = start_date,
#       endDate = end_date
#     ),
#     error = function(e) { message("  batch failed: ", conditionMessage(e)); NULL }
#   )
# })
#
# # Combine all gage data into one dataframe
# usgs_ph_data <- bind_rows(all_ph_data) |>
#   mutate(gage_id = site_no)

# --- New USGS Water Data API (read_waterdata_daily) ---
all_ph_data <- map(ph_site_batches, function(batch) {
  message("Pulling pH data for ", length(batch), " sites...")
  tryCatch(
    read_waterdata_daily(
      monitoring_location_id = batch,
      parameter_code = parameterCd,
      statistic_id = statCd,
      time = paste(start_date, end_date, sep = "/"),
      skipGeometry = TRUE
    ),
    error = function(e) { message("  batch failed: ", conditionMessage(e)); NULL }
  )
})

# Combine all batches and reshape (long -> wide, one value + quality-code column
# per statistic) to the NWIS column names that ph-process-data.R uses
# (agency_cd, site_no, date, x_00400_00001, x_00400_00001_cd, ...), so the
# processing script is unchanged. The new API only returns "Approved" /
# "Provisional" for the quality code (NWIS: A/P plus flags). date_time and tz_cd
# are NWIS-only columns that ph-process-data.R drops, so they are added empty.
#
# A few sites (e.g. 422820122032100) have several time series per day, one per
# sublocation (Upper / Middle / Lower, "30 cm from top", ...). NWIS spread these
# into separate columns (x_upper_00400_00001, ...), so the sublocation (from the
# ts_meta site lists above, joined by time_series_id) goes into the column name
# here too. Without it these rows are duplicates and pivot_wider() makes list-cols.
ts_sublocations <- bind_rows(klamath_sites_1, klamath_sites_2) |>
  distinct(time_series_id, sublocation_identifier)

#
# Sublocation series are normally excluded from ph_data (they land in their own
# columns, which ph-process-data.R drops - same as the old NWIS behavior). The
# exception is a gage whose ONLY pH series is a sublocation: 11530500 (Klamath R
# nr Klamath CA) has just "AUX AT TURWAR" for 2002-07-11 to 2003-11-30, and the
# old NWIS pull returned it as the gage's main column, so the package has those
# rows. For these gages the sublocation is blanked so the series is treated as
# the gage's main series. (The other gages with sublocation-only pH series -
# 422039121513700, 422620122004300 [30 cm from top/bottom] and 422820122032100
# [Upper/Middle/Lower] - were not in the package and stay excluded.)
ph_keep_sublocation_gages <- "11530500"

usgs_ph_data <- bind_rows(all_ph_data) |>
  left_join(ts_sublocations, by = "time_series_id") |>
  mutate(sublocation_identifier = if_else(
           stringr::str_remove(monitoring_location_id, "^USGS-") %in% ph_keep_sublocation_gages,
           NA_character_, sublocation_identifier)) |>
  mutate(agency_cd = "USGS",
         site_no   = stringr::str_remove(monitoring_location_id, "^USGS-"),
         date      = as.Date(time),
         stat_col  = paste0("x_",
                            ifelse(is.na(sublocation_identifier), "",
                                   paste0(gsub("[^a-z0-9]+", "_", tolower(sublocation_identifier)), "_")),
                            parameter_code, "_", statistic_id)) |>
  select(agency_cd, site_no, date, stat_col, value, approval_status) |>
  pivot_wider(names_from = stat_col,
              values_from = c(value, approval_status),
              names_glue = "{stat_col}{ifelse(.value == 'approval_status', '_cd', '')}") |>
  mutate(date_time = as.POSIXct(NA), tz_cd = NA_character_,
         gage_id = site_no) |>
  arrange(site_no, date)

# View the data
glimpse(usgs_ph_data)


#### gage data pull----
# --- original NWIS pull - kept commented out to compare outcomes ---
# usgs_gage_ph_data <- readNWISsite(usgs_gages)

# --- New USGS Water Data API (same approach as do-data-pull.R) ---
# usgs_gages are already "USGS-########". Geometry is kept because the new
# service has no lat/long columns - coordinates are extracted from it, then
# geometry is dropped. Columns renamed to the NWIS names ph-process-data.R uses.
site_batches <- split(usgs_gages, ceiling(seq_along(usgs_gages) / 50))

usgs_gage_ph_data <- bind_rows(lapply(site_batches, function(batch) {
  read_waterdata_monitoring_location(monitoring_location_id = batch)
})) |>
  sf::st_transform(4326) |>
  mutate(dec_long_va = sf::st_coordinates(geometry)[, 1],
         dec_lat_va  = sf::st_coordinates(geometry)[, 2]) |>
  sf::st_drop_geometry() |>
  rename(agency_cd  = agency_code,
         site_no    = monitoring_location_number,
         station_nm = monitoring_location_name,
         huc_cd     = hydrologic_unit_code) |>
  # new API returns the 12-digit HUC; NWIS uses the 8-digit HUC
  mutate(huc_cd = substr(huc_cd, 1, 8))
