library(tidyverse)
library(dataRetrieval)
library(purrr)
library(pins)

# the goal of this script is to pull dissolved oxygen data from different sources. Pulling last 10 years of data

# Define aws bucket (klamath-sdm) - previous approach was to pull raw data and save into aws bucket. uncomment lines
# wq_data_raw <- pins::board_s3(bucket = "klamath-sdm", region = "us-east-1", prefix = "water_quality/data-raw/")

# Standardized pull window - matches lake-levels/flow/teacup-diagram pulls.
start_date <- as.Date("1995-01-01")
end_date   <- as.Date("2026-09-30")

### WQX data pull -----
#### do data pull----
huc_code <- "180102" # huc code for Klamath basin

# DO data
wqx_do_data <- readWQPdata(huc = huc_code,
                             characteristicName = "Dissolved oxygen (DO)",
                             startDateLo = start_date,
                             startDateHi = end_date)

# gage data - this gage data pull can serve other parameters since it covers
# all sites with this huc code (Klamath basin); matches flow-data-pull.R and
# temperature-data-pull.R's own wqx_gage_data pulls. Pulled here directly
# rather than assumed to already exist from one of those other scripts
# having run first in the same session (do-process-data.R depends on this).
wqx_gage_data <- whatWQPsites(huc = huc_code)

### USGS data pull -----
#### do data pull----

# Define Klamath Basin HUC-8 codes (split into two groups)
klamath_hucs_1 <- c("18010201", "18010202", "18010203", "18010204",
                    "18010205", "18010206", "18010207", "18010208",
                    "18010209", "18010210")  # First 10 HUC-8 codes

klamath_hucs_2 <- c("18010211", "18010212")  # Remaining HUC-8 codes

# Retrieve sites for each batch - filtered to sites that actually report
# dissolved oxygen (parameterCd) up front. Without this filter these two
# calls return every USGS site of any kind in these 12 HUC8s (~2,824 sites,
# most with no DO data at all), and the per-site pull below would waste a
# network round-trip on each one; filtering drops that to ~466 sites.
klamath_sites_1 <- read_waterdata_ts_meta(hydrologic_unit_code = klamath_hucs_1, parameter_code = "00300") |>
  sf::st_transform(4326) |>
  mutate(dec_long_va = sf::st_coordinates(geometry)[, 1],
         dec_lat_va  = sf::st_coordinates(geometry)[, 2]) |>
  st_drop_geometry()

klamath_sites_2 <- read_waterdata_ts_meta(hydrologic_unit_code = klamath_hucs_2, parameter_code = "00300") |>
  sf::st_transform(4326) |>
  mutate(dec_long_va = sf::st_coordinates(geometry)[, 1],
         dec_lat_va  = sf::st_coordinates(geometry)[, 2]) |>
  st_drop_geometry()

# Combine both datasets
klamath_sites <- bind_rows(klamath_sites_1, klamath_sites_2)

# Extract unique site numbers
usgs_gages <- unique(klamath_sites$monitoring_location_id)

# View first few gages
head(usgs_gages)

# Define parameters
parameterCd <- "00300"  # Dissolved Oxygen
statCd <- c("00001", "00002", "00003")  # Min, Max, Mean DO

# Pull DV data in batches rather than one site at a time - readNWISdv()
# accepts multiple site numbers per call, and NWIS's dv service handles a
# comma-joined site list in a single request. This replaces one network
# round-trip per site (up to ~466 of them) with one per ~50 sites, matching
# the batch size already used for the gage metadata pull below.
do_site_batches <- split(usgs_gages, ceiling(seq_along(usgs_gages) / 50))

all_do_data <- map(do_site_batches, function(batch) {
  message("Pulling DO data for ", length(batch), " sites...")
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

# MULTI-DEPTH GAGES ---------------------------------------------------------
# Three gages only have multi-depth DO series (every series is a sublocation,
# there is no single "main" series), so the new API returns one series per depth
# for the same gage/date/statistic. All depths are pulled and kept:
#   - gage_id gets a "-depth1", "-depth2", ... suffix so that a depth is never
#     silently stacked on top of another one (duplicate gage/date/statistic rows)
#     if someone filters do_data by the plain gage number and forgets there are
#     several depths.
#   - measurement_depth holds the depth label exactly as USGS describes it
#     (e.g. "30 cm from top", "Upper"). It is NA for gages with a single,
#     unlabeled series (and for every WQX gage).
# The depth number order is fixed in the table below (not alphabetical) so the
# suffixes stay stable between pulls. The package documents these gages in
# do_data and do_gage. The API has no numeric depth for Upper/Middle/Lower at
# Fish Banks West, only these labels.
#   - 422039121513700 Upper Klamath Lake - Rattlesnake Point Fish Cage
#   - 422620122004300 Upper Klamath Lake - Mid-North Fish Cage
#       depth1 = "30 cm from top" (the series the old NWIS pull returned),
#       depth2 = "30 cm from bottom"
#   - 422820122032100 Fish Banks West - FBW (NEW gage, not in earlier do_data)
#       depth1 = "Upper", depth2 = "Middle" (2015 only), depth3 = "Lower"
do_depth_order <- tribble(
  ~site_id,          ~sublocation_identifier, ~depth_n,
  "422039121513700", "30 cm from top",        1,
  "422039121513700", "30 cm from bottom",     2,
  "422620122004300", "30 cm from top",        1,
  "422620122004300", "30 cm from bottom",     2,
  "422820122032100", "Upper",                 1,
  "422820122032100", "Middle",                2,
  "422820122032100", "Lower",                 3
)

# Combine all gage data into one dataframe
usgs_do_data <- bind_rows(all_do_data) |>
  left_join(
    klamath_sites |> distinct(time_series_id, sublocation_identifier),
    by = "time_series_id") |>
  mutate(site_id = stringr::str_extract(monitoring_location_id, "\\d+"))

# Not a depth: 11530500 (Klamath R nr Klamath CA) has a single DO series whose
# sublocation label is "AUX AT TURWAR" (an auxiliary sensor, not a depth). The
# old NWIS pull returned it as the gage's main series, so the label is blanked
# and the gage keeps measurement_depth = NA (same handling as ph-data-pull.R).
do_non_depth_sublocation_gages <- "11530500"
usgs_do_data <- usgs_do_data |>
  mutate(sublocation_identifier = if_else(
    site_id %in% do_non_depth_sublocation_gages, NA_character_, sublocation_identifier))

# Safety check: any gage with more than one depth in the pull must be listed in
# do_depth_order, otherwise its depths would pile up as duplicate rows.
multi_depth_found <- usgs_do_data |>
  filter(!is.na(sublocation_identifier)) |>
  distinct(site_id, sublocation_identifier) |>
  group_by(site_id) |>
  filter(n() > 1) |>
  ungroup()
unlisted_depths <- anti_join(multi_depth_found, do_depth_order,
                             by = c("site_id", "sublocation_identifier"))
if (nrow(unlisted_depths) > 0) {
  stop("Multi-depth DO gage(s)/depth(s) not in do_depth_order - add them: ",
       paste(unlisted_depths$site_id, unlisted_depths$sublocation_identifier,
             sep = " / ", collapse = "; "))
}

usgs_do_data <- usgs_do_data |>
  left_join(do_depth_order, by = c("site_id", "sublocation_identifier")) |>
  mutate(gage_id = if_else(is.na(depth_n), site_id,
                           paste0(site_id, "-depth", depth_n)),
         measurement_depth = sublocation_identifier) |>
  select(-site_id, -sublocation_identifier, -depth_n)

# View the data
glimpse(usgs_do_data)


#### gage data pull----
# Split site numbers into groups of 50
site_batches <- split(usgs_gages, ceiling(seq_along(usgs_gages) / 50))

# New USGS Water Data API. usgs_gages already come from monitoring_location_id
# (already in "USGS-########" format), so no prefix needs to be added.
# Geometry is kept because the new service has no lat/long columns - the
# coordinates are extracted from it, then geometry is dropped. Columns are
# renamed to the NWIS names do-process-data.R uses (site_no, station_nm,
# dec_lat_va, dec_long_va, huc_cd) so the rest of the pipeline is unchanged.
usgs_gage_do_data <- bind_rows(lapply(site_batches, function(batch) {
  read_waterdata_monitoring_location(monitoring_location_id = batch)
})) |>
  sf::st_transform(4326) |>
  mutate(dec_long_va = sf::st_coordinates(geometry)[, 1],
         dec_lat_va  = sf::st_coordinates(geometry)[, 2]) |>
  sf::st_drop_geometry() |>
  rename(site_no    = monitoring_location_number,
         station_nm = monitoring_location_name,
         huc_cd     = hydrologic_unit_code)


##### save raw data into aws bucket water-quality/data-raw/
### WQX
# do data
# wq_data_raw |> pins::pin_write(wqx_do_data,
#                                type = "csv",
#                                title = "wqx_do")
#
# ### USGS
# # do data
# wq_data_raw |> pins::pin_write(usgs_do_data,
#                                type = "csv",
#                                title = "usgs_do")
# # gage do data
# wq_data_raw |> pins::pin_write(usgs_gage_do_data,
#                                type = "csv",
#                                title = "usgs_gage_do")

