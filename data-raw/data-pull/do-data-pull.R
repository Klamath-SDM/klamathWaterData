library(tidyverse)
library(dataRetrieval)
library(purrr)
library(pins)

# the goal of this script is to pull dissolved oxygen data from different sources. Pulling last 10 years of data

# Define aws bucket (klamath-sdm) - previous approach was to pull raw data and save into aws bucket. uncomment lines
# wq_data_raw <- pins::board_s3(bucket = "klamath-sdm", region = "us-east-1", prefix = "water_quality/data-raw/")

# Standardized pull window - matches lake-levels/flow/teacup-diagram pulls.
start_date <- as.Date("1995-01-01")
end_date   <- as.Date("2025-12-31")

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
# wqx_gage_data <- whatWQPsites(huc = huc_code)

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

# Three gages only have multi-depth DO series (every series is a sublocation,
# there is no single "main" series), so the new API returns one row per depth
# for the same gage/date/statistic. do_data has no depth column, so keep ONE
# depth per gage rather than stacking duplicate rows:
#   - 422039121513700 (Upper Klamath Lake - Rattlesnake Point Fish Cage) and
#     422620122004300 (Upper Klamath Lake - Mid-North Fish Cage): "30 cm from
#     top". This is the series the old NWIS pull returned, so it reproduces the
#     rows already in the package (do_data).
#   - 422820122032100 (Fish Banks West - FBW): "Upper". NEW gage - it was not
#     in the package's do_data before (it only shows up with the new Water Data
#     API pull plus the name fix in do-process-data.R).
# Other depths that are available from the API but NOT pulled here:
#   - fish cage gages: "30 cm from bottom"
#   - Fish Banks West: "Middle" (2015 only) and "Lower"
# To use them, change this table (or add a depth column to do_data).
do_depth_keep <- tribble(
  ~gage_id,          ~sublocation_identifier,
  "422039121513700", "30 cm from top",
  "422620122004300", "30 cm from top",
  "422820122032100", "Upper"
)

# Combine all gage data into one dataframe
usgs_do_data <- bind_rows(all_do_data) |>
  left_join(
    klamath_sites |> distinct(time_series_id, sublocation_identifier),
    by = "time_series_id") |>
  mutate(gage_id = stringr::str_extract(monitoring_location_id, "\\d+")) |>
  filter(!gage_id %in% do_depth_keep$gage_id |
           paste(gage_id, sublocation_identifier) %in%
           paste(do_depth_keep$gage_id, do_depth_keep$sublocation_identifier)) |>
  select(-sublocation_identifier)

# View the data
glimpse(usgs_do_data)


#### gage data pull----
# usgs_gage_do_data <- readNWISsite(usgs_gages)
# Split site numbers into groups of 50
site_batches <- split(usgs_gages, ceiling(seq_along(usgs_gages) / 50))

# Read metadata batch-by-batch
# (old NWIS version, being decommissioned)
# usgs_gage_do_data <- bind_rows(lapply(site_batches, readNWISsite))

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

