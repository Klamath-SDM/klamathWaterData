# Skinner refuge sonde data processing: Tule Lake (GitHub issue #81)
#
# Purpose
#   Turn the readings from continuous-sonde-data-pull.R into two package datasets:
#     continuous_sonde_data  one row per site / timestamp / parameter
#     continuous_sonde_gage  one row per sonde site
#   These are kept separate from temperature_data, do_data and ph_data so the
#   sub-daily readings are preserved. Nothing is re-pulled from USGS or WQX.
#
# Run from the package root:
#   source("data-raw/processing-scripts/skinner-process-data.R")
#
# Column layout
#   The first columns of each table have the same names, order and types as
#   do_data and do_gage, so the tables can be combined with bind_rows(). Columns
#   that only these data need (time, notes) come after.
#
# Rules applied (documented in the `notes` column where they affect a reading)
#   - Only continuous sonde readings are used; discrete spot readings are left
#     out.
#   - Every continuous reading is kept, at the interval it was recorded (hourly
#     or every 30 minutes). Nothing is summarised by day.
#   - Negative dissolved oxygen is set to 0.
#   - Days with readings in fewer than 24 different hours are flagged as partial
#     days (deployment or retrieval days, and gaps).
#   - Dissolved oxygen and pH at TLNWR1a_DH are flagged for possible biofouling.
#     They are not removed or corrected.
#   - TLNWR1a_LRI on 2025-09-10 09:00 has readings at two depths. Both are kept;
#     `measurement_depth` tells them apart. Still to be confirmed with Skinner.
#
# Publication of these data still needs to be confirmed with Megan Skinner.

library(tidyverse)
library(sf)
library(rivermile) # for klamath_hucs

# creates skinner_wq_data and skinner_gage_data
source("data-raw/data-pull/continuous-sonde-data-pull.R")

# lookup tables -----------------------------------------------------------

site_names <- tribble(
  ~gage_id,       ~gage_name,
  "TLNWR1a_DH",   "tule lake 1a donut hole",
  "TLNWR1a_LRI",  "tule lake 1a lost river inflow"
)

# units follow the workbook's "Metadata" tab, written the same way as in the
# other package datasets
parameters <- tribble(
  ~variable_name,     ~unit,
  "temperature",      "celsius",
  "pH",               "std unit",
  "dissolved oxygen", "mg/L"
)

# data table --------------------------------------------------------------

continuous <- skinner_wq_data |>
  filter(type == "continuous")

# number of different hours with a reading, per site and day. Counting hours
# rather than readings works for both hourly and 30-minute deployments
hours_per_day <- continuous |>
  mutate(hour = str_sub(time, 1, 2)) |>
  group_by(site_id, date) |>
  summarise(n_hours = n_distinct(hour), .groups = "drop")

continuous_sonde_data <- continuous |>
  left_join(hours_per_day, by = c("site_id", "date")) |>
  mutate(
    # one column per type of note, combined into `notes` below
    note_partial = if_else(n_hours < 24,
                           paste0("partial day: ", n_hours, " of 24 hours"),
                           NA_character_),
    note_fouling = if_else(site_id == "TLNWR1a_DH" &
                             variable_name %in% c("dissolved oxygen", "pH"),
                           "possible biofouling", NA_character_),
    note_negative = if_else(variable_name == "dissolved oxygen" & value < 0,
                            "negative reading set to 0", NA_character_),
    # comments typed into the workbook, e.g. "New sonde", "Reference check"
    note_field = notes,
    # the note above is built first, while the negative value is still there
    value = if_else(variable_name == "dissolved oxygen" & value < 0, 0, value)
  ) |>
  select(-notes, -unit, -type) |>
  unite("notes", note_partial, note_fouling, note_negative, note_field,
        sep = "; ", na.rm = TRUE) |>
  mutate(notes = na_if(notes, ""),
         location = "tule lake") |>
  rename(gage_id = site_id) |>
  mutate(
    # every row is a single reading, not a daily summary
    statistic = "instantaneous",
    # sonde depth for this reading. Stored as text, as in do_data
    measurement_depth = if_else(is.na(depth), NA_character_,
                                paste(depth, "m"))
  ) |>
  left_join(site_names, by = "gage_id") |>
  left_join(parameters, by = "variable_name") |>
  # sort before selecting, while depth is still a number
  arrange(gage_id, date, time, variable_name, depth) |>
  # same order as do_data, then the columns specific to these data
  select(location, gage_name, gage_id, variable_name, value, unit, statistic,
         date, measurement_depth,
         time, notes)

# site table --------------------------------------------------------------

# only the sites that have continuous readings
continuous_sonde_gage <- skinner_gage_data |>
  rename(gage_id = site_id) |>
  filter(gage_id %in% continuous_sonde_data$gage_id) |>
  left_join(site_names, by = "gage_id") |>
  # huc8 from a point-in-polygon join, as in temperature-process-data.R
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) |>
  st_join(klamath_hucs |> st_transform(4326), join = st_intersects) |>
  st_drop_geometry() |>
  mutate(location = "tule lake",
         agency = str_to_lower(agency),
         river_mile = NA_real_, # lake sites, not on a river
         huc8 = as.character(huc8), # text, as in do_gage
         measurement_depth = NA_character_) |> # depth varies, see data table
  # same order as do_gage
  select(location, gage_name, gage_id, agency, latitude, longitude,
         river_mile, huc8, measurement_depth)

# checks ------------------------------------------------------------------

# stop before saving if a site or parameter did not match the lookup tables
stopifnot(
  !anyNA(continuous_sonde_data$gage_name),
  !anyNA(continuous_sonde_data$unit),
  !anyNA(continuous_sonde_gage$huc8),
  all(continuous_sonde_data$gage_id %in% continuous_sonde_gage$gage_id)
)

glimpse(continuous_sonde_data)
glimpse(continuous_sonde_gage)

# save --------------------------------------------------------------------

usethis::use_data(continuous_sonde_data, overwrite = TRUE)
usethis::use_data(continuous_sonde_gage, overwrite = TRUE)
