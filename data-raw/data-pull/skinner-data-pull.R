# Skinner refuge sonde data pull: Tule Lake water quality (GitHub issue #81)
#
# Purpose
#   Read water temperature, pH and dissolved oxygen (DO) for Tule Lake from the
#   workbook shared by Megan Skinner (USFWS Klamath Falls).
#   Only Tule Lake is kept. The workbook also has Lower Klamath NWR sites, which
#   are dropped here.
#
# Input
#   data-raw/skinner-wq-data/Refuges water quality data for Recovery.xlsx
#   Tabs used:
#     "YSI"                            sonde readings (continuous and discrete)
#     "2024+ sampling sites"           site descriptions and coordinates
#     "2021-2023 cyano sampling sites" site descriptions and coordinates
#     "Nutrient and cyano data "       used only as a backup source of coordinates
#
# Output
#   skinner_wq_data: one row per site / reading / variable
#     site_id        site code, e.g. TLNWR1a_LRI
#     type           "continuous" (sonde logging hourly or every 30 minutes) or
#                    "discrete" (spot reading)
#     date           date of the reading
#     time           time of day, "HH:MM", as written in the workbook (the
#                    workbook does not state a time zone)
#     variable_name  "temperature", "pH" or "dissolved oxygen"
#     value          measured value
#     unit           "C", "std unit" or "mg/L"
#     depth          sonde depth in m (the workbook says it is typically relative
#                    rather than accurate)
#     notes          field notes, e.g. "New sonde", "Reference check"
#   skinner_gage_data: one row per site
#     site_id, description, latitude, longitude, agency
#
# What this script does NOT do
#   No quality filtering, nothing saved to data/. That is done in
#   data-raw/processing-scripts/skinner-process-data.R.
#
# Known issues to handle in the processing script
#   - TLNWR1a_DH ("Donut Hole"): biofouling reported May to August 2024, so its
#     DO and pH are questionable.
#   - Some DO readings are slightly negative.
#   - TLNWR1a_LRI, 2025-09-10 09:00: two sets of readings at different depths
#     (0.658 and 2.08 m), with very different DO. To confirm with Skinner.
#   - TLNWR1a_SPR, 2024-07-16: the same reading appears twice.
#   - TLNWR1a_SPR, _STN, _DHbot and _LRIbot have no coordinates in the workbook,
#     so their latitude and longitude are NA.

library(tidyverse)
library(readxl)
library(janitor)

# setup -------------------------------------------------------------------

skinner_file <- "data-raw/skinner-wq-data/Refuges water quality data for Recovery.xlsx"

# Site codes are written with both "-" and "_" across tabs (TLNWR1a-NL vs
# TLNWR1a_NL). Switch to "_" so the tabs join correctly.
fix_site <- function(x) str_replace(x, "-", "_")

# Read one tab with clean column names. Many cells hold the literal text "NA",
# which would turn number columns into a mix of types, so every column is read
# as text and converted to numbers or dates afterwards.
read_sheet <- function(sheet) {
  read_excel(skinner_file, sheet = sheet, col_types = "text",
             na = c("", "NA"), .name_repair = "minimal") |>
    clean_names()
}

# water quality data ------------------------------------------------------

skinner_wq_data <- read_sheet("YSI") |>
  mutate(site_id = fix_site(site)) |>
  # keep Tule Lake only: its site codes start with TLNWR (Lower Klamath: LKNWR)
  filter(str_starts(site_id, "TLNWR")) |>
  mutate(
    # Excel stores dates as the number of days since 1899-12-30
    date = as.Date(as.numeric(date), origin = "1899-12-30"),
    # time_dec is the fraction of a day (0.5 = noon); turn it into "HH:MM"
    minutes = round(as.numeric(time_dec) * 24 * 60),
    time = sprintf("%02d:%02d", minutes %/% 60, minutes %% 60),
    type = str_to_lower(type),
    across(c(temp, p_h, do_conc, depth), as.numeric)
  ) |>
  # other sonde columns (DO saturation, conductivity, etc.) are not needed
  select(site_id, type, date, time, temp, p_h, do_conc, depth, notes) |>
  # one row per variable, to match the long format of the package data tables;
  # variables that were not measured in a reading are dropped
  pivot_longer(cols = c(temp, p_h, do_conc),
               names_to = "variable_name",
               values_to = "value",
               values_drop_na = TRUE) |>
  # units come from the workbook's "Metadata" tab. unit is set first because it
  # relies on the original column names, which the next step replaces
  mutate(unit = case_when(variable_name == "temp" ~ "C",
                          variable_name == "p_h" ~ "std unit",
                          variable_name == "do_conc" ~ "mg/L"),
         variable_name = case_when(variable_name == "temp" ~ "temperature",
                                   variable_name == "p_h" ~ "pH",
                                   variable_name == "do_conc" ~ "dissolved oxygen")) |>
  relocate(depth, notes, .after = unit)

# site data ---------------------------------------------------------------

# No single tab lists every site, so descriptions and coordinates are collected
# from three tabs.

# This tab spells out "Eagle's Nest"; the YSI tab calls that site TLNWR1a_EN
sites_2024 <- read_sheet("2024+ sampling sites") |>
  mutate(site_id = if_else(site_name == "Eagle's Nest", "TLNWR1a_EN",
                           fix_site(site_name))) |>
  select(site_id, description = site_description, coordinates)

sites_2021 <- read_sheet("2021-2023 cyano sampling sites") |>
  mutate(site_id = fix_site(site_id)) |>
  select(site_id, description, coordinates)

# note the trailing space in the tab name
sites_nutrient <- read_sheet("Nutrient and cyano data ") |>
  mutate(site_id = fix_site(site)) |>
  select(site_id, description = site_description, coordinates)

# The order of bind_rows() sets priority: for each site the first tab with
# coordinates wins (2024+, then 2021-2023, then nutrient)
skinner_sites <- bind_rows(sites_2024, sites_2021, sites_nutrient) |>
  filter(!is.na(coordinates)) |>
  distinct(site_id, .keep_all = TRUE) |>
  # coordinates are one "latitude, longitude" text value
  separate_wider_delim(coordinates, delim = ",",
                       names = c("latitude", "longitude")) |>
  mutate(across(c(latitude, longitude), \(x) as.numeric(str_trim(x))))

# Start from the sites that have readings (so only Tule Lake), then add their
# description and coordinates. The agency is USFWS for all of them.
skinner_gage_data <- skinner_wq_data |>
  distinct(site_id) |>
  left_join(skinner_sites, by = "site_id") |>
  mutate(agency = "USFWS")

# check results -----------------------------------------------------------

glimpse(skinner_wq_data)
glimpse(skinner_gage_data)
