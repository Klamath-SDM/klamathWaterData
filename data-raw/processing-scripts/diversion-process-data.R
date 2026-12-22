library(tidyverse)

# Water right points of diversion (OWRD) summarized by tributary and day of the
# year, and compared with gage flow. Follows the entrainment model Jim wrote
# (salmon-dsm/R/entrainment_model.R), using the same six sources, plus Spencer Creek.
#
# The raw records are pulled in diversion-data-pull.R (object `divs`).
# The rates are what the water rights allow, not measured diversions.

source("data-raw/data-pull/diversion-data-pull.R")

# Tributaries are assigned from the water source. Jim's script grouped on
# `tributary_to` (the receiving water), which leaves out diversions taken
# directly from the Williamson and Wood rivers.
trib_lookup <- tribble(
  ~source,                    ~tributary,
  "NORTH FORK SPRAGUE RIVER", "sprague",
  "SOUTH FORK SPRAGUE RIVER", "sprague",
  "SPRAGUE RIVER",            "sprague",
  "WILLIAMSON RIVER",         "williamson",
  "WOOD RIVER",               "wood",
  "ANNIE CREEK",              "wood",
  "SPENCER CREEK",            "spencer"
)

# gage used for each tributary (the first three are the ones in Jim's script)
trib_gage <- tribble(
  ~tributary,   ~gage_id,
  "sprague",    "11501000",
  "williamson", "11502500", # below the Sprague, so this flow includes it
  "wood",       "11504115",
  "spencer",    "11510000"
)

# complete water years to average, the years all the gages have in common
flow_start <- as.Date("2013-10-01")
flow_end   <- as.Date("2026-09-30")

### diversions ----
# A water right is listed once per use, so keep one row per point and right
pods <- divs |>
  distinct(X, Y, source, app_nbr, permit_nbr, cert_nbr, rate_cfs, rate_cfs_est,
           max_rate_cfs, begin_month, begin_day, end_month, end_day) |>
  inner_join(trib_lookup, by = "source")

no_season <- is.na(pods$begin_month) | is.na(pods$end_month) |
  pods$begin_month == 0 | pods$end_month == 0
message(sum(no_season), " diversion record(s) with no season dropped")

# one row per day of a 365-day year. `md` is month and day as one number
# (March 15 = 315), used to test whether a day falls inside a season.
days <- tibble(date = seq(as.Date("2001-01-01"), as.Date("2001-12-31"), by = "day")) |>
  mutate(doy = yday(date), month = as.integer(month(date)), day = mday(date),
         md = month * 100 + day,
         salmon_day = (doy - yday(as.Date("2001-08-01"))) %% 365 + 1) |> # August 1 = 1
  select(-date)

daily_diversion <- pods[!no_season, ] |>
  mutate(begin_md = begin_month * 100 + begin_day,
         end_md = end_month * 100 + end_day) |>
  cross_join(days) |>
  # a season can wrap over January
  mutate(active = if_else(begin_md <= end_md,
                          md >= begin_md & md <= end_md,
                          md >= begin_md | md <= end_md)) |>
  group_by(tributary, doy, salmon_day, month, day) |>
  summarise(n_records = sum(active),
            across(c(rate_cfs, rate_cfs_est, max_rate_cfs), \(x) sum(x[active], na.rm = TRUE)),
            .groups = "drop")

### flow ----
load("data/flow_data.rda")

# mean flow for each calendar day across the years; February 29 is left out
daily_flow <- flow_data |>
  filter(gage_id %in% trib_gage$gage_id, statistic == "mean",
         between(date, flow_start, flow_end)) |>
  group_by(gage_id, month = as.integer(month(date)), day = mday(date)) |>
  summarise(mean_flow_cfs = mean(value, na.rm = TRUE), .groups = "drop")

### combine ----
diversion_data <- daily_diversion |>
  left_join(trib_gage, by = "tributary") |>
  left_join(daily_flow, by = c("gage_id", "month", "day")) |>
  mutate(prop_rate_cfs     = rate_cfs / mean_flow_cfs,
         prop_rate_cfs_est = rate_cfs_est / mean_flow_cfs,
         prop_max_rate_cfs = max_rate_cfs / mean_flow_cfs)

glimpse(diversion_data)

# save clean data
usethis::use_data(diversion_data, overwrite = TRUE)
