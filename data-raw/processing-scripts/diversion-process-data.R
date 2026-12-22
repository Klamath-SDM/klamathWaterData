library(tidyverse)

# Water right points of diversion (OWRD) summarized by tributary and month, and
# compared with gage flow. Follows the entrainment model Jim wrote
# (salmon-dsm/R/entrainment_model.R), using the same six sources.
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
  "ANNIE CREEK",              "wood"
)

# gage used for each tributary (same three as Jim's script)
trib_gage <- tribble(
  ~tributary,   ~gage_id,
  "sprague",    "11501000",
  "williamson", "11502500", # below the Sprague, so this flow includes it
  "wood",       "11504115"
)

# complete water years to average, the years all three gages have in common
flow_start <- as.Date("2013-10-01")
flow_end   <- as.Date("2026-09-30")

### diversions ----
# A water right is listed once per use, so keep one row per point and right
pods <- divs |>
  distinct(X, Y, source, app_nbr, permit_nbr, cert_nbr, rate_cfs, rate_cfs_est,
           max_rate_cfs, begin_month, end_month) |>
  inner_join(trib_lookup, by = "source")

no_season <- is.na(pods$begin_month) | is.na(pods$end_month) |
  pods$begin_month == 0 | pods$end_month == 0
message(sum(no_season), " diversion record(s) with no season dropped")

monthly_diversion <- pods[!no_season, ] |>
  # one row for each month the right is active; a season can wrap over January
  mutate(month = map2(begin_month, end_month,
                      \(b, e) if (b <= e) seq(b, e) else c(seq(b, 12), seq(1, e)))) |>
  unnest(month) |>
  group_by(tributary, month) |>
  summarise(n_records = n(),
            across(c(rate_cfs, rate_cfs_est, max_rate_cfs), \(x) sum(x, na.rm = TRUE)),
            .groups = "drop")

### flow ----
load("data/flow_data.rda")

monthly_flow <- flow_data |>
  filter(gage_id %in% trib_gage$gage_id, statistic == "mean",
         between(date, flow_start, flow_end)) |>
  group_by(gage_id, month = month(date)) |>
  summarise(mean_flow_cfs = mean(value, na.rm = TRUE), .groups = "drop")

### combine ----
diversion_data <- monthly_diversion |>
  left_join(trib_gage, by = "tributary") |>
  left_join(monthly_flow, by = c("gage_id", "month")) |>
  mutate(month = as.integer(month),
         prop_rate_cfs     = rate_cfs / mean_flow_cfs,
         prop_rate_cfs_est = rate_cfs_est / mean_flow_cfs,
         prop_max_rate_cfs = max_rate_cfs / mean_flow_cfs)

glimpse(diversion_data)

# save clean data
usethis::use_data(diversion_data, overwrite = TRUE)
