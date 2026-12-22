# DSWE Time Series Analysis using Google Earth Engine and R
# DSWE computed from Landsat spectral bands using the USGS DSWE algorithm

# Install required packages (run once)
# install.packages(c("rgee", "sf", "tidyverse", "lubridate"))

# Load libraries
library(rgee)
library(sf)
library(tidyverse)
library(lubridate)
library(reticulate)

# ============================================================================
# SETUP: Configure Python and authenticate (do this once)
# ============================================================================
# 1. Set Python path in .Renviron file:
#    usethis::edit_r_environ()
#    Add: RETICULATE_PYTHON="/Library/Frameworks/Python.framework/Versions/3.13/bin/python3"
#    Save and restart R
#
#   Helper functions:
#.  ee_install()
#   ee_check()
#
#   run the following script if ee_Authenticate is providing an SSL error:
#   py_run_file(here::here("data-raw", "dswe", "ee_auth.py"))
#
# 1) Remove cached EE creds rgee is looking at
#   ee_clean_user_credentials(user = "maddeewiggins")

# 2) Authenticate with Earth Engine (do once):
#   ee_Authenticate(user = "maddeewiggins", quiet = FALSE)

# 3. Initialize with your Google Cloud project ID (do each session):
 ee_Initialize(
  user = "maddeewiggins",
  project = "ee-maddeewiggins"
)

# ============================================================================

# Initialize Earth Engine (replace with your project ID)
#project_id = "ee-fishfakts" # TODO update with project specific to klamath if necessary
project_id = "ee-maddeewiggins" # TODO update with project specific to klamath if necessary

ee_Initialize(project = project_id)

# ============================================================================
# MAIN FUNCTION: Extract DSWE Time Series for Any Bounding Box
# ============================================================================

source(here::here("data-raw", "dswe", "dswe_functions.R"))

# ============================================================================
# EXAMPLE USAGE
# ============================================================================

# Areas of interest: rivermile::klamath_refuges outlines buffered by 0.5 miles
# (see dswe_refuges() in data-raw/dswe/dswe_classify.R)
refuge_area <- function(refuge) {
  out <- dplyr::filter(dswe_refuges(),
                       orgname == paste(refuge, "national wildlife refuge"))
  stopifnot(nrow(out) > 0)
  out
}
upper_klamath_refuge_area <- refuge_area("upper klamath")
clear_lake_area <- refuge_area("clear lake")
tule_lake_area <- refuge_area("tule lake")
bear_valley_area <- refuge_area("bear valley")
lower_klamath_sheepy_area <- refuge_area("lower klamath")
klamath_marsh_area <- refuge_area("klamath marsh")


# Even though the date range is pulled for 2000-2026,
# due to filters in the function, the final date range is
# much smaller
start_date <- '1984-01-01'
end_date <- '2026-01-01'


upper_klamath_refuge <- extract_dswe_timeseries(
  area = upper_klamath_refuge_area,
  start_date = start_date, #'2016-10-01',
  end_date = end_date, #'2020-08-31',
  cloud_cover_threshold = 20,
  output_prefix = "data-raw/dswe/upper_klamath_refuge",
  create_plots = TRUE,
  save_files = TRUE
)

clear_lake <- extract_dswe_timeseries(
  area = clear_lake_area,
  start_date = start_date, #'2016-10-01',
  end_date = end_date, #'2023-08-31',
  cloud_cover_threshold = 20,
  output_prefix = "data-raw/dswe/clear_lake",
  create_plots = TRUE,
  save_files = TRUE
)

tule_lake <- extract_dswe_timeseries(
  area = tule_lake_area,
  start_date = start_date, #'1995-10-01',
  end_date = end_date, #'1996-08-31',
  cloud_cover_threshold = 20,
  output_prefix = "data-raw/dswe/tule_lake",
  create_plots = TRUE,
  save_files = TRUE
)

bear_valley <- extract_dswe_timeseries(
  area = bear_valley_area,
  start_date = start_date, #'2016-10-01',
  end_date = end_date, #'2020-08-31',
  cloud_cover_threshold = 20,
  output_prefix = "data-raw/dswe/bear_valley",
  create_plots = TRUE,
  save_files = TRUE
)

lower_klamath_sheepy <- extract_dswe_timeseries(
  area = lower_klamath_sheepy_area,
  start_date = start_date, #'2016-10-01',
  end_date = end_date, #'2020-08-31',
  cloud_cover_threshold = 20,
  output_prefix = "data-raw/dswe/lower_klamath_sheepy",
  create_plots = TRUE,
  save_files = TRUE
)

klamath_marsh <- extract_dswe_timeseries(
  area = klamath_marsh_area,
  start_date = start_date, #'2016-10-01',
  end_date = end_date, #'2020-08-31',
  cloud_cover_threshold = 20,
  output_prefix = "data-raw/dswe/klamath_marsh",
  create_plots = TRUE,
  save_files = TRUE
)

# summary table for primary review with Jim
dswe_monthly_raw <- bind_rows(tule_lake$monthly |>
                             mutate(area = "Tule Lake"),
                           clear_lake$monthly |>
                             mutate(area = "Clear Lake"),
                           bear_valley$monthly |>
                             mutate(area = "Bear Valley"),
                           lower_klamath_sheepy$monthly |>
                             mutate(area = "Lower Klamath Sheepy"),
                          klamath_marsh$monthly |>
                            mutate(area = "Klamath Marsh"),
                          upper_klamath_refuge$monthly |>
                            mutate(area = "Upper Klamath Refuge")) |>
  mutate(Year = year(year_month),
         month = month(year_month)) |>
  left_join(tibble("month" = 1:12,
                   "Month" = month.abb),
            by = "month") |>
  select(area,
         year = Year, month = Month,
         mean_total_water = mean_water,
         `sd_total_water` = sd_water,
         mean_class1,
         mean_class2,
         mean_class3,
         n = n_obs) |>
  mutate(across(mean_total_water:mean_class3, \(x) x * 100),
         across(mean_total_water:mean_class3, \(x) round(x, 3))) |>
  rename(month_name = month) |>
  mutate(month = match(month_name, month.abb)) |> glimpse()

# Access results
# ts_df <- results1$timeseries
# monthly_stats <- results1$monthly
# summary <- results1$summary

month_levels <- c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")

dswe_monthly_raw |>
  mutate(
    month = factor(month, levels = month_levels),
    ymin = mean_total_water - sd_total_water,
    ymax = mean_total_water + sd_total_water
  ) |>
  ggplot(aes(x = month, y = mean_total_water, group = year)) +
  geom_line(aes(color = year), linewidth = 0.6, alpha = 0.7) +
  geom_point(aes(color = year), size = 1.3, alpha = 0.8) +
  geom_errorbar(
    aes(ymin = ymin, ymax = ymax, color = year),
    width = 0.15,
    na.rm = TRUE,
    alpha = 0.5
  ) +
  facet_wrap(~ area) +
  labs(
    x = "Month",
    y = "Mean total water (%)",
    color = "Year",
    title = "Monthly water extent by area with year-to-year variation",
    subtitle = "Each line is a year; error bars are mean ± SD (omitted when SD is NA / n = 1)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot2::ggsave("data-raw/dswe/all_areas_timeseries.png", plot = get_last_plot(), width = 12, height = 6, dpi = 300)


# Save Data ---------------------------------------------------------------

dswe_monthly <- dswe_monthly_raw |> select(-month_name)

write_csv(dswe_monthly, "data-raw/dswe/dswe_monthly_summary_all.csv")

# save data
usethis::use_data(dswe_monthly, overwrite = TRUE)

# get metadata ------------------------------------------------------------

upper_klamath_refuge_metadata <- get_landsat_metadata(
  area = upper_klamath_refuge_area,
  start_date = '1984-01-01',
  end_date = '2024-12-31',
  cloud_cover_threshold = 50  # Set higher to see all images
)

clear_lake_metadata <- get_landsat_metadata(
  area = clear_lake_area,
  start_date = '1984-01-01',
  end_date = '2024-12-31',
  cloud_cover_threshold = 50  # Set higher to see all images
)

tule_lake_metadata <- get_landsat_metadata(
  area = tule_lake_area,
  start_date = '1984-01-01',
  end_date = '2024-12-31',
  cloud_cover_threshold = 50  # Set higher to see all images
)

bear_valley_metadata <- get_landsat_metadata(
  area = bear_valley_area,
  start_date = '1984-01-01',
  end_date = '2024-12-31',
  cloud_cover_threshold = 50  # Set higher to see all images
)

lower_klamath_sheepy_metadata <- get_landsat_metadata(
  area = lower_klamath_sheepy_area,
  start_date = '1984-01-01',
  end_date = '2024-12-31',
  cloud_cover_threshold = 50  # Set higher to see all images
)

klamath_marsh_metadata <- get_landsat_metadata(
  area = klamath_marsh_area,
  start_date = '1984-01-01',
  end_date = '2024-12-31',
  cloud_cover_threshold = 50  # Set higher to see all images
)

# Access results
upper_klamath_refuge_metadata$date_range
clear_lake_metadata$date_range
tule_lake_metadata$date_range
bear_valley_metadata$date_range
lower_klamath_sheepy_metadata$date_range
klamath_marsh_metadata$date_range

