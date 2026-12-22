# Wetland hydroperiod area by refuge, from DSWE on 5-year monthly composites.
# Run top to bottom; section 1 is a quick check before the long run.
#
# If rgee says "Python module ee was not found", set this in ~/.Renviron and
# restart R:  RETICULATE_PYTHON="~/.virtualenvs/rgee/bin/python"

library(rgee)
library(sf)
library(tidyverse)

ee_Initialize(project = "ee-maddeewiggins")

source(here::here("data-raw", "dswe", "dswe_hydroperiod_functions.R"))

out_dir <- here::here("data-raw", "dswe", "hydroperiod")
dir.create(out_dir, showWarnings = FALSE)

# Refuge outlines buffered by 0.5 miles (not bounding boxes, unlike the WET
# data); ids match wet_surface_water$name
refuge_lookup <- tribble(
  ~name,                         ~orgname,
  "upper_klamath_lake_refuge",   "upper klamath national wildlife refuge",
  "clear_lake_refuge",           "clear lake national wildlife refuge",
  "tule_lake_refuge",            "tule lake national wildlife refuge",
  "bear_valley_refuge",          "bear valley national wildlife refuge",
  "lower_klamath_sheepy_refuge", "lower klamath national wildlife refuge",
  "klamath_marsh_refuge",        "klamath marsh national wildlife refuge"
)
refuges <- dswe_refuges() |>
  inner_join(refuge_lookup, by = "orgname")

# 1. Which DSWE classes count as "flooded"? ----------------------------------
# Compare options on one refuge and one window before choosing.
test_area <- refuges |> filter(name == "lower_klamath_sheepy_refuge")

options_to_test <- list(
  usgs_1         = list(method = "usgs",   flooded_classes = 1L),
  usgs_12        = list(method = "usgs",   flooded_classes = 1:2),
  usgs_123       = list(method = "usgs",   flooded_classes = 1:3),
  usgs_1234      = list(method = "usgs",   flooded_classes = 1:4),
  legacy_12      = list(method = "legacy", flooded_classes = 1:2)
)

sensitivity <- imap(options_to_test, \(opts, label) {
  do.call(summarize_hydroperiod_year, c(list(test_area, 2023), opts)) |>
    mutate(option = label)
}) |>
  bind_rows()

print(sensitivity |> select(option, hydroperiod, area_ha, prop_of_wetland, valid_frac))
write_csv(sensitivity, file.path(out_dir, "sensitivity_flooded_classes.csv"))

# Maps to check against imagery (one per option of interest)
export_hydroperiod_raster(test_area, "lower_klamath_usgs_12", 2023, flooded_classes = 1:2)
export_hydroperiod_raster(test_area, "lower_klamath_legacy_12", 2023,
                          method = "legacy", flooded_classes = 1:2)

# 2. Full run -----------------------------------------------------------------
# Years are the END of each 5-year window: 1988 = 1984-1988.
years <- 1988:2025

# One CSV per refuge; finished refuges are skipped if you re-run after an error.
for (area in refuges$name) {
  path <- file.path(out_dir, paste0(area, "_hydroperiod.csv"))
  if (file.exists(path)) next
  summarize_hydroperiod(filter(refuges, name == area), area, years,
                        method = "usgs", flooded_classes = 1:2) |>
    write_csv(path)
}

hydroperiod <- list.files(out_dir, "_hydroperiod\\.csv$", full.names = TRUE) |>
  map(read_csv, show_col_types = FALSE) |>
  bind_rows()

hydroperiod |>
  filter(class > 0, valid_frac >= 0.9) |>   # drop windows with too many data gaps
  ggplot(aes(year, prop_of_wetland, fill = hydroperiod)) +
  geom_area() +
  facet_wrap(~ name) +
  labs(x = "Last year of 5-year window", y = "Share of wetland area", fill = NULL) +
  theme_minimal()
