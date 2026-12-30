# Builds the small tables behind vignettes/dswe_vs_wet.Rmd.
#
# Compares our DSWE results with the Intermountain West Joint Venture (IWJV)
# Wetland Evaluation Tool (WET) rasters inside the SAME polygons
# (rivermile::klamath_refuges buffered 0.5 miles).
#
# Sections 1-3 need only the local rasters. Section 4 needs Google Earth Engine.

library(sf)
library(terra)
library(dplyr)

source(here::here("data-raw", "dswe", "dswe_classify.R"))

wet_dir <- here::here("data-raw", "intermountain-west-data")
out_dir <- here::here("vignettes", "dswe_vs_wet_data")
dir.create(out_dir, showWarnings = FALSE)

MONTHS <- toupper(month.abb)

refuge_names <- tribble(
  ~orgname,                                   ~area,
  "bear valley national wildlife refuge",     "Bear Valley",
  "clear lake national wildlife refuge",      "Clear Lake",
  "klamath marsh national wildlife refuge",   "Klamath Marsh",
  "lower klamath national wildlife refuge",   "Lower Klamath Sheepy",
  "tule lake national wildlife refuge",       "Tule Lake",
  "upper klamath national wildlife refuge",   "Upper Klamath Refuge"
)

refuges <- dswe_refuges() |> inner_join(refuge_names, by = "orgname")

wet_raster <- function(product, era, month) {
  rast(file.path(wet_dir, paste0(product, era, MONTHS[month], ".tif")))
}

# pixel values and pixel areas (m2) inside one polygon; NA pixels are kept
pixels_in <- function(r, polygon) {
  v <- vect(polygon)
  r <- crop(r, v, snap = "out")
  inside <- !is.na(values(rasterize(v, r))[, 1])
  list(value = values(r)[inside, , drop = FALSE],
       area  = values(cellSize(r[[1]], unit = "m"))[inside, 1])
}

# ---- 1. What the pixel values are, per product and era -----------------------

files <- list.files(wet_dir, pattern = "\\.tif$", full.names = TRUE)

inventory <- bind_rows(lapply(files, function(p) {
  r <- rast(p)
  rng <- global(r, c("min", "max"), na.rm = TRUE)
  data.frame(
    product = sub("[0-9].*$", "", basename(p)),
    era     = regmatches(basename(p), regexpr("[0-9]{4}(-[0-9]{4})?", basename(p))),
    min     = rng$min,
    max     = rng$max,
    n_value = global(r, "notNA")[1, 1],
    n_zero  = global(r == 0, "sum", na.rm = TRUE)[1, 1],
    n_gt1   = global(r > 1, "sum", na.rm = TRUE)[1, 1]
  )
})) |>
  group_by(product, era) |>
  summarise(files = n(), min = min(min), max = max(max),
            zero_pct = 100 * sum(n_zero) / sum(n_value),
            above_one_pct = 100 * sum(n_gt1) / sum(n_value), .groups = "drop")

write.csv(inventory, file.path(out_dir, "wet_inventory.csv"), row.names = FALSE)

# decadal SurfaceWater: is the pixel value just a function of latitude?
s <- rast(file.path(wet_dir, "SurfaceWater2015-2022APR.tif"))
i <- which(!is.na(values(s)[, 1]))
set.seed(1)
j <- sample(i, 5000)
write.csv(data.frame(latitude = yFromCell(s, j), value = s[j][, 1]),
          file.path(out_dir, "decadal_value_vs_latitude.csv"), row.names = FALSE)

# do decadal SurfaceWater and Hydroperiod files have values in the same pixels?
match_check <- bind_rows(lapply(c("2005-2014", "2015-2022"), function(era) {
  bind_rows(lapply(1:12, function(m) {
    a <- !is.na(wet_raster("SurfaceWater", era, m))
    b <- !is.na(wet_raster("Hydroperiod", era, m))
    data.frame(era = era, month = m, mismatched_pixels = global(a != b, "sum")[1, 1])
  }))
}))
write.csv(match_check, file.path(out_dir, "decadal_vs_hydroperiod_match.csv"),
          row.names = FALSE)

# ---- 2. Monthly surface water, WET annual rasters ----------------------------
# Percent of the polygon that is water = area-weighted sum of pixel water
# proportion / polygon area. NA counts as no water (so zeros and NA are treated
# the same, because the files are not consistent about which they use).
# Values above 1 are capped at 1; the uncapped result is kept for reference.

wet_monthly <- bind_rows(lapply(2022:2025, function(y) {
  bind_rows(lapply(1:12, function(m) {
    r <- wet_raster("SurfaceWater", y, m)
    bind_rows(lapply(seq_len(nrow(refuges)), function(k) {
      px <- pixels_in(r, refuges[k, ])
      v <- px$value[, 1]
      v[is.na(v)] <- 0
      data.frame(area = refuges$area[k], year = y, month = m,
                 wet_pct = 100 * sum(pmin(v, 1) * px$area) / sum(px$area),
                 wet_pct_uncapped = 100 * sum(v * px$area) / sum(px$area))
    }))
  }))
}))

write.csv(wet_monthly, file.path(out_dir, "wet_monthly.csv"), row.names = FALSE)

# ---- 3. Hydroperiod area, WET 2015-2022 --------------------------------------
# Each pixel holds its annual months of inundation, repeated in every month file
# in which it is wet (checked for Tule Lake, 2015-2022). Take it once per pixel.

wet_hydro <- bind_rows(lapply(seq_len(nrow(refuges)), function(k) {
  stack <- rast(lapply(1:12, function(m) wet_raster("Hydroperiod", "2015-2022", m)))
  px <- pixels_in(stack, refuges[k, ])
  months_wet <- suppressWarnings(apply(px$value, 1, max, na.rm = TRUE))
  months_wet[!is.finite(months_wet)] <- 0
  class <- cut(months_wet, c(-Inf, 0, 2, 8, Inf),
               labels = c("dry", "temporary", "seasonal", "semi_permanent"))
  ha <- tapply(px$area, class, sum, default = 0) / 1e4
  data.frame(area = refuges$area[k], hydroperiod = names(ha),
             area_ha = as.numeric(ha), polygon_ha = sum(px$area) / 1e4)
}))

write.csv(wet_hydro, file.path(out_dir, "wet_hydroperiod_2015_2022.csv"),
          row.names = FALSE)

# ---- 4. Hydroperiod area, our DSWE method over the same years ----------------
# window = 8 ending 2022 matches the WET 2015-2022 era (our default is 5).
# Run for flooded = DSWE classes 1-2 (our default) and 1-3 (what the monthly
# time series counts as water).

if (nzchar(Sys.getenv("RUN_EARTH_ENGINE"))) {
  library(rgee)
  ee$Initialize(project = Sys.getenv("EE_PROJECT"))
  source(here::here("data-raw", "dswe", "dswe_hydroperiod_functions.R"))

  dswe_hydro <- bind_rows(lapply(list(1:2, 1:3), function(classes) {
    bind_rows(lapply(seq_len(nrow(refuges)), function(k) {
      summarize_hydroperiod(refuges[k, ], refuges$area[k], years = 2022,
                            window = 8, flooded_classes = classes) |>
        mutate(flooded = paste(range(classes), collapse = "-"))
    }))
  })) |>
    rename(area = name)

  write.csv(dswe_hydro, file.path(out_dir, "dswe_hydroperiod_2015_2022.csv"),
            row.names = FALSE)
}
