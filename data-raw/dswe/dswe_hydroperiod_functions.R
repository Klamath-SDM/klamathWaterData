# DSWE wetland hydroperiod workflow (rgee)
#
# 1. Mean Landsat reflectance for each month of each year in a trailing window
# 2. DSWE on each of those month-year composites
# 3. A calendar month is "flooded" if the pixel was flooded in at least half of
#    the years that observed it
# 4. Count flooded months per pixel -> hydroperiod class
# 5. Area of each class within a polygon (e.g. a refuge)
#
# Classify first, then combine years. Averaging reflectance across years before
# classifying undercounts water when wet and dry years are mixed (Tule Lake
# 2021-2025 gave 1,313 flooded ha that way; its single years averaged ~3,900).
#
# DSWE itself (step 2) lives in dswe_classify.R, shared with dswe_functions.R.
#
# Assumes library(rgee) is loaded and ee_Initialize() has been run.
#
# Method notes
#  - DSWE tests and class recode: USGS Landsat C2 DSWE Algorithm Description
#    Document (LSDS-2084 v1.0), which cites Jones (2019).
#    NOT applied here: the USGS terrain-shadow and land-cover masks.
#  - The 5-year window and hydroperiod bins follow Donnelly et al. (2022).
#    Donnelly measured water with constrained spectral mixture analysis, NOT
#    DSWE, so results are not directly comparable to theirs.
#  - USGS designed DSWE for single scenes. Running it on monthly mean
#    reflectance, and the at-least-half-of-years rule, are our adaptations and
#    have not been validated.

source(here::here("data-raw", "dswe", "dswe_classify.R"))

# ------------------------------------------------------------------ constants

HYDROPERIOD_LABELS <- c(`0` = "dry", `1` = "temporary",
                        `2` = "seasonal", `3` = "semi_permanent")

# ------------------------------------------------------- 1. monthly composite

# Mean (or median) clear-sky reflectance for one calendar month across the
# `window` years ending in `end_year` (e.g. 1988 -> 1984-1988).
composite_month <- function(geom, end_year, month, window = 5,
                            sensors = names(LANDSAT_SENSORS),
                            stat = c("mean", "median"),
                            mask_snow = TRUE) {
  stat <- match.arg(stat)

  # QA_PIXEL bits: 0 fill, 1 dilated cloud, 2 cirrus, 3 cloud, 4 shadow, 5 snow
  qa_bits <- if (mask_snow) 63L else 31L

  collections <- lapply(LANDSAT_SENSORS[sensors], function(s) {
    prep <- function(image) {
      clear <- image$select("QA_PIXEL")$bitwiseAnd(qa_bits)$eq(0L)
      image$select(as.list(s$bands), as.list(COMMON_BANDS))$
        multiply(0.0000275)$add(-0.2)$
        updateMask(clear)
    }
    ee$ImageCollection(s$id)$
      filterBounds(geom)$
      filter(ee$Filter$calendarRange(as.integer(end_year - window + 1),
                                     as.integer(end_year), "year"))$
      filter(ee$Filter$calendarRange(as.integer(month), as.integer(month), "month"))$
      map(prep)
  })

  merged <- Reduce(function(a, b) a$merge(b), collections)
  # a month with no scenes would otherwise give an image with no bands; this
  # fully masked image does not change the mean or median
  empty <- ee$Image$constant(as.list(rep(0, length(COMMON_BANDS))))$
    rename(as.list(COMMON_BANDS))$
    updateMask(0)
  merged <- merged$merge(ee$ImageCollection$fromImages(list(empty)))
  if (stat == "mean") merged$mean() else merged$median()
}

# ------------------------------------------------------- 3. hydroperiod class

# Returns bands n_flood (0-12), n_valid (0-12) and hydro_class (0-3).
# temporary = 1-2 flooded months, seasonal = 3-8, semi-permanent = 9-12.
# A month is flooded if the pixel was flooded in at least `min_year_frac` of the
# years in the window that observed it (3 of 5; 2 of 4).
# Pixels with fewer than `min_valid_months` observed months are masked. The
# default of 11 tolerates one empty month (e.g. Nov 1984-1988 has no clear
# pixel over Lower Klamath), which can undercount n_flood by at most 1.
classify_hydroperiod <- function(geom, end_year, window = 5,
                                 flooded_classes = c(1L, 2L),
                                 method = "usgs",
                                 min_valid_months = 11,
                                 min_year_frac = 0.5,
                                 ...) {
  years <- seq(end_year - window + 1, end_year)
  monthly <- lapply(1:12, function(m) {
    yearly <- lapply(years, function(y) {
      dswe <- calculate_dswe(
        composite_month(geom, y, m, window = 1, ...),
        method = method
      )
      # masked pixels stay masked through remap()
      dswe$remap(as.list(as.integer(flooded_classes)),
                 as.list(rep(1L, length(flooded_classes))),
                 0L)$
        rename("flooded")
    })
    # share of observed years that were flooded; masked if no year observed it
    ee$ImageCollection$fromImages(yearly)$mean()$
      gte(min_year_frac)$
      rename("flooded")
  })
  stack <- ee$ImageCollection$fromImages(monthly)

  n_flood <- stack$sum()$rename("n_flood")
  n_valid <- stack$count()$rename("n_valid")

  hydro <- ee$Image(0L)$
    where(n_flood$gte(1), 1L)$
    where(n_flood$gte(3), 2L)$
    where(n_flood$gte(9), 3L)$
    updateMask(n_valid$gte(as.integer(min_valid_months)))$
    rename("hydro_class")

  n_flood$addBands(n_valid)$addBands(hydro)
}

# --------------------------------------------------------- 4. area summaries

ee_getinfo_retry <- function(obj, tries = 6, base_sleep = 5) {
  for (i in seq_len(tries)) {
    res <- tryCatch(obj$getInfo(), error = identity)
    if (!inherits(res, "error")) return(res)
    if (!grepl("429|Too many|timed out", conditionMessage(res))) stop(res)
    if (i < tries) Sys.sleep(base_sleep * 2^(i - 1))
  }
  stop(res)
}

# One row per hydroperiod class for one area and one window.
#   prop_of_wetland : share of flooded area (temporary + seasonal + semi); NA for dry
#   valid_frac      : share of the polygon with enough observed months -- check this
summarize_hydroperiod_year <- function(area_sf, end_year, window = 5,
                                       scale = 30, crs = "EPSG:32610", ...) {
  geom <- sf_to_ee_geometry(area_sf)
  hydro <- classify_hydroperiod(geom, end_year, window = window, ...)$
    select("hydro_class")

  area <- ee$Image$pixelArea()$updateMask(hydro$mask())$addBands(hydro)
  stats <- area$reduceRegion(
    reducer = ee$Reducer$sum()$group(groupField = 1L, groupName = "class"),
    geometry = geom, scale = scale, crs = crs, maxPixels = 1e10, tileScale = 4L
  )
  groups <- ee_getinfo_retry(stats)$groups

  area_m2 <- stats::setNames(numeric(4), 0:3)
  for (g in groups) area_m2[[as.character(g$class)]] <- g$sum

  polygon_m2 <- ee_getinfo_retry(geom$area(1))
  wetland_m2 <- sum(area_m2[c("1", "2", "3")])
  if (sum(area_m2) / polygon_m2 < 0.9) {
    warning(sprintf("%d: only %.0f%% of the area has enough observed months; do not use as is",
                    end_year, 100 * sum(area_m2) / polygon_m2), call. = FALSE)
  }

  data.frame(
    year            = end_year,
    window_start    = end_year - window + 1,
    class           = 0:3,
    hydroperiod     = unname(HYDROPERIOD_LABELS),
    area_ha         = unname(area_m2) / 1e4,
    prop_of_wetland = c(NA, if (wetland_m2 > 0) unname(area_m2[2:4]) / wetland_m2 else rep(NA, 3)),
    valid_frac      = sum(area_m2) / polygon_m2
  )
}

summarize_hydroperiod <- function(area_sf, area_name, years, ...) {
  out <- lapply(years, function(y) {
    message(area_name, " ", y)
    summarize_hydroperiod_year(area_sf, y, ...)
  })
  cbind(name = area_name, do.call(rbind, out))
}

# ----------------------------------------------------------- QA: map exports

# Starts a Drive export of n_flood / n_valid / hydro_class for visual checking
# against aerial imagery. Monitor at https://code.earthengine.google.com/tasks
export_hydroperiod_raster <- function(area_sf, area_name, end_year,
                                      folder = "klamath_dswe", ...) {
  geom <- sf_to_ee_geometry(area_sf)
  name <- paste0("hydroperiod_", area_name, "_", end_year)
  task <- ee$batch$Export$image$toDrive(
    image = classify_hydroperiod(geom, end_year, ...)$toInt16(),
    description = name, fileNamePrefix = name, folder = folder,
    region = geom, scale = 30, crs = "EPSG:32610", maxPixels = 1e10
  )
  task$start()
  invisible(task)
}
