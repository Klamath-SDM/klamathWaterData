# DSWE classifier shared by dswe_functions.R (per-scene time series) and
# dswe_hydroperiod_functions.R (monthly composites).
# Tests and recode: USGS Landsat C2 DSWE Algorithm Description Document
# (LSDS-2084 v1.0). The USGS terrain-shadow and land-cover steps are NOT
# applied here. Snow is masked by the callers (mask_snow), as missing data.

COMMON_BANDS <- c("blue", "green", "red", "nir", "swir1", "swir2")

# Diagnostic code -> interpreted class. Digits read test5..test1.
# 0 not water, 1 water (high conf.), 2 water (moderate conf.),
# 3 partial surface water, conservative ("potential wetland"),
# 4 partial surface water, aggressive (low confidence water or wetland)
DSWE_RECODE <- local({
  codes <- list(
    `0` = c("00000", "00001", "00010", "00100", "01000"),
    `1` = c("01111", "10111", "11011", "11101", "11110", "11111"),
    `2` = c("00111", "01011", "01101", "01110", "10011", "10101", "10110",
            "11001", "11010", "11100"),
    `3` = c("11000"),
    `4` = c("00011", "00101", "00110", "01001", "01010", "01100", "10000",
            "10001", "10010", "10100")
  )
  data.frame(
    code  = as.integer(unlist(codes, use.names = FALSE)),
    class = rep(as.integer(names(codes)), lengths(codes))
  )
})

# ----------------------------------------------------------------- 2. DSWE

# `img` needs bands blue, green, red, nir, swir1, swir2 as 0-1 reflectance.
# method = "usgs"   : published tests and recode (classes 0-4)
# method = "legacy" : the logic used before the fix (classes 0-3), kept only
#                     so the two can be compared
calculate_dswe <- function(img, method = c("usgs", "legacy")) {
  method <- match.arg(method)

  blue <- img$select("blue");  green <- img$select("green")
  red  <- img$select("red");   nir   <- img$select("nir")
  swir1 <- img$select("swir1"); swir2 <- img$select("swir2")

  mndwi <- green$subtract(swir1)$divide(green$add(swir1))

  if (method == "usgs") {
    mbsrv <- green$add(red)
    mbsrn <- nir$add(swir1)
    awesh <- blue$add(green$multiply(2.5))$
      subtract(mbsrn$multiply(1.5))$
      subtract(swir2$multiply(0.25))
    ndvi <- nir$subtract(red)$divide(nir$add(red))

    t1 <- mndwi$gt(0.124)
    t2 <- mbsrv$gt(mbsrn)
    t3 <- awesh$gt(0)
    t4 <- mndwi$gt(-0.44)$And(swir1$lt(0.09))$And(nir$lt(0.15))$And(ndvi$lt(0.7))
    t5 <- mndwi$gt(-0.5)$And(blue$lt(0.1))$And(swir1$lt(0.3))$
      And(swir2$lt(0.1))$And(nir$lt(0.25))

    code <- t1$
      add(t2$multiply(10L))$
      add(t3$multiply(100L))$
      add(t4$multiply(1000L))$
      add(t5$multiply(10000L))

    dswe <- code$remap(as.list(DSWE_RECODE$code), as.list(DSWE_RECODE$class))
  } else {
    mbsrv <- green$add(swir1)
    mbsrn <- nir$add(swir1)
    awesh <- blue$add(green$multiply(2.5))$
      subtract(nir$multiply(1.5))$
      subtract(swir1$multiply(0.25))$
      subtract(swir2$multiply(0.25))

    t1 <- mndwi$gt(0.124)
    t2 <- mbsrv$gt(mbsrn)
    t3 <- awesh$gt(0)
    t5 <- mndwi$gt(-0.5)$And(swir1$lt(0.3))$And(swir2$lt(0.1))$And(nir$lt(0.25))

    dswe <- ee$Image(0L)$
      where(t1, 1L)$
      where(t1$And(t2)$And(t3), 1L)$
      where(t5, 2L)$
      where(t1$And(t2$Not())$And(t3), 3L)
  }

  # keep "no clear observation" as no-data rather than "not water"
  valid <- img$select(as.list(COMMON_BANDS))$mask()$reduce(ee$Reducer$min())
  dswe$updateMask(valid)$rename("dswe")
}
