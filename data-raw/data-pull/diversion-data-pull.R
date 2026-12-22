library(jsonlite)

# Pulls water right points of diversion (PODs) for the upper Klamath tributaries
# from the Oregon Water Resources Department (OWRD) ArcGIS service. The result is
# `divs`, one row per point, water right and use. It is cleaned and summarized in
# data-raw/processing-scripts/diversion-process-data.R, which sources this script.
#
# These are the same layers and sources as the CSVs used in the entrainment model
# (salmon-dsm/R/entrainment_model.R), plus Spencer Creek. The rates are what the
# water rights allow, not measured diversions.

# Each use type is a separate numbered layer of the service. These three are the
# "Points of Diversion - Surface" layers (surface water only).
owrd <- "https://gis.wrd.state.or.us/server/rest/services/dynamic/Water_Rights_by_Type_and_Use_WGS84/FeatureServer"
layers <- c(Agriculture = 58, Irrigation = 64, Livestock = 61)

# Download the records in one layer that match `where` (an SQL filter; the default
# "1=1" matches everything). Returns a data frame, or NULL if nothing matches.
get_pods <- function(layer_id, where = "1=1", page_size = 2000) {
  # the service limits how many records one request returns, so ask for them in
  # pages, moving `offset` forward until there are none left
  pages <- list()
  offset <- 0
  repeat {
    # all fields, with point locations in Web Mercator (EPSG:3857, meters, not
    # longitude/latitude). Sorting by OBJECTID keeps the pages in a fixed order.
    url <- paste0(
      owrd, "/", layer_id, "/query?where=", URLencode(where, reserved = TRUE),
      "&outFields=*&returnGeometry=true&outSR=3857",
      "&orderByFields=OBJECTID&resultOffset=", offset,
      "&resultRecordCount=", page_size, "&f=json"
    )
    res <- fromJSON(url)
    # a failed query comes back as a normal response with an `error` entry
    if (!is.null(res$error)) stop(res$error$message)
    n <- NROW(res$features$attributes)
    if (n == 0) break
    # attributes and coordinates arrive separately; join them into one table
    pages[[length(pages) + 1]] <- cbind(
      X = res$features$geometry$x,
      Y = res$features$geometry$y,
      res$features$attributes
    )
    offset <- offset + n
    # exceededTransferLimit is TRUE when there are more records to fetch
    if (!isTRUE(res$exceededTransferLimit)) break
  }
  # stack the pages into one table
  out <- do.call(rbind, pages)
  if (is.null(out)) return(out)
  # ArcGIS returns dates as milliseconds since 1970
  for (col in intersect(c("priority_date", "rec_creation_date", "last_updt_date"), names(out))) {
    out[[col]] <- as.POSIXct(out[[col]] / 1000, origin = "1970-01-01", tz = "UTC")
  }
  # text fields are padded with spaces
  chr <- vapply(out, is.character, logical(1))
  out[chr] <- lapply(out[chr], trimws)
  out
}

# water sources to pull: the same six as the entrainment model. Names have to match
# the service's `source` field exactly, so other spellings and feeder creeks are
# not included.
sources <- c("NORTH FORK SPRAGUE RIVER", "SOUTH FORK SPRAGUE RIVER", "SPRAGUE RIVER",
             "ANNIE CREEK", "WOOD RIVER", "WILLIAMSON RIVER")
#
# Spencer Creek is pulled too, but is deliberately not in `sources`. Other creeks in
# Oregon are also named Spencer (for example, one that flows to the Siletz River),
# and `sources` only matches on the name. So it has its own condition in the filter
# below, which also requires the receiving water (`tributary_to`) to be the Klamath.

# the filter sent to the service (an SQL WHERE clause):
# source IN ('NORTH FORK SPRAGUE RIVER', ...) OR (Spencer Creek on the Klamath)
owrd_filter <- paste0("source IN (", paste0("'", sources, "'", collapse = ","), ")",
                      " OR (source = 'SPENCER CREEK' AND tributary_to LIKE 'KLAMATH%')")

# pull each layer and stack the results. A layer with no matching records returns
# NULL and adds nothing (currently the case for Agriculture). The use type of each
# record is in `use_code_description`.
divs <- do.call(rbind, lapply(layers, get_pods, where = owrd_filter))
