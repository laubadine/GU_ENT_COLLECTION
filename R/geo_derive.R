# ============================================================
#  Swedish administrative areas from coordinates
#
#  The only reliable direction. A lan spans several landskap, and a kommun can
#  straddle a landskap boundary, so no one of these names derives from
#  another -- but all of them derive from a coordinate.
#
#  Used by scripts/enrich/landskap.R to FILL and by check_geography() in
#  R/checks.R to COMPARE. One implementation, so the check cannot drift away
#  from what the script writes.
#
#  Borders: swemapdata (Lantmateriet, CC0). Its datasets include landskap,
#  lan, kommuner, socknar, distrikt and the NUTS levels.
# ============================================================

# A coastal point can fall a few metres outside the polygon because of the
# resolution of the coastline. The nearest area is then accepted, but only
# under this distance, and the distance is reported.
SWE_MAX_SNAP_M <- 500


# swemapdata keeps its areas as DATASETS in data/, not as exported objects,
# so asNamespace() does not see them: they must be loaded with utils::data().
swe_dataset <- function(nm) {
  e <- new.env(parent = emptyenv())
  utils::data(list = nm, package = "swemapdata", envir = e)
  if (!exists(nm, envir = e, inherits = FALSE))
    stop("swemapdata has no dataset called '", nm, "'.\n",
         "  Available: ",
         paste(utils::data(package = "swemapdata")$results[, "Item"],
               collapse = ", "), call. = FALSE)
  get(nm, envir = e, inherits = FALSE)
}


# Which column of a swemapdata dataset holds the area name. "name" in the
# ones we use; fall back to the first character column rather than failing,
# since the package may rename or add datasets.
swe_name_col <- function(x) {
  if ("name" %in% names(x)) return("name")
  chr <- names(x)[vapply(sf::st_drop_geometry(x), is.character, logical(1))]
  if (length(chr) == 0)
    stop("No name column found in this swemapdata dataset.", call. = FALSE)
  chr[1]
}


# lat, lon : numeric vectors of equal length; NA where unknown.
# levels   : swemapdata dataset names, e.g. c("landskap", "lan").
#
# Returns a data frame with nrow == length(lat) and, per level, a column of
# area names plus "<level>_snap_m": the distance to the nearest polygon when
# the point fell outside every one of them, NA when it fell inside.
# A name is NA when there are no coordinates, or when the nearest polygon is
# further than snap_m -- which usually means the coordinates are wrong.
derive_swe_areas <- function(lat, lon,
                             levels = c("landskap", "lan"),
                             snap_m = SWE_MAX_SNAP_M) {

  absent <- c("sf", "swemapdata")[!c(requireNamespace("sf", quietly = TRUE),
                                     requireNamespace("swemapdata", quietly = TRUE))]
  if (length(absent))
    stop("derive_swe_areas() needs: ", paste(absent, collapse = ", "), "\n",
         "  renv::restore()", call. = FALSE)

  lat <- suppressWarnings(as.numeric(lat))
  lon <- suppressWarnings(as.numeric(lon))
  n   <- length(lat)

  out <- data.frame(row.names = seq_len(n))
  for (lv in levels) {
    out[[lv]]                   <- rep(NA_character_, n)
    out[[paste0(lv, "_snap_m")]] <- rep(NA_real_, n)
  }

  have <- which(!is.na(lat) & !is.na(lon))
  if (length(have) == 0) return(out)

  pts_wgs <- sf::st_as_sf(
    data.frame(lon = lon[have], lat = lat[have]),
    coords = c("lon", "lat"), crs = 4326
  )

  for (lv in levels) {
    areas <- swe_dataset(lv)
    nmcol <- swe_name_col(areas)
    # Read the CRS from the data, never assume it
    pts   <- sf::st_transform(pts_wgs, sf::st_crs(areas))

    hit <- sf::st_within(pts, areas, sparse = TRUE)

    for (k in seq_along(have)) {
      i <- have[k]
      h <- hit[[k]]
      if (length(h) >= 1) {
        out[[lv]][i] <- as.character(areas[[nmcol]][h[1]])
      } else {
        nr <- sf::st_nearest_feature(pts[k, ], areas)
        d  <- as.numeric(sf::st_distance(pts[k, ], areas[nr, ]))
        out[[paste0(lv, "_snap_m")]][i] <- d
        if (d <= snap_m) out[[lv]][i] <- as.character(areas[[nmcol]][nr])
      }
    }
  }

  out
}
