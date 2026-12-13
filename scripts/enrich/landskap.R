# ============================================================
#  Enrich: derive the Swedish landskap from the coordinates
#
#  Rule: Swedish stateProvince is the LANDSKAP (historical province), never
#  the LAN (modern county). SEF and Artportalen apply the same rule.
#
#  No conversion: "Vastra Gotaland" spans three landskap. And a boundary can
#  run through one town -- in Goteborg the Gota alv divides Vastergotland from
#  Bohuslan -- so the answer comes from the coordinates, not the municipality.
#  Hence this script.
#
#  Landskap borders are geographic, so the only exact answer is a
#  point-in-polygon test on the specimen's coordinates. That is what this does.
#
#  Borders: swemapdata::landskap, from Lantmateriet (CC0), reworked by
#  github.com/perliedman/svenska-landskap
#
#  Sweden only. German records keep their Bundesland untouched.
#
#  Usage:  PREVIEW <- TRUE, read the table, then PREVIEW <- FALSE and rerun.
# ============================================================

# start_script() lives in R/sheet.R and does the rest, IN THIS ORDER:
# checks the packages (it never installs -- the project is under renv and
# installing on the fly drifts from renv.lock), attaches them, loads the rest
# of R/, then authenticates and returns the Sheet URL. Do NOT call
# tar_source() before it: see the comment inside start_script().
if (!file.exists("R/sheet.R"))
  stop("Run this from the root of GU_ENT_COLLECTION.", call. = FALSE)
source("R/sheet.R")
sheet_url <- start_script(c("googlesheets4", "sf", "dplyr"))

# swemapdata is not on CRAN; it is recorded in renv.lock with its GitHub
# origin, so renv::restore() fetches it. Checked here rather than installed,
# for the same reason as the packages above.
if (!requireNamespace("swemapdata", quietly = TRUE))
  stop("Missing package: swemapdata (landskap borders).\n",
       "  renv::restore()\n",
       "  or, to add it:  renv::install(\"borstell/swemapdata\") ; renv::snapshot()",
       call. = FALSE)

# ── Configuration ─────────────────────────────────────────────────────────────
PREVIEW <- TRUE     # TRUE = show what would change; FALSE = write it

# A coastal site can fall a few metres outside the polygon because of the
# resolution of the coastline. The nearest landskap is then accepted, but only
# under this distance, and it is reported.
MAX_SNAP_M <- 500

landskap <- swemapdata::landskap
message(sprintf("Borders loaded: %d landskap, CRS %s",
                nrow(landskap), sf::st_crs(landskap)$input))

# ── Read the Sheet ────────────────────────────────────────────────────────────

field <- read_sheet(sheet_url, sheet = "Field", col_types = "c")

# Position of the stateProvince column, to write it back later
col_i <- match("stateProvince", names(field))
if (is.na(col_i)) stop("No stateProvince column in the Field tab.")
col_at <- col_letter(col_i)         # from R/sheet.R, handles AA, AB...
message(sprintf("stateProvince = column %s", col_at))

# ── Pick the rows this can work on ────────────────────────────────────────────
# Sweden ONLY: the borders loaded are Swedish. German specimens keep their
# Bundesland exactly as it is.
lat <- suppressWarnings(as.numeric(field$decimalLatitude))
lon <- suppressWarnings(as.numeric(field$decimalLongitude))

ok <- !is.na(lat) & !is.na(lon) &
      !is.na(field$country) & trimws(field$country) == "Sweden"

message(sprintf("\n%d Swedish row(s) with coordinates, out of %d",
                sum(ok), nrow(field)))

if (sum(ok) == 0) {
  message("Nothing to do. Check that country = 'Sweden' and that the ",
          "coordinates are filled in.")
} else {

  # ── Point in polygon ────────────────────────────────────────────────────────
  pts <- sf::st_as_sf(
    data.frame(row_idx = which(ok), lon = lon[ok], lat = lat[ok]),
    coords = c("lon", "lat"), crs = 4326
  ) |>
    sf::st_transform(sf::st_crs(landskap))   # read the CRS, never assume it

  hit  <- sf::st_within(pts, landskap, sparse = TRUE)
  derived <- rep(NA_character_, nrow(pts))
  snapped <- rep(NA_real_,      nrow(pts))

  for (i in seq_len(nrow(pts))) {
    h <- hit[[i]]
    if (length(h) >= 1) {
      derived[i] <- landskap$name[h[1]]
    } else {
      # Outside every polygon: take the nearest one, if it is close enough.
      nr <- sf::st_nearest_feature(pts[i, ], landskap)
      d  <- as.numeric(sf::st_distance(pts[i, ], landskap[nr, ]))
      snapped[i] <- d
      if (d <= MAX_SNAP_M) derived[i] <- landskap$name[nr]
    }
  }

  # ── Control table ───────────────────────────────────────────────────────────
  cmp <- data.frame(
    id      = field$catalogNumber[ok],
    current = ifelse(is.na(field$stateProvince[ok]), "",
                     field$stateProvince[ok]),
    derived = ifelse(is.na(derived), "-- NONE --", derived),
    # "" when the landskap has no SEF code. Lappland is the case: SEF
    # subdivides it into five lappmarks. sef_known() tells "found in the
    # table" apart from "handed back unchanged for want of anything better".
    code    = vapply(derived, function(x) {
                if (is.na(x)) return("")
                if (!sef_known(x, SEF_PROVINCE)) return("")
                sef_code(x, SEF_PROVINCE)
              }, character(1), USE.NAMES = FALSE),
    snap_m  = ifelse(is.na(snapped), "", sprintf("%.0f m", snapped)),
    stringsAsFactors = FALSE
  )
  cmp$change <- ifelse(trimws(cmp$current) == trimws(cmp$derived),
                       "", "  <-- CHANGE")

  message("\n--- Landskap derived from the coordinates ---")
  print(cmp, row.names = FALSE)

  # Warnings that need a human decision
  if (any(cmp$code == "" & cmp$derived != "-- NONE --")) {
    bad <- unique(cmp$derived[cmp$code == "" & cmp$derived != "-- NONE --"])
    message("\nNo SEF code for: ", paste(bad, collapse = ", "))
    if ("Lappland" %in% bad)
      message("  Lappland has no single SEF code: SEF subdivides it into ",
              "five lappmarks (As, Ly, Pi, Lu, To). Choose one by hand.")
  }
  if (any(!is.na(snapped) & snapped > MAX_SNAP_M))
    message(sprintf("\n%d point(s) further than %d m from any landskap - ",
                    sum(!is.na(snapped) & snapped > MAX_SNAP_M), MAX_SNAP_M),
            "the coordinates are probably wrong. Check them.")
  if (any(!is.na(snapped) & snapped <= MAX_SNAP_M))
    message(sprintf("\n%d point(s) outside every polygon but attached to the ",
                    sum(!is.na(snapped) & snapped <= MAX_SNAP_M)),
            "nearest landskap (coastal site, expected).")

  # ── Write ───────────────────────────────────────────────────────────────────
  if (PREVIEW) {
    message("\nPREVIEW = TRUE: nothing was written.")
    message("Read the table, then set PREVIEW <- FALSE and rerun.")
  } else {
    # Only the rows where a landskap was actually found are overwritten.
    new_col <- field$stateProvince
    found   <- which(ok)[!is.na(derived)]
    new_col[found] <- derived[!is.na(derived)]

    range_write(
      sheet_url, sheet = "Field",
      data  = data.frame(stateProvince = new_col),
      range = paste0(col_at, "1"),
      col_names = TRUE, reformat = FALSE
    )
    message(sprintf("\nWrote: %d row(s) updated in stateProvince.",
                    length(found)))
    message("Run targets::tar_make() to refresh data/field.csv.")
  }
}
