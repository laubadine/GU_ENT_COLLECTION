# ============================================================
#  Enrich: geocode missing coordinates
#
#  Fills decimalLatitude / decimalLongitude from the locality text where they
#  are blank, using OpenStreetMap via tidygeocoder.
#
#  coordinateUncertaintyInMeters is NEVER touched. A geocoded point and a GPS
#  reading taken at the net are not the same measurement, and only you know
#  how wide the first one really is.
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
sheet_url <- start_script(c("googlesheets4", "tidygeocoder", "dplyr",
                            "stringr", "purrr"))

# ── 1. Settings ───────────────────────────────────────────────────────────────
PREVIEW <- TRUE   # TRUE = show what would change; FALSE = write it
# (coordinateUncertaintyInMeters is NOT changed by this script — set it yourself)


# ── 2. Read Field data ────────────────────────────────────────────────────────
field <- read_sheet(sheet_url, sheet = "Field", col_types = "c")
field <- field |> mutate(sheet_row = row_number() + 1)  # row 1 = header

# ── 3. Find rows needing geocoding ────────────────────────────────────────────
# Need: has locality, has country, but no latitude
to_geocode <- field |>
  filter(
    # needs a country AND at least a locality OR a county to geocode
    !is.na(country) & trimws(country) != "",
    (!is.na(locality) & trimws(locality) != "") |
      (!is.na(county) & trimws(county) != ""),
    # only rows still missing coordinates
    is.na(decimalLatitude) | trimws(decimalLatitude) == ""
  )

# Stop cleanly if there is nothing to do (works in a plain R script)
if (nrow(to_geocode) == 0) {
  stop("Nothing to geocode — all rows with an address already have coordinates.")
}

message(sprintf("%d row(s) to geocode.\n", nrow(to_geocode)))

# ── 4. Build full address string and geocode ─────────────────────────────────
to_geocode <- to_geocode |>
  mutate(
    full_address = paste(
      na_if(locality, ""),
      na_if(county, ""),
      na_if(stateProvince, ""),
      na_if(country, ""),
      sep = ", "
    ) |>
      str_replace_all("NA, |, NA", "") |>
      str_squish()
  )

message("Geocoding via OpenStreetMap (1 request/sec)...")
geo_results <- to_geocode |>
  geocode(address = full_address, method = "osm",
          lat = geo_lat, long = geo_long, full_results = TRUE)

# ── 5. Validate results ───────────────────────────────────────────────────────
geo_results <- geo_results |>
  mutate(
    osm_country = if ("country" %in% names(geo_results)) country else NA_character_,
    valid = !is.na(geo_lat) & !is.na(geo_long),
    country_ok = is.na(osm_country) |
                 str_detect(tolower(osm_country), tolower(country)) |
                 str_detect(tolower(country), tolower(osm_country))
  )

# ── 6. Report ─────────────────────────────────────────────────────────────────
message("\n── Geocoding results ────────────────────────────────────────────────")
for (i in seq_len(nrow(geo_results))) {
  r <- geo_results[i, ]
  status <- if (!r$valid) "FAILED - no result"
            else if (!r$country_ok) sprintf("CHECK - got %s, expected %s",
                                            r$osm_country, r$country)
            else "OK"
  message(sprintf("[%s] %s", r$catalogNumber, r$full_address))
  if (r$valid)
    message(sprintf("     -> %.5f, %.5f  (%s)", r$geo_lat, r$geo_long, status))
  else
    message(sprintf("     -> %s", status))
}
message("─────────────────────────────────────────────────────────────────────\n")

# ── 7. Write back to sheet (only valid + country_ok results) ─────────────────
if (PREVIEW) {
  message("PREVIEW MODE — nothing written.")
  message("Set PREVIEW <- FALSE and rerun to write these coordinates.")
} else {
  writeable <- geo_results |> filter(valid, country_ok)

  if (nrow(writeable) == 0) {
    message("No valid results to write.")
  } else {
    message(sprintf("Writing %d geocoded coordinate(s) to the sheet...",
                    nrow(writeable)))

    # Column letters in Field sheet (must match 01_create_sheet.R order)
    col_lat  <- "J"
    col_long <- "K"
      col_geop <- "M"
    col_rem  <- "P"

    for (i in seq_len(nrow(writeable))) {
      r <- writeable[i, ]
      rw <- r$sheet_row

      range_write(sheet_url, data.frame(round(r$geo_lat, 5)),
                  sheet = "Field", range = paste0(col_lat, rw),
                  col_names = FALSE, reformat = FALSE)
      range_write(sheet_url, data.frame(round(r$geo_long, 5)),
                  sheet = "Field", range = paste0(col_long, rw),
                  col_names = FALSE, reformat = FALSE)
      # NOTE: coordinateUncertaintyInMeters is left untouched on purpose —
      # your manually entered value is preserved. Fill it yourself if blank.
      range_write(sheet_url, data.frame("geocoded from address"),
                  sheet = "Field", range = paste0(col_geop, rw),
                  col_names = FALSE, reformat = FALSE)

      existing <- r$occurrenceRemarks
      note <- "coordinates geocoded from address"
      new_rem <- if (is.na(existing) || trimws(existing) == "")
                   note else paste0(existing, " | ", note)
      range_write(sheet_url, data.frame(new_rem),
                  sheet = "Field", range = paste0(col_rem, rw),
                  col_names = FALSE, reformat = FALSE)

      Sys.sleep(0.3)
    }
    message("Done. Geocoded coordinates written to the sheet.")
  }
}
