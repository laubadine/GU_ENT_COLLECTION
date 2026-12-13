# ============================================================
#  Enrich: fill missing scientificNameAuthorship
#
#  Looks the author and year of each species up in the GBIF backbone and
#  writes them into the Lab tab where the cell is empty.
#
#  A wrong species name returns a wrong author rather than nothing, so the
#  lookup is restricted to rank == "SPECIES" and the preview table is worth
#  reading before writing.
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
sheet_url <- start_script(c("googlesheets4", "rgbif", "dplyr", "stringr"))

# ── 1. Settings ───────────────────────────────────────────────────────────────
PREVIEW <- TRUE   # TRUE = show what would change; FALSE = write it


# ── 2. Read Lab data ──────────────────────────────────────────────────────────
lab <- read_sheet(sheet_url, sheet = "Lab", col_types = "c")
lab <- lab |> mutate(sheet_row = row_number() + 1)  # +1 because row 1 = header

# ── 3. Find rows needing an author ────────────────────────────────────────────
# Need: genus + species present, authorship blank
to_fill <- lab |>
  filter(
    !is.na(genus) & trimws(genus) != "",
    !is.na(specificEpithet) & trimws(specificEpithet) != "",
    is.na(scientificNameAuthorship) | trimws(scientificNameAuthorship) == ""
  )

if (nrow(to_fill) == 0) {
  message("Nothing to fill — every identified specimen already has an author.")
} else {
  message(sprintf("%d row(s) need an author.\n", nrow(to_fill)))

  # ── 4. Look up each unique species on GBIF ──────────────────────────────────
  # Deduplicate so we query each species only once
  species_list <- to_fill |>
    mutate(full_species = paste(genus, specificEpithet)) |>
    distinct(full_species) |>
    pull(full_species)

  message("Querying GBIF for authors...")
  authors <- sapply(species_list, function(sp) {
    result <- tryCatch(
      name_backbone(name = sp, rank = "species"),
      error = function(e) NULL
    )
    if (is.null(result)) return(NA_character_)

    # Reject non-species matches: if GBIF could not find the species it
    # returns a higher rank (Genus, Family, ... Animalia). Only accept
    # an exact species-level match.
    matched_rank <- if ("rank" %in% names(result)) toupper(result$rank[1]) else ""
    match_type   <- if ("matchType" %in% names(result)) result$matchType[1] else ""
    if (matched_rank != "SPECIES" || match_type == "NONE") {
      return(NA_character_)
    }

    # GBIF gives scientificName (with author) and canonicalName
    # (without author). The author is the difference between the two.
    sci <- if ("scientificName" %in% names(result)) result$scientificName[1] else NA
    can <- if ("canonicalName"  %in% names(result)) result$canonicalName[1]  else NA

    if (!is.na(sci) && !is.na(can)) {
      # Remove the canonical name from the full name -> leaves the author
      author <- str_trim(str_remove(sci, fixed(can)))
      if (author != "") return(author)
    }

    # Fallback: some GBIF responses have an explicit authorship field
    if ("authorship" %in% names(result)) {
      a <- result$authorship[1]
      if (!is.na(a) && a != "") return(a)
    }

    NA_character_
  })
  names(authors) <- species_list

  # ── 5. Report ──────────────────────────────────────────────────────────────
  message("\n── Author lookup results ────────────────────────────────────────")
  for (sp in species_list) {
    a <- authors[[sp]]
    if (is.na(a) || a == "")
      message(sprintf("[NOT FOUND] %s", sp))
    else
      message(sprintf("[OK]        %s  ->  %s", sp, a))
  }
  message("──────────────────────────────────────────────────────────────────\n")

  # ── 6. Write back to sheet ──────────────────────────────────────────────────
  if (PREVIEW) {
    message("PREVIEW MODE — nothing written.")
    message("Set PREVIEW <- FALSE and rerun to write these authors.")
  } else {
    # scientificNameAuthorship column in Lab
    # Lab column order (from 01_create_sheet.R):
    # A catalogNumber, B idStatus, C genus, D specificEpithet,
    # E infraspecificEpithet, F scientificNameAuthorship, ...
    col_auth <- "F"

    n_written <- 0
    for (i in seq_len(nrow(to_fill))) {
      r  <- to_fill[i, ]
      sp <- paste(r$genus, r$specificEpithet)
      a  <- authors[[sp]]
      if (is.na(a) || a == "") next   # skip species not found

      range_write(sheet_url, data.frame(a),
                  sheet = "Lab",
                  range = paste0(col_auth, r$sheet_row),
                  col_names = FALSE, reformat = FALSE)
      n_written <- n_written + 1
      Sys.sleep(0.3)  # gentle on the API
    }
    message(sprintf("Done. %d author(s) written to the sheet.", n_written))
  }
}
