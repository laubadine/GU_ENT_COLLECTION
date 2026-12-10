# Build the specimen table from the Sheet tabs
# used packages: dplyr, stringr, lubridate


# ── Join field + lab + taxonomy, build all derived fields ─────────────────────
build_specimens <- function(field, lab, contrib, cfg) {

  # Pad BOTH sides before the join: "43" does not match "0000043".
  field$catalogNumber <- pad_id(field$catalogNumber)
  lab$catalogNumber   <- pad_id(lab$catalogNumber)

  # Create order/family empty if the Sheet lacks them: without a family column
  # in lab, the join suffix below never applies and family_entered never exists.
  if (!"order"  %in% names(lab)) lab$order  <- NA_character_
  if (!"family" %in% names(lab)) lab$family <- NA_character_

  specimens <- lab |>

    # Join lab with field data by specimen ID
    left_join(field, by = "catalogNumber", relationship = "one-to-one") |>

    # family/tribe from the genus. suffix: the hand-entered family becomes
    # family_entered, the looked-up one keeps the name family.
    left_join(GENUS_TAXONOMY, by = "genus", suffix = c("_entered", "")) |>

    # Looked-up family wins (it comes from a checked table); the hand-entered
    # one covers everything GENUS_TAXONOMY does not know.
    mutate(family = coalesce(family, family_entered)) |>

    mutate(
      # The most precise name available. case_when stops at the first match,
      # so branches run from most to least precise and halt at the rank
      # actually reached. The family and order branches matter: a specimen
      # determined only to family has no genus, and would otherwise lose it.
      scientificName = case_when(
        !is.na(infraspecificEpithet) & infraspecificEpithet != "" ~
          paste(genus, specificEpithet, infraspecificEpithet),
        !is.na(specificEpithet) & specificEpithet != "" ~
          paste(genus, specificEpithet),
        # Bare name, no "sp.": what the GBIF backbone matches best. "sp." is
        # a label convention, added by make_det_grob() at print time.
        !is.na(genus)  & genus  != "" ~ genus,
        !is.na(family) & family != "" ~ family,
        !is.na(order)  & order  != "" ~ order,
        TRUE ~ "indet."
      ),

      # Build associatedTaxa from split flower columns (Darwin Core format)
      associatedTaxa = case_when(
        !is.na(flowerTaxon) & flowerTaxon != "" &
          !is.na(flowerRelation) & flowerRelation != "" ~
          paste0('{"', flowerRelation, '":"', flowerTaxon, '"}'),
        !is.na(flowerTaxon) & flowerTaxon != "" ~
          paste0('{"visits flowers of":"', flowerTaxon, '"}'),
        TRUE ~ NA_character_
      ),

      # Split event date into year/month/day (required by Darwin Core)
      event_date_parsed = suppressWarnings(as.Date(eventDate)),
      year  = as.character(year(event_date_parsed)),
      month = as.character(month(event_date_parsed)),
      day   = as.character(day(event_date_parsed)),

      # Short initials for label (full name stays in sheet for GBIF)
      collector_initials  = sapply(recordedBy,   make_initials),
      identifier_initials = sapply(identifiedBy, make_initials),

      # ORCIDs resolved from Contributors sheet (used at GBIF export only)
      recordedByID   = sapply(recordedBy,   resolve_orcid, contrib_df = contrib),
      identifiedByID = sapply(identifiedBy, resolve_orcid, contrib_df = contrib),

      # Extract year from dateIdentified for determination line on label
      det_year = str_extract(as.character(dateIdentified), "^\\d{4}"),

      # Sex abbreviation for label
      sex_label = case_when(
        tolower(sex) == "female" ~ "F",
        tolower(sex) == "male"   ~ "M",
        TRUE ~ ""
      ),

      # Collection code and ID for labels (from Config sheet)
      lbl_institution = cfg[["institutionCode"]] %||% "GB",
      lbl_collection  = cfg[["collectionCode"]]  %||% "APO",
      lbl_id          = catalogNumber
    )

  specimens
}
