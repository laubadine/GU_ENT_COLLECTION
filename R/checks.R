# Data quality checks
# used packages: dplyr, stringr
#
# Each check_* returns a list whose first element is a named logical vector,
# and prints OK or PROBLEM. tar_read(<check>) gives the detail.


# Raw data ----------------------------------------------------------------

check_data <- function(field_raw, lab_raw, contrib_raw) {

  f_id <- pad_id(field_raw$catalogNumber)
  l_id <- pad_id(lab_raw$catalogNumber)
  f_id <- f_id[!is.na(f_id)]
  l_id <- l_id[!is.na(l_id)]

  lat <- suppressWarnings(as.numeric(field_raw$decimalLatitude))
  lon <- suppressWarnings(as.numeric(field_raw$decimalLongitude))
  dat <- suppressWarnings(as.Date(field_raw$eventDate))
  unc <- suppressWarnings(as.numeric(field_raw$coordinateUncertaintyInMeters))

  checks <- c(
    no_dupl_field    = !any(duplicated(f_id)),
    no_dupl_lab      = !any(duplicated(l_id)),
    # A Lab row with no Field row = determined but with no collection data:
    # its locality label would print empty
    lab_all_in_field = all(l_id %in% f_id),
    no_dupl_contrib  = !any(duplicated(trimws(contrib_raw$full_name))),
    dates_parse      = all(is.na(field_raw$eventDate) |
                           trimws(field_raw$eventDate) == "" | !is.na(dat)),
    dates_not_future = all(is.na(dat) | dat <= Sys.Date()),
    lat_in_range     = all(is.na(lat) | (lat >= -90  & lat <=  90)),
    lon_in_range     = all(is.na(lon) | (lon >= -180 & lon <= 180)),
    # Only one coordinate filled = interrupted data entry
    coords_paired    = all(is.na(lat) == is.na(lon)),
    # A coordinate with no uncertainty cannot be used: nothing says whether it
    # means this tree or this parish, and analyses routinely drop such records.
    # Deliberately NOT filled from a default anywhere: the right value depends
    # on how the coordinate was obtained -- 30 m at a trap station, 1500 m from
    # a village name -- so one default would claim a precision the record does
    # not have. An empty cell says "unknown"; a wrong 5 says "sure to 5 m".
    uncertainty_given = all(is.na(lat) | !is.na(unc))
  )

  no_uncertainty <- pad_id(field_raw$catalogNumber)[!is.na(lat) & is.na(unc)]

  if (all(checks)) {
    message("Data checks OK: no duplicates, every Lab row has its Field row, ",
            "dates and coordinates valid, every coordinate has an uncertainty.")
  } else {
    message("Data checks PROBLEM: ", paste(names(checks)[!checks], collapse = ", "))
  }

  list(
    checks        = checks,
    n_field       = length(f_id),
    n_lab         = length(l_id),
    dupl_field    = unique(f_id[duplicated(f_id)]),
    dupl_lab      = unique(l_id[duplicated(l_id)]),
    lab_orphans   = setdiff(l_id, f_id),
    bad_dates     = field_raw$eventDate[!is.na(field_raw$eventDate) &
                                        trimws(field_raw$eventDate) != "" & is.na(dat)],
    missing_coords = sum(is.na(lat) | is.na(lon)),
    # catalogNumbers with a coordinate but no uncertainty: fill these by hand,
    # with the value the method actually warrants.
    no_uncertainty = no_uncertainty
  )
}


# Geography ---------------------------------------------------------------

# stateProvince must hold a LANDSKAP (Sweden), a Bundesland (Germany) or a
# region in force since 2016 (France).
# An unrecognised value prints as-is ("DE Stolpen Helmsdorf" instead of
# "DE ST Helmsdorf"), and a wrong label pinned under a specimen is expensive
# to undo.
check_province <- function(specimens) {

  rows <- list()
  for (i in seq_len(nrow(specimens))) {
    sp   <- specimens[i, ]
    ctry <- if (is.na(sp$country)) "" else trimws(sp$country)
    prov <- sp$stateProvince
    if (is.na(prov) || trimws(prov) == "")       next
    if (!ctry %in% c("Sweden", "Germany", "France")) next

    # France prints the departement (county) on the label, as its number.
    # An unknown one would print in full, unnoticed -- so check it too.
    cnty <- if ("county" %in% names(specimens)) sp$county else NA
    if (ctry == "France" && !sef_known(cnty, FR_DEPARTEMENT))
      rows[[length(rows) + 1]] <- data.frame(
        catalogNumber = sp$catalogNumber, country = ctry,
        stateProvince = paste0("county = ", cnty),
        problem = "expected a French departement (Drome, Ain...)",
        stringsAsFactors = FALSE)

    if (sef_known(prov, SEF_PROVINCE))           next

    hint <- LAN_SPANNING[[trimws(prov)]]
    if (is.null(hint)) {
      hint <- switch(ctry,
        Sweden  = "expected a landskap (Vg, Bo, Ha...)",
        Germany = "expected a Bundesland (Sachsen-Anhalt...)",
        France  = paste("expected a region in force since 2016",
                        "(Auvergne-Rhone-Alpes...); the departement goes in county"))
    } else {
      hint <- paste0("this is a lan, it spans ", hint)
    }
    rows[[length(rows) + 1]] <- data.frame(
      catalogNumber = sp$catalogNumber, country = ctry,
      stateProvince = prov, problem = hint, stringsAsFactors = FALSE
    )
  }

  bad <- if (length(rows) > 0) do.call(rbind, rows) else
         data.frame(catalogNumber = character(0), country = character(0),
                    stateProvince = character(0), problem = character(0))

  checks <- c(all_province_known = nrow(bad) == 0)

  if (all(checks)) {
    message("Province checks OK: every stateProvince is a known landskap, ",
            "Bundesland or French region, every French county a departement.")
  } else {
    message("Province checks PROBLEM: ", nrow(bad),
            " unrecognised value(s) — tar_read(province_check)$bad")
  }

  list(checks = checks, bad = bad)
}


# Taxonomy ----------------------------------------------------------------

check_taxonomy <- function(specimens) {

  has    <- function(col) col %in% names(specimens)
  filled <- function(x)   !is.na(x) & trimws(x) != ""
  g   <- specimens$genus
  known_genus <- is.na(g) | trimws(g) == "" | g %in% GENUS_TAXONOMY$genus

  # Hand-entered order/family are expected as soon as a genus is not in
  # GENUS_TAXONOMY, i.e. as soon as a non-bee enters the collection
  fam <- if (has("family")) specimens$family else rep(NA_character_, nrow(specimens))
  ord <- if (has("order"))  specimens$order  else rep(NA_character_, nrow(specimens))
  # taxonRank must match the rank actually filled: claiming "species" with no
  # specific epithet makes a record say it is more precise than it is, and
  # GBIF takes it at its word.
  rank <- if (has("taxonRank")) tolower(trimws(specimens$taxonRank)) else
          rep(NA_character_, nrow(specimens))
  sp_filled  <- filled(specimens$specificEpithet)
  gen_filled <- filled(specimens$genus)
  rank_ok <- is.na(rank) | rank == "" |
    (rank %in% c("species", "subspecies") & sp_filled) |
    (rank == "genus"  & gen_filled) |
    (rank %in% c("subfamily", "family") & filled(fam)) |
    (rank == "order"  & filled(ord))

  need_manual <- !known_genus
  checks <- c(
    order_column_exists  = has("order"),
    rank_column_exists   = has("taxonRank"),
    all_genera_known     = all(known_genus),
    family_filled        = all(filled(fam)[need_manual]) || !any(need_manual),
    order_filled         = all(filled(ord)[need_manual]) || !any(need_manual),
    rank_matches_data    = all(rank_ok)
  )

  if (all(checks)) {
    message("Taxonomy checks OK: all genera known, order and family filled ",
            "where needed.")
  } else {
    message("Taxonomy checks PROBLEM: ", paste(names(checks)[!checks], collapse = ", "))
  }

  list(
    checks        = checks,
    unknown_genus = sort(unique(g[!known_genus])),
    n_specimens   = nrow(specimens),
    rank_mismatch = specimens$catalogNumber[!rank_ok],
    by_family     = sort(table(fam[filled(fam)]), decreasing = TRUE)
  )
}


# Sites gazetteer ---------------------------------------------------------

# The Sites tab is the single place a location is defined. A row that names a
# locationID inherits everything from it, written as values by the Apps Script.
#
# Values, not formulas, is what lets gazetteer rows and hand-entered rows share
# one sheet — but it also means a filled cell can be edited afterwards and
# silently drift from its source. Google Sheets cannot prevent that: data
# validation only fires on the cell being edited, and cannot require a cell to
# be non-empty. So the rule is enforced here instead.
check_sites <- function(field, sites) {

  if (is.null(sites) || nrow(sites) == 0)
    return(list(checks = c(sites_tab_present = FALSE),
                note = "No Sites tab — the gazetteer is not set up yet."))

  # Not %||% here: that operator is for single Config values and tests
  # is.na() on its argument, which fails on a whole column. All we need
  # is "use an empty column if the column is absent".
  code <- if (is.null(field$locationID)) rep("", nrow(field)) else
          trimws(as.character(field$locationID))
  code[is.na(code)] <- ""
  known <- trimws(as.character(sites$locationID))

  # 1. every locationID used must exist
  used    <- unique(code[code != ""])
  unknown <- setdiff(used, known)

  # 2. a dataset that appears in the gazetteer is one where every record is
  #    expected to cite a site. Derived, so adding a project needs no config.
  gaz_ds  <- unique(trimws(as.character(sites$datasetName)))
  gaz_ds  <- gaz_ds[!is.na(gaz_ds) & gaz_ds != ""]
  ds      <- if (is.null(field$datasetName)) rep("", nrow(field)) else
             trimws(as.character(field$datasetName))
  ds[is.na(ds)] <- ""
  needs_site <- ds %in% gaz_ds & code == ""

  # 3. filled values must still match their source
  carried <- intersect(names(sites), names(field))
  carried <- setdiff(carried, "locationID")
  # Two cells differ only if they differ as VALUES, not as text. read_tab()
  # reads every cell as character, which yields the DISPLAYED string, so one
  # and the same coordinate can arrive as "51.5097" from Sites and "51.50970"
  # from Field purely because the two columns carry different number formats.
  # Numbers are therefore compared as numbers, to about six significant
  # figures: a display difference passes, a trap moved by a metre does not.
  same_value <- function(a, b) {
    na_ <- suppressWarnings(as.numeric(a))
    nb_ <- suppressWarnings(as.numeric(b))
    if (!is.na(na_) && !is.na(nb_)) isTRUE(all.equal(na_, nb_, tolerance = 1e-6))
    else identical(a, b)
  }

  drift   <- list()
  for (i in which(code != "" & code %in% known)) {
    src <- sites[match(code[i], known), , drop = FALSE]
    for (cl in carried) {
      a <- trimws(as.character(field[[cl]][i]))
      b <- trimws(as.character(src[[cl]][1]))
      if (is.na(a)) a <- ""; if (is.na(b)) b <- ""
      if (b != "" && !same_value(a, b))
        drift[[length(drift) + 1]] <- data.frame(
          catalogNumber = field$catalogNumber[i], locationID = code[i],
          column = cl, in_sheet = a, in_gazetteer = b,
          stringsAsFactors = FALSE)
    }
  }
  drift <- if (length(drift)) do.call(rbind, drift) else
           data.frame(catalogNumber = character(0), locationID = character(0),
                      column = character(0), in_sheet = character(0),
                      in_gazetteer = character(0))

  checks <- c(
    sites_tab_present = TRUE,
    all_codes_known   = length(unknown) == 0,
    dataset_has_site  = !any(needs_site),
    no_drift          = nrow(drift) == 0
  )

  if (all(checks)) {
    message("Site checks OK: ", length(used), " site(s) used, all known, ",
            "no row drifted from the gazetteer.")
  } else {
    message("Site checks PROBLEM: ", paste(names(checks)[!checks], collapse = ", "))
    if (length(unknown))
      message("  unknown locationID: ", paste(unknown, collapse = ", "))
    if (any(needs_site))
      message("  ", sum(needs_site), " row(s) in a gazetteer dataset with no ",
              "locationID — tar_read(site_check)$missing_site")
    if (nrow(drift))
      message("  ", nrow(drift), " cell(s) edited away from the gazetteer — ",
              "tar_read(site_check)$drift")
  }

  list(checks = checks, unknown = unknown, drift = drift,
       missing_site = field$catalogNumber[needs_site],
       n_sites_used = length(used))
}


# Labels ------------------------------------------------------------------

# Does every line of label 1 fit before truncation? An over-long line prints
# with an ellipsis, so nothing reads as complete-but-wrong, but
# "DE ST Altmarkkreis Sa..." pinned under a specimen is worth knowing about
# before the sheet goes to the printer. The text comes from locality_lines()
# in R/labels.R, so this measures exactly what gets printed.
check_labels <- function(specimens) {

  # Same layout as the drawing: locality_layout() in R/labels.R.
  rows <- list()
  for (i in seq_len(nrow(specimens))) {
    sp <- specimens[i, ]
    L  <- locality_layout(sp)
    if (length(L$cut) == 0) next
    ll <- locality_lines(sp)
    shown <- c(L$top, L$top_bold2, L$above, L$below)
    rows[[length(rows) + 1]] <- data.frame(
      catalogNumber = sp$catalogNumber,
      line          = paste(L$cut, collapse = " + "),
      full_text     = paste(ll[[1]]$text, "|", ll[[2]]$text),
      printed_as    = paste(shown[shown != ""], collapse = " / "),
      stringsAsFactors = FALSE
    )
  }

  bad <- if (length(rows) > 0) do.call(rbind, rows) else
         data.frame(catalogNumber = character(0), line = character(0),
                    full_text = character(0), printed_as = character(0))

  checks <- c(all_labels_fit = nrow(bad) == 0)

  if (all(checks)) {
    message("Label checks OK: every locality label fits, nothing is cut.")
  } else {
    message("Label checks PROBLEM: ", nrow(bad),
            " line(s) will print cut \u2014 shorten them in the Sheet. ",
            "tar_read(label_check)$bad")
  }

  list(checks = checks, bad = bad)
}


# Geography against the coordinates ---------------------------------------

# check_province() asks whether stateProvince is a REAL landskap. This asks
# whether it is the RIGHT one: a record labelled "Halland" with coordinates in
# Smaland passes that check and fails this one. Only the coordinates settle
# it -- see R/geo_derive.R.
#
# Reports; never writes. scripts/enrich/landskap.R does the writing, after a
# preview. Non-Swedish rows are skipped: swemapdata holds Swedish borders.
check_geography <- function(specimens) {

  filled <- function(x) !is.na(x) & trimws(x) != ""
  has    <- function(col) col %in% names(specimens)

  # The Sheet may hold "Vastergotland" where swemapdata holds the diacritics.
  # Compare on a folded form so an accent is not reported as a disagreement.
  fold <- function(x) chartr("\u00e5\u00e4\u00f6\u00fc\u00e9\u00e8", "aaouee",
                             trimws(tolower(as.character(x))))

  empty <- data.frame(catalogNumber = character(0), term = character(0),
                      in_sheet = character(0), from_coordinates = character(0),
                      note = character(0), stringsAsFactors = FALSE)

  ctry <- if (has("country")) specimens$country else rep(NA_character_, nrow(specimens))
  lat  <- suppressWarnings(as.numeric(specimens$decimalLatitude))
  lon  <- suppressWarnings(as.numeric(specimens$decimalLongitude))
  testable <- filled(ctry) & trimws(ctry) == "Sweden" & !is.na(lat) & !is.na(lon)

  # A fork of this repo for a non-Swedish collection must still run.
  if (!requireNamespace("sf", quietly = TRUE) ||
      !requireNamespace("swemapdata", quietly = TRUE)) {
    message("Geography check SKIPPED: sf and swemapdata are not installed. ",
            "renv::restore() enables it.")
    return(list(checks = c(geography_checked = NA), bad = empty))
  }
  if (!any(testable)) {
    message("Geography check OK: no Swedish record with coordinates to test.")
    return(list(checks = c(geography_matches_coordinates = TRUE), bad = empty))
  }

  got <- derive_swe_areas(ifelse(testable, lat, NA_real_),
                          ifelse(testable, lon, NA_real_),
                          levels = c("landskap", "lan"))

  prov <- if (has("stateProvince")) specimens$stateProvince else rep(NA_character_, nrow(specimens))
  cnty <- if (has("county"))        specimens$county        else rep(NA_character_, nrow(specimens))

  rows <- list()
  for (i in which(testable)) {

    # Outside every polygon by more than the snap distance: here the
    # coordinates are the suspect, not the name.
    if (is.na(got$landskap[i])) {
      far <- got$landskap_snap_m[i]
      rows[[length(rows) + 1]] <- data.frame(
        catalogNumber = pad_id(specimens$catalogNumber[i]),
        term = "stateProvince",
        in_sheet = if (is.na(prov[i])) "" else as.character(prov[i]),
        from_coordinates = "",
        note = if (is.na(far)) "no landskap for these coordinates" else
               sprintf("coordinates %.0f m outside every landskap", far),
        stringsAsFactors = FALSE)
      next
    }

    if (filled(prov[i]) && fold(prov[i]) != fold(got$landskap[i]))
      rows[[length(rows) + 1]] <- data.frame(
        catalogNumber = pad_id(specimens$catalogNumber[i]),
        term = "stateProvince", in_sheet = as.character(prov[i]),
        from_coordinates = got$landskap[i],
        note = "Sheet disagrees with the coordinates", stringsAsFactors = FALSE)

    if (filled(cnty[i]) && !is.na(got$lan[i]) &&
        fold(cnty[i]) != fold(got$lan[i]))
      rows[[length(rows) + 1]] <- data.frame(
        catalogNumber = pad_id(specimens$catalogNumber[i]),
        term = "county", in_sheet = as.character(cnty[i]),
        from_coordinates = got$lan[i],
        note = "Sheet disagrees with the coordinates", stringsAsFactors = FALSE)
  }

  bad    <- if (length(rows) > 0) do.call(rbind, rows) else empty
  checks <- c(geography_matches_coordinates = nrow(bad) == 0)

  if (all(checks)) {
    message("Geography check OK: ", sum(testable),
            " Swedish record(s) agree with their coordinates.")
  } else {
    message("Geography check PROBLEM: ", nrow(bad),
            " disagreement(s) \u2014 tar_read(geography_check)$bad")
  }

  list(checks = checks, bad = bad)
}
