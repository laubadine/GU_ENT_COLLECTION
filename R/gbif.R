# Darwin Core export for GBIF
# used packages: dplyr, readr


# Export ------------------------------------------------------------------

# occurrenceID must be STABLE across exports. GBIF uses it to match records
# between versions of a dataset: if it changes, the old record counts as
# deleted and its gbif.org URL stops working.
#
# So it is DERIVED from the triplet, not drawn at random. The same specimen
# always yields the same identifier, with nothing to store and nothing that can
# drift. GBIF accepts this urn:catalog: form and tells publishers already using
# it not to worry.
#
# The triplet itself stays in three separate columns, and is only reassembled
# here and on the human-readable label.
#
# THE PRICE: three values freeze on the day the dataset is first published to
# GBIF — institutionCode, collectionCode, and ID_WIDTH. Change any of them
# afterwards and every occurrenceID changes with it, which is the breakage this
# whole arrangement exists to avoid. Before publication they are free to change
# (GB/APO -> GU/ENT cost nothing). After it, they are permanent.
export_dwc <- function(specimens, cfg, datasets = NULL, sites = NULL,
                       path = "export/GU_ENT_DarwinCore.csv") {

  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)

  # Darwin Core is one flat table, but some of its terms describe the PROJECT a
  # specimen belongs to (its protocol, its effort, who holds the rights) and one
  # describes its SITE. Those live once in the Datasets and Sites tabs rather
  # than being retyped on 35 rows, and are joined here, at the only point where
  # the flat table is actually built.
  #
  # FIELD ALWAYS WINS. A cell filled for one specimen is more specific than a
  # value covering a whole project, so a table value is used only where the
  # specimen's own cell is empty. Wilhelm's study is the case in point: every
  # specimen but one came from a pan trap, and that one keeps its own
  # samplingProtocol instead of inheriting the project's.

  # Read a column that may not exist, and prefer the first non-empty value.
  col    <- function(d, nm) if (nm %in% names(d)) as.character(d[[nm]])
                            else rep(NA_character_, nrow(d))
  prefer <- function(a, b) ifelse(is.na(a) | trimws(a) == "", b, a)

  # A lookup table must have one row per key. Both tabs carry blank trailing
  # rows, and a left_join matches NA to NA, so the blanks are dropped first --
  # otherwise relationship = "many-to-one" fails on them.
  lookup <- function(tbl, key, cols) {
    if (is.null(tbl) || nrow(tbl) == 0 || !key %in% names(tbl)) return(NULL)
    out <- tbl[!is.na(tbl[[key]]) & trimws(as.character(tbl[[key]])) != "",
               intersect(c(key, cols), names(tbl)), drop = FALSE]
    if (nrow(out) == 0 || ncol(out) < 2) return(NULL)
    names(out)[names(out) != key] <- paste0(names(out)[names(out) != key], "..t")
    out
  }

  dwc <- specimens

  ds <- lookup(datasets, "datasetName",
               c("samplingProtocol", "samplingEffort", "associatedReferences",
                 "rightsHolder", "license"))
  if (!is.null(ds) && "datasetName" %in% names(dwc)) {
    used    <- unique(trimws(dwc$datasetName))
    used    <- used[!is.na(used) & used != ""]
    unknown <- setdiff(used, trimws(ds$datasetName))
    if (length(unknown))
      message("datasetName absent from the Datasets tab, nothing joined: ",
              paste(unknown, collapse = ", "))
    dwc <- dplyr::left_join(dwc, ds, by = "datasetName",
                            relationship = "many-to-one")
  }

  st <- lookup(sites, "locationID", c("dynamicProperties", "georeferenceRemarks"))
  if (!is.null(st) && "locationID" %in% names(dwc))
    dwc <- dplyr::left_join(dwc, st, by = "locationID",
                            relationship = "many-to-one")

  dwc <- dwc |>
    dplyr::mutate(
      basisOfRecord   = cfg[["basisOfRecord"]]   %||% "PreservedSpecimen",
      institutionCode = cfg[["institutionCode"]] %||% "GU",
      collectionCode  = cfg[["collectionCode"]]  %||% "ENT",
      occurrenceID    = paste0("urn:catalog:", institutionCode, ":",
                               collectionCode, ":", catalogNumber),
      kingdom         = cfg[["kingdom"]]         %||% "Animalia",
      phylum          = cfg[["phylum"]]          %||% "Arthropoda",
      class           = cfg[["class"]]           %||% "Insecta",
      geodeticDatum   = cfg[["geodeticDatum"]]   %||% "EPSG:4326",
      disposition     = cfg[["disposition"]]     %||% "in collection",
      preparations    = cfg[["preparations"]]    %||% "pinned",

      # Specimen first, project second.
      samplingProtocol     = prefer(col(dwc, "samplingProtocol"),
                                    col(dwc, "samplingProtocol..t")),
      associatedReferences = prefer(col(dwc, "associatedReferences"),
                                    col(dwc, "associatedReferences..t")),
      samplingEffort       = prefer(col(dwc, "samplingEffort"),
                                    col(dwc, "samplingEffort..t")),
      dynamicProperties    = prefer(col(dwc, "dynamicProperties"),
                                    col(dwc, "dynamicProperties..t")),
      georeferenceRemarks  = prefer(col(dwc, "georeferenceRemarks"),
                                    col(dwc, "georeferenceRemarks..t")),

      # These two go the other way: the dataset is MORE specific than Config,
      # because the rights over Julia's and Wilhelm's records are theirs, not
      # the collection's default.
      rightsHolder = prefer(col(dwc, "rightsHolder..t"),
                            cfg[["rightsHolder"]] %||% NA_character_),
      license      = prefer(col(dwc, "license..t"),
                            cfg[["license"]] %||%
                            "https://creativecommons.org/licenses/by/4.0/")
    )

  want <- c(
    "occurrenceID", "catalogNumber", "basisOfRecord",
    "institutionCode", "collectionCode", "datasetName",
    "kingdom", "phylum", "class", "order", "family", "tribe",
    "scientificName", "genus", "specificEpithet", "infraspecificEpithet",
    "scientificNameAuthorship", "taxonRank",
    "sex",
    "identifiedBy", "identifiedByID", "dateIdentified",
    "identificationQualifier", "identificationReferences", "identificationRemarks",
    "recordedBy", "recordedByID", "eventDate", "year", "month", "day",
    "fieldNumber", "locationID",
    "country", "stateProvince", "county", "municipality", "locality",
    "locationRemarks",
    "decimalLatitude", "decimalLongitude",
    "coordinateUncertaintyInMeters", "geodeticDatum", "georeferenceProtocol",
    "georeferenceRemarks",
    "samplingProtocol", "samplingEffort", "habitat", "dynamicProperties",
    "associatedTaxa", "associatedReferences", "occurrenceRemarks",
    "disposition", "preparations", "rightsHolder", "license"
  )

  # Keep only the columns that exist: the Sheet schema grows over time and the
  # export must not break when a term is not there yet.
  have    <- intersect(want, names(dwc))
  missing <- setdiff(want, names(dwc))
  if (length(missing) > 0)
    message("DwC columns not in the Sheet, skipped: ",
            paste(missing, collapse = ", "))

  out <- dplyr::select(dwc, dplyr::all_of(have))
  readr::write_csv(out, path, na = "")
  message(sprintf("Darwin Core export: %d records, %d columns -> %s",
                  nrow(out), ncol(out), path))
  path
}
