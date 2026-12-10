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
export_dwc <- function(specimens, cfg, path = "export/GU_ENT_DarwinCore.csv") {

  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)

  want <- c(
    "occurrenceID", "catalogNumber", "basisOfRecord",
    "institutionCode", "collectionCode",
    "kingdom", "phylum", "class", "order", "family", "tribe",
    "scientificName", "genus", "specificEpithet", "infraspecificEpithet",
    "scientificNameAuthorship", "taxonRank",
    "sex", "lifeStage",
    "identifiedBy", "identifiedByID", "dateIdentified",
    "identificationQualifier", "identificationReferences", "identificationRemarks",
    "recordedBy", "recordedByID", "eventDate", "year", "month", "day",
    "country", "stateProvince", "county", "locality", "locationRemarks",
    "decimalLatitude", "decimalLongitude",
    "coordinateUncertaintyInMeters", "geodeticDatum", "georeferenceProtocol",
    "samplingProtocol", "habitat", "associatedTaxa", "occurrenceRemarks",
    "disposition", "preparations", "license"
  )

  dwc <- specimens |>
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
      license         = cfg[["license"]]         %||%
                        "https://creativecommons.org/licenses/by/4.0/"
    )

  # Keep only the columns that exist: the Sheet schema grows over time and
  # the export must not break when a term is not there yet.
  have    <- intersect(want, names(dwc))
  missing <- setdiff(want, names(dwc))
  if (length(missing) > 0)
    message("Colonnes DwC absentes du Sheet, ignorees : ",
            paste(missing, collapse = ", "))

  out <- dplyr::select(dwc, dplyr::all_of(have))
  readr::write_csv(out, path, na = "")
  message(sprintf("Export Darwin Core : %d enregistrements, %d colonnes -> %s",
                  nrow(out), ncol(out), path))
  path
}
