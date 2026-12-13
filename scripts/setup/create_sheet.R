# ============================================================
#  GU_ENT_COLLECTION — create the collection Google Sheet
#  (GENERIC / REUSABLE)
#
#  Run ONCE per collection. Everything below derives from the column
#  definitions, so adding a term means adding one line to a list.
#
#  TO REUSE FOR ANOTHER COLLECTION
#    Edit the PROJECT SETTINGS block: sheet name, institution and collection
#    codes, and whether to pre-fill country and region. Nothing else needs
#    touching.
# ============================================================

# start_script() lives in R/sheet.R: it checks the packages (never installs
# -- the project is under renv), attaches them, then loads the rest of R/.
# Do NOT call tar_source() before it. need_sheet = FALSE because this
# script CREATES the Sheet; there is no URL to read yet.
if (!file.exists("R/sheet.R"))
  stop("Run this from the root of GU_ENT_COLLECTION.", call. = FALSE)
source("R/sheet.R")
invisible(start_script(c("googlesheets4", "dplyr", "purrr"), need_sheet = FALSE))

# ==============================================================================
#  PROJECT SETTINGS — edit these for each new collection
# ==============================================================================

SHEET_NAME <- "GU ENTOMOLOGICAL COLLECTION"

# catalogNumber carries no prefix: it is a bare number (type 43, a custom
# format displays 0000043) and R pads it to ID_WIDTH digits. The institution
# and the collection live in their own Darwin Core columns, never in the
# number, so that the triplet can be reassembled without parsing a string.

# Pre-filled defaults. Leave "" to pre-fill nothing, which is what you want
# for somebody else's collection in another country.
PREFILL_COUNTRY <- "Sweden"
# stateProvince takes a LANDSKAP in Sweden (Halland, Vastergotland), not a
# lan: a lan spans several landskap, so it cannot be mapped to one SEF code.
# Left blank on purpose -- a collection rarely sits in a single landskap.
PREFILL_REGION  <- ""

CFG_INSTITUTION_CODE <- "GU"
CFG_COLLECTION_CODE  <- "ENT"
# The English name, because rightsHolder goes to GBIF verbatim and a
# transliterated Swedish one ("Goteborgs", "Goeteborgs") would be a fourth
# spelling of the same institution.
CFG_RIGHTS_HOLDER    <- "University of Gothenburg"

N_PREFILL_ROWS <- 100

# ==============================================================================
#  COLUMN DEFINITIONS  (dwc_term, label, tier, description, example, vocab)
#
#  vocab = NULL              no dropdown
#  vocab = c("a", "b")       dropdown from a fixed list, written to Lists
#  vocab = "tab:Sites"       dropdown from the first column of another tab
# ==============================================================================

FIELD_COLS <- list(
  list("catalogNumber",     "Specimen ID",           "CORE",
       "Unique number on the pin label. A bare number: type 43, it displays 0000043.",
       "0000001", NULL),
  list("recordedBy",        "Collector",             "CORE",
       "Full name of collector(s). Several: separate with |",
       "Anna Svensson | Lars Berg", NULL),
  list("eventDate",         "Date (YYYY-MM-DD)",     "CORE",
       "Collection date, ISO format.",
       "2026-05-01", NULL),
  list("samplingProtocol",  "Collecting method",     "CORE",
       "How this specimen was taken. Specimen-level: it overrides the project default.",
       "hand net:lethal",
       c("hand net:lethal", "sweep net:lethal", "pan trap (bowl)",
         "malaise trap", "vane trap", "vial:lethal")),
  list("datasetName",       "Project",               "REC",
       "Which collecting project this specimen came from. Set it FIRST: it decides whether a locationID is expected.",
       "GU_ENT farm survey 2026", "tab:Datasets"),
  list("locationID",        "Site",                  "REC",
       "A site from the Sites gazetteer. Leave empty for a one-off place, then fill the geography by hand.",
       "Aseleben Apfel 1", "tab:Sites"),
  list("fieldNumber",       "Field / vial number",   "REC",
       "The collector's own code for the sample: a vial number, a trap code. Links the specimen to their notes.",
       "7N2X", NULL),
  list("country",           "Country",               "CORE",
       "Country name. Fill it even when it is always the same.",
       "Sweden", NULL),
  list("stateProvince",     "Region",                "CORE",
       "Landskap in Sweden, Bundesland in Germany. NOT a lan -- that goes in county.",
       "Halland", NULL),
  list("county",            "County / lan",          "REC",
       "The unit between stateProvince and municipality: lan in Sweden, Kreis in Germany, departement in France. Sweden fills BOTH: landskap in stateProvince, lan here (source: the Swedish Species Observation System data model, biodiversitydata-se/SOS). The two do not nest -- a lan spans several landskap -- so neither is derived from the other and both come from the coordinates.",
       "Vastra Gotaland", NULL),
  list("municipality",      "Municipality",          "REC",
       "Municipality / kommun / Gemeinde.",
       "Falkenberg", NULL),
  list("locality",          "Locality",              "CORE",
       "Precise place, geocodable: street, park, field name.",
       "Slottsskogen, main entrance", NULL),
  list("locationRemarks",   "Location remarks",      "OPT",
       "Detail NOT part of the address: microhabitat, access, context.",
       "south-facing slope, wildflower patch", NULL),
  list("decimalLatitude",   "Latitude (DD)",         "CORE",
       "Decimal degrees. Format the column to show every decimal you store, or R reads a rounded value.",
       "57.685000", NULL),
  list("decimalLongitude",  "Longitude (DD)",        "CORE",
       "Decimal degrees, same number of decimals as the Sites tab.",
       "11.936660", NULL),
  list("coordinateUncertaintyInMeters", "Coord. uncertainty (m)", "CORE",
       "Radius of the circle that certainly contains the place. NEVER defaulted: 30 m at a trap, 1500 m from a village name. Empty means unknown, a wrong 5 claims five metres.",
       "30", NULL),
  list("georeferenceProtocol", "Georef. method",     "REC",
       "How the coordinate was obtained. The list is a suggestion: gazetteer values are accepted too.",
       "GPS",
       c("GPS", "geocoded from address", "estimated from map")),
  list("habitat",           "Habitat",               "OPT",
       "Habitat type, free text.",
       "apple orchard", NULL),
  list("flowerRelation",    "Flower relation",       "REC",
       "How the bee related to the plant.",
       "caught on flowers of",
       c("caught on flowers of", "observed on flowers of", "visits flowers of")),
  list("flowerTaxon",       "Flower taxon",          "REC",
       "Scientific name of the plant, genus at least.",
       "Calluna vulgaris", NULL),
  list("associatedReferences", "Reference",          "OPT",
       "DOI or citation of the study this specimen belongs to.",
       "https://doi.org/10.1016/j.agee.2021.107383", NULL),
  list("storageLocation",   "Storage location",      "OPT",
       "Where the specimen physically is.",
       "APO_Box_1", NULL),
  list("occurrenceRemarks", "Field notes",           "OPT",
       "Field notes: behaviour, weather, anything about the capture.",
       "many dragonflies, time estimated", NULL),
  list("pinnedBy",          "Pinned by",             "OPT",
       "Who mounted the specimen. Curation, not collection.",
       "Anna Svensson", NULL),
  list("datePinned",        "Date pinned",           "OPT",
       "When it was mounted. YYYY-MM-DD.",
       "2026-08-30", NULL),
  list("pinningRemarks",    "Pinning remarks",       "OPT",
       "Condition and mounting notes: head detached, missing leg, to re-glue.",
       "head separated from the body", NULL)
)

LAB_COLS <- list(
  list("catalogNumber",            "Specimen ID",       "CORE",
       "Must match the Specimen ID in the Field tab.",
       "0000001", NULL),
  list("idStatus",                 "ID status",         "CORE",
       "Progress of OUR determination. An identification imported from somebody else's dataset is 'needs verification', not 'in progress'.",
       "unidentified",
       c("unidentified", "in progress", "identified", "needs verification")),
  list("taxonRank",                "Rank reached",      "CORE",
       "How far the determination went. Without it, scientificName = 'Lasioglossum' is ambiguous: a genus-level determination, or a truncated species name?",
       "species",
       c("species", "subspecies", "genus", "subfamily", "family", "order")),
  list("order",                    "Order",             "CORE",
       "Insect order. Needed as soon as a specimen is not a bee.",
       "Hymenoptera",
       c("Hymenoptera", "Lepidoptera", "Coleoptera", "Diptera",
         "Hemiptera", "Odonata", "Orthoptera", "Neuroptera",
         "Trichoptera", "Ephemeroptera", "Plecoptera", "Dermaptera")),
  list("family",                   "Family",            "CORE",
       "Family. Derived from the genus for bees; fill it in otherwise.",
       "Apidae", NULL),
  list("genus",                    "Genus",             "CORE",
       "Genus name, capitalised.",
       "Bombus", NULL),
  list("specificEpithet",          "Species",           "CORE",
       "Species epithet, lowercase. Leave empty if undetermined.",
       "terrestris", NULL),
  list("infraspecificEpithet",     "Subspecies",        "OPT",
       "Subspecies epithet if any.",
       "dalmatinus", NULL),
  list("scientificNameAuthorship", "Author (year)",     "REC",
       "Authorship. Parentheses when the combination changed.",
       "(Linnaeus, 1758)", NULL),
  list("sex",                      "Sex",               "REC",
       "Sex of the specimen.",
       "female",
       c("female", "male", "gynandromorph")),
  list("caste",                    "Caste",             "OPT",
       "Caste for social species. Empty for solitary bees.",
       "worker",
       c("queen", "worker", "drone")),
  list("identifiedBy",             "Identified by",     "CORE",
       "Full name of whoever assigned the name -- them, not you, when the determination is imported.",
       "Anna Svensson", NULL),
  list("dateIdentified",           "Date identified",   "REC",
       "Date of the determination. YYYY-MM-DD.",
       "2026-09-01", NULL),
  list("identificationQualifier",  "ID qualifier",      "REC",
       "Doubt qualifier.",
       "cf.",
       c("cf.", "aff.", "sp. inc.", "prox.", "nr.", "stet.")),
  list("identificationReferences", "ID references",     "REC",
       "The keys or papers actually used for THIS specimen.",
       "Key artfakta", NULL),
  list("identificationRemarks",    "ID remarks",        "OPT",
       "How the determination was reached. Also subgenus, type status, doubts.",
       "based on malar space", NULL),
  list("associatedMedia",          "Photo available",   "OPT",
       "TRUE when a photo exists locally. Replace with the URL once published.",
       "FALSE",
       c("FALSE", "TRUE"))
)

# Gazetteer of sampling sites. Filled once per project, then a locationID in
# the Field tab pulls the whole row down. Column names that also exist in
# Field are the ones carried over, so a name is a contract: siteSamplingDate
# is NOT called eventDate on purpose, or it would overwrite the specimen's
# own date.
SITES_COLS <- list(
  list("locationID",        "Site code",             "CORE",
       "Short unique name for the site. This is the key the Field tab points at.",
       "Aseleben Apfel 1", NULL),
  list("datasetName",       "Project",               "CORE",
       "Which project this site belongs to. Chains: picking a site fills the project, which fills the project's columns.",
       "Osterman 2017 apple-oilseed rape", "tab:Datasets"),
  list("country",           "Country",               "CORE", "", "Germany", NULL),
  list("stateProvince",     "Region",                "CORE", "", "Sachsen-Anhalt", NULL),
  list("county",            "County / lan",          "REC",
       "lan in Sweden, Kreis in Germany, departement in France. See the Field tab.",
       "Mansfeld-Suedharz", NULL),
  list("municipality",      "Municipality",          "OPT",  "", "Gerbstedt", NULL),
  list("locality",          "Locality",              "CORE",
       "Describe the site precisely enough to tell two stations of one field apart.",
       "Aseleben, apple orchard, station 1", NULL),
  list("decimalLatitude",   "Latitude (DD)",         "CORE", "", "51.490900", NULL),
  list("decimalLongitude",  "Longitude (DD)",        "CORE", "", "11.645333", NULL),
  list("coordinateUncertaintyInMeters", "Coord. uncertainty (m)", "CORE",
       "What the METHOD warrants: a GPS reading at the trap, the radius containing a set of stations, a plot centre from a table.",
       "30", NULL),
  list("georeferenceProtocol", "Georef. method",     "REC",
       "Say which method, in words. Free text: the Field column accepts these values without being restricted to the short list.",
       "GPS at the trap station", NULL),
  list("georeferenceRemarks", "Georef. remarks",     "OPT",
       "Assumptions and doubts about the coordinate. The place for an outlier you chose not to correct.",
       "triplet 1 sits 720 m from triplets 2 and 3; kept as supplied", NULL),
  list("habitat",           "Habitat",               "OPT", "", "apple orchard", NULL),
  list("siteSamplingDate",  "Site sampling date",    "OPT",
       "When the site was worked. NOT called eventDate: that one belongs to the specimen and must not be overwritten.",
       "2017-05-03", NULL),
  list("dynamicProperties", "Dynamic properties",    "OPT",
       "Measurements as key:value pairs, Darwin Core style. Weather, landscape, anything with no term of its own.",
       '{"airTemperature":13.8, "windSpeed":"6.7 m/s"}', NULL)
)

# One row per collecting project. Terms that describe the PROJECT rather than
# the specimen live here and are joined at GBIF export time, so they are
# stored once instead of being repeated on every row.
DATASETS_COLS <- list(
  list("datasetName",          "Project",            "CORE",
       "Short unique name. The key the Field and Sites tabs point at.",
       "Osterman 2017 apple-oilseed rape", NULL),
  list("purpose",              "Purpose",            "OPT",
       "What the project set out to answer. Not a Darwin Core term: for us.",
       "Does oilseed rape nearby affect the pollinators of apple orchards?", NULL),
  list("samplingProtocol",     "Protocol",           "REC",
       "The full method. NOT carried down to Field: the short per-specimen value stays there and this is joined at export.",
       "pan trap (bowl), blue/white/yellow, 24 cm, two thirds soapy water", NULL),
  list("samplingEffort",       "Effort",             "REC",
       "How much effort: traps per site, hours exposed, days.",
       "9 traps per site, exposed 09:00-17:00 on one day of full bloom", NULL),
  list("recordedBy",           "Collector",          "REC",
       "Who collected for this project.",
       "Julia Osterman", NULL),
  list("associatedReferences", "Reference",          "REC",
       "DOI of the publication.",
       "https://doi.org/10.1016/j.agee.2021.107383", NULL),
  list("rightsHolder",         "Rights holder",      "CORE",
       "Who holds the rights over THESE records. Overrides the Config default: a collaborator's data is theirs, not the collection's.",
       "Julia Osterman", NULL),
  list("license",              "Licence",            "CORE",
       "Licence for these records. Ask before asserting one on somebody else's data.",
       "https://creativecommons.org/licenses/by/4.0/", NULL)
)

CONTRIB_COLS <- list(
  list("full_name", "Full name", "Name exactly as it should appear in GBIF"),
  list("orcid",     "ORCID iD",  "https://orcid.org/0000-0000-0000-0000 - free at orcid.org")
)

# Collection-wide constants. A row belongs here only if it is constant across
# the collection AND read by the code AND meaningful in the export. Terms GBIF
# defaults by itself (occurrenceStatus) or that PreservedSpecimen already
# implies (vitality) were removed: a row nothing reads is a trap.
CONFIG_ROWS <- list(
  list("institutionCode", CFG_INSTITUTION_CODE, "Acronym of your institution"),
  list("collectionCode",  CFG_COLLECTION_CODE,  "Acronym of this specific collection"),
  list("basisOfRecord",   "PreservedSpecimen",
       "Always PreservedSpecimen: this collection holds pinned material, not observations"),
  list("geodeticDatum",   "EPSG:4326",          "Coordinate system. WGS84 for phone GPS"),
  list("preparations",    "pinned",             "Preservation method"),
  list("disposition",     "in collection",      "Current state of specimens"),
  list("license",         "https://creativecommons.org/licenses/by/4.0/",
       "Collection default, used where the Datasets tab gives none"),
  list("rightsHolder",    CFG_RIGHTS_HOLDER,
       "Default for our own material. The Datasets tab overrides it per project"),
  list("kingdom",         "Animalia",           "constant"),
  list("phylum",          "Arthropoda",         "constant"),
  list("class",           "Insecta",            "constant")
)

# ==============================================================================
#  BUILD THE DATA FRAMES
# ==============================================================================

build_empty_df <- function(cols, n_rows = N_PREFILL_ROWS) {
  nm <- sapply(cols, `[[`, 1)
  df <- as.data.frame(matrix(NA_character_, nrow = n_rows, ncol = length(nm)))
  names(df) <- nm
  df
}

field_df <- build_empty_df(FIELD_COLS)
lab_df   <- build_empty_df(LAB_COLS)
sites_df <- build_empty_df(SITES_COLS, n_rows = 20)
ds_df    <- build_empty_df(DATASETS_COLS, n_rows = 10)

if (PREFILL_COUNTRY != "") field_df$country       <- PREFILL_COUNTRY
if (PREFILL_REGION  != "") field_df$stateProvince <- PREFILL_REGION
lab_df$idStatus        <- "unidentified"
lab_df$associatedMedia <- "FALSE"

contrib_df <- data.frame(full_name = rep(NA_character_, 10),
                         orcid     = rep(NA_character_, 10),
                         stringsAsFactors = FALSE)

config_df <- data.frame(
  field = sapply(CONFIG_ROWS, `[[`, 1),
  value = sapply(CONFIG_ROWS, `[[`, 2),
  notes = sapply(CONFIG_ROWS, `[[`, 3),
  stringsAsFactors = FALSE
)

# MetaData: the field guide, one row per column of every tab.
tier_meaning <- c(
  CORE = "Must be filled for every record - required for GBIF",
  REC  = "Fill when you have the information",
  OPT  = "Optional - fill when relevant"
)
tabs_of <- list(Field = FIELD_COLS, Lab = LAB_COLS,
                Sites = SITES_COLS, Datasets = DATASETS_COLS)
guide_df <- bind_rows(imap(tabs_of, function(cols, tab) {
  bind_rows(map(cols, function(col) {
    v <- if (length(col) >= 6) col[[6]] else NULL
    data.frame(
      dwc_term         = col[[1]],
      label            = col[[2]],
      tier             = col[[3]],
      tier_meaning     = tier_meaning[[col[[3]]]],
      sheet            = tab,
      description      = col[[4]],
      example          = col[[5]],
      controlled_vocab = if (is.null(v)) "" else paste(v, collapse = " | "),
      stringsAsFactors = FALSE
    )
  }))
}))

# Lists: one column per fixed vocabulary, feeding the dropdowns.
collect_vocabs <- function(cols) {
  out <- list()
  for (col in cols) {
    v <- if (length(col) >= 6) col[[6]] else NULL
    # "tab:Sites" is a range, not a list: it does not belong in Lists.
    if (!is.null(v) && length(v) > 1) out[[col[[1]]]] <- v
  }
  out
}
all_vocabs <- c(collect_vocabs(FIELD_COLS), collect_vocabs(LAB_COLS))
all_vocabs <- all_vocabs[!duplicated(names(all_vocabs))]

max_len  <- max(sapply(all_vocabs, length))
lists_df <- as.data.frame(
  lapply(all_vocabs, function(v) c(v, rep(NA_character_, max_len - length(v)))),
  stringsAsFactors = FALSE, check.names = FALSE
)

# ==============================================================================
#  CREATE THE SHEET
# ==============================================================================
gs4_auth()
message("Creating Google Sheet: ", SHEET_NAME)

tab_order <- c("Field", "Lab", "Sites", "Datasets",
               "Contributors", "Config", "MetaData", "Lists")
ss <- gs4_create(name = SHEET_NAME, sheets = tab_order)

write_sheet(field_df,   ss, sheet = "Field")
write_sheet(lab_df,     ss, sheet = "Lab")
write_sheet(sites_df,   ss, sheet = "Sites")
write_sheet(ds_df,      ss, sheet = "Datasets")
write_sheet(contrib_df, ss, sheet = "Contributors")
write_sheet(config_df,  ss, sheet = "Config")
write_sheet(guide_df,   ss, sheet = "MetaData")
write_sheet(lists_df,   ss, sheet = "Lists")

# Hide Lists: it only feeds the dropdowns and is never edited by hand.
tryCatch({
  props    <- googlesheets4::sheet_properties(ss)
  lists_id <- props$id[props$name == "Lists"]
  req <- googlesheets4:::request_generate(
    "sheets.spreadsheets.batchUpdate",
    params = list(
      spreadsheetId = as.character(ss),
      requests = list(list(updateSheetProperties = list(
        properties = list(sheetId = lists_id, hidden = TRUE),
        fields = "hidden"
      )))
    )
  )
  googlesheets4:::request_make(req)
  message("  Lists tab hidden.")
}, error = function(e) {
  message("  Could not hide the Lists tab - do it by hand (right-click > Hide sheet).")
})

# ── Date columns: format and guard ────────────────────────────────────────────
# A text date looks the same in the cell but will not sort, filter or compute,
# and read_sheet(col_types = "c") returns the DISPLAYED string either way, so
# the pipeline cannot tell them apart. API writes send strings -- that is how
# text dates get in.
# Fix: DATE format plus a NON-STRICT "is a valid date" rule. Non-strict warns
# without refusing a write; strict makes setValue() throw and kills the rest
# of an autofilled row.
DATE_COLS <- list(Field = c("eventDate", "datePinned"),
                  Lab   = "dateIdentified",
                  Sites = "siteSamplingDate")
COLS_OF   <- list(Field = FIELD_COLS, Lab = LAB_COLS, Sites = SITES_COLS)

tryCatch({
  props <- googlesheets4::sheet_properties(ss)
  reqs  <- list()
  for (tab in names(DATE_COLS)) {
    sid <- props$id[props$name == tab]
    nms <- vapply(COLS_OF[[tab]], `[[`, character(1), 1)
    for (term in DATE_COLS[[tab]]) {
      j <- match(term, nms)
      if (is.na(j)) next                      # column not in this schema
      rng <- list(sheetId = sid, startRowIndex = 1, endRowIndex = 1101,
                  startColumnIndex = j - 1, endColumnIndex = j)
      reqs <- c(reqs, list(
        list(repeatCell = list(
          range  = rng,
          cell   = list(userEnteredFormat = list(
                     numberFormat = list(type = "DATE",
                                         pattern = "yyyy-mm-dd"))),
          fields = "userEnteredFormat.numberFormat")),
        list(setDataValidation = list(
          range = rng,
          rule  = list(condition = list(type = "DATE_IS_VALID"),
                       strict = FALSE,
                       inputMessage = paste0(
                         term, ", YYYY-MM-DD. A warning triangle here means ",
                         "the cell holds TEXT that merely looks like a date: ",
                         "it will not sort, filter or compute."))))
      ))
    }
  }
  req <- googlesheets4:::request_generate(
    "sheets.spreadsheets.batchUpdate",
    params = list(spreadsheetId = as.character(ss), requests = reqs)
  )
  googlesheets4:::request_make(req)
  message("  Date columns formatted and guarded (", length(reqs) / 2, " columns).")
}, error = function(e) {
  message("  Could not set the date formats - do it by hand: select each date ",
          "column, Format > Number > Date, then Data > Data validation > ",
          "'is a valid date', WITHOUT 'Reject the input'.")
})

# Colouring from R costs one API call per row and breaks easily. By hand it
# takes ten seconds per tab and covers future rows: select row 1, fill colour;
# select the data range, Format > Alternating colours.

# ==============================================================================
#  SAVE THE URL
# ==============================================================================
SHEET_URL <- paste0("https://docs.google.com/spreadsheets/d/",
                    as.character(ss), "/edit")
message("Sheet created: ", SHEET_URL)
init_sheet_config(SHEET_URL)

message("")
message("-- Next, by hand --------------------------------------------------")
message("1. catalogNumber: select the column, Format > Number > Custom, 0000000.")
message("   You then type 43 and it displays 0000043.")
message("")
message("2. Dropdowns. Data > Data validation, one rule per column below.")
message("   Lists holds one column per vocabulary, in this order:")
for (i in seq_along(all_vocabs))
  message(sprintf("     %s  ->  Lists!%s2:%s40",
                  names(all_vocabs)[i], LETTERS[i], LETTERS[i]))
message("")
message("   Two of them point at a TAB, not at Lists:")
message("     locationID   ->  Sites!A2:A200")
message("     datasetName  ->  Datasets!A2:A50")
message("")
message("3. IMPORTANT - do NOT tick 'Reject the input' on these four:")
message("     georeferenceProtocol, samplingProtocol, locationID, datasetName")
message("   The autofill script writes gazetteer values into them, and a strict")
message("   rule REJECTS a value outside its list by throwing, which aborts the")
message("   rest of the row in silence. Use the warning instead.")
message("")
message("4. The date columns were formatted and guarded by this script.")
message("   Nothing to do -- but if it reported it could not, see above.")
message("")
message("5. Paste reference/AutoFillSite.gs into Extensions > Apps Script.")
message("   Picking a locationID then fills the whole geography by itself.")
message("-------------------------------------------------------------------")
