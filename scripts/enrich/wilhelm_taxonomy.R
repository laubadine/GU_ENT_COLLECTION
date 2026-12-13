# ============================================================
#  Fill Lab taxonomy from the Theodorou et al. 2025 dataset
#
#  Wilhelm's spreadsheet carries one row per identified individual,
#  keyed by an ID of the form  <individual>_<N|U><pair><X|Y|Z>
#  where the pair number names the site (U2 = Eisleben, N3 = Koellme, ...)
#  and X/Y/Z are the three pan traps of one set.
#
#  Our Field tab stores the collector's own code in fieldNumber, so that
#  column is the join key. The join is not always one-to-one: a code that
#  does not spell out the trap letter (e.g. "U211") matches up to three of
#  his records, and those can be different species in different families.
#  This script therefore proposes a value only for the ranks on which every
#  matching record agrees, and it never touches a cell that already holds
#  something. Your own determination always wins.
#
#  Set PREVIEW <- FALSE to write.
# ============================================================

PREVIEW       <- TRUE
WILHELM_XLSX  <- "reference/Bee_Dataset_2021_cleaned.xlsx"
WILHELM_SHEET <- "Anthophila_saxen_anhalt"
DATASET_NAME  <- "Theodorou et al. 2025 Natura 2000 vs urban wastelands"
DOI           <- "https://doi.org/10.1016/j.baae.2025.02.001"
IDENTIFIER    <- "Wilhelm H. A. Osterman"

# start_script() lives in R/sheet.R and does the rest, IN THIS ORDER:
# checks the packages (it never installs -- the project is under renv and
# installing on the fly drifts from renv.lock), attaches them, loads the
# rest of R/, then authenticates and returns the Sheet URL. Do NOT call
# tar_source() before it: see the comment inside start_script().
if (!file.exists("R/sheet.R"))
  stop("Run this from the root of GU_ENT_COLLECTION.", call. = FALSE)
source("R/sheet.R")

# ── 1. Read ───────────────────────────────────────────────────────────────────
# Packages, Sheet URL and authentication in one call: see start_script() in
# R/sheet.R. It CHECKS the packages instead of installing them, because the
# project is under renv and installing on the fly drifts from renv.lock.
sheet_url <- start_script(c("googlesheets4", "readxl", "dplyr", "stringr",
                            "purrr", "tidyr"))

field <- read_sheet(sheet_url, sheet = "Field", col_types = "c") |>
  filter(!is.na(catalogNumber), trimws(catalogNumber) != "")
lab   <- read_sheet(sheet_url, sheet = "Lab",   col_types = "c") |>
  filter(!is.na(catalogNumber), trimws(catalogNumber) != "")

if (!file.exists(WILHELM_XLSX))
  stop("Wilhelm's file is not at ", WILHELM_XLSX,
       " - put it there or change WILHELM_XLSX.")

w <- read_excel(WILHELM_XLSX, sheet = WILHELM_SHEET, col_types = "text")

# ── 2. Parse his IDs ──────────────────────────────────────────────────────────
# One cell can hold several IDs separated by commas ("9_N8Z,13_N8Z"), so the
# column is split before parsing.
wilhelm <- w |>
  select(raw_id = ID, order = Order, family = Family,
         genus = Genus, species = Species, gender = Gender, info = Info) |>
  filter(!is.na(raw_id)) |>
  separate_longer_delim(raw_id, delim = ",") |>
  mutate(
    raw_id = str_trim(raw_id),
    indiv  = as.integer(str_match(raw_id, "^(\\d+)[_ ]")[, 2]),
    type   = str_match(raw_id, "^\\d+[_ ]([NU])")[, 2],
    pair   = as.integer(str_match(raw_id, "^\\d+[_ ][NU](\\d)")[, 2]),
    trap   = str_match(raw_id, "^\\d+[_ ][NU]\\d([XYZ])")[, 2],
    # "NA" is written out as text in his sheet; treat it as missing
    across(c(order, family, genus, species, gender, info),
           ~ if_else(.x %in% c("NA", "na", ""), NA_character_, .x)),
    # his species are written Genus_epithet
    species = str_replace(species, "^[A-Za-z]+_", "")
  ) |>
  filter(!is.na(indiv), !is.na(type), !is.na(pair))

message(sprintf("Wilhelm: %d parsed individual records", nrow(wilhelm)))

# ── 3. Read our fieldNumber the way he writes it ──────────────────────────────
# Two notations occur on the tubes:
#   "7N2X"   / "11 U2M"  -> individual first, then site, then trap
#   "U211"   / "U104"    -> site first (pair = first digit), then individual
# parse_code() returns every reading that is syntactically possible; the match
# below then keeps only the readings that correspond to a record he actually has.
parse_code <- function(code) {
  code <- str_replace_all(toupper(code %||% ""), "[ _]", "")
  if (code == "") return(tibble())
  out <- tibble()

  # individual first: 7N2X, 11U2M
  m <- str_match(code, "^(\\d+)([NU])(\\d)([A-Z])$")
  if (!is.na(m[1, 1]))
    out <- bind_rows(out, tibble(type = m[1, 3], pair = as.integer(m[1, 4]),
                                 indiv = as.integer(m[1, 2]),
                                 trap = m[1, 5], reading = "individual-first"))

  # site first: U211 -> pair 2, individual 11
  m <- str_match(code, "^([NU])(\\d)(\\d+)$")
  if (!is.na(m[1, 1]))
    out <- bind_rows(out, tibble(type = m[1, 2], pair = as.integer(m[1, 3]),
                                 indiv = as.integer(m[1, 4]),
                                 trap = NA_character_, reading = "site-first"))
  out
}

codes <- field |>
  filter(datasetName == DATASET_NAME,
         !is.na(fieldNumber), trimws(fieldNumber) != "") |>
  select(catalogNumber, fieldNumber) |>
  mutate(parsed = map(fieldNumber, parse_code))

# ── 4. Match, and keep only the ranks every candidate agrees on ───────────────
# A code that names no trap letter can match up to three of his records. Where
# those records carry different families or genera the rank is left alone: a
# wrong family is worse than an empty cell.
agree <- function(x) {
  x <- unique(x[!is.na(x)])
  if (length(x) == 1) x else NA_character_
}

proposals <- codes |>
  mutate(hits = map(parsed, function(p) {
    if (nrow(p) == 0) return(tibble())
    wilhelm |>
      inner_join(p, by = c("type", "pair", "indiv"),
                 relationship = "many-to-many") |>
      # if our code spells out a trap letter, honour it
      filter(is.na(trap.y) | trap.x == trap.y)
  })) |>
  mutate(
    n_hits  = map_int(hits, nrow),
    order   = map_chr(hits, ~ agree(.x$order)),
    family  = map_chr(hits, ~ agree(.x$family)),
    genus   = map_chr(hits, ~ agree(.x$genus)),
    species = map_chr(hits, ~ agree(.x$species)),
    his_ids = map_chr(hits, ~ paste(unique(.x$raw_id), collapse = " / "))
  ) |>
  select(catalogNumber, fieldNumber, n_hits, his_ids,
         order, family, genus, species)

# ── 5. Report ─────────────────────────────────────────────────────────────────
message("\n--- what the join finds ---")
for (i in seq_len(nrow(proposals))) {
  p <- proposals[i, ]
  if (p$n_hits == 0) {
    message(sprintf("  %s  %-12s  NO MATCH in his dataset",
                    p$catalogNumber, p$fieldNumber))
  } else {
    message(sprintf("  %s  %-12s  %d record(s): %s",
                    p$catalogNumber, p$fieldNumber, p$n_hits, p$his_ids))
    message(sprintf("      order=%s family=%s genus=%s species=%s",
                    p$order %||% "-", p$family %||% "-",
                    p$genus %||% "-", p$species %||% "-"))
    if (p$n_hits > 1 && is.na(p$genus))
      message("      -> the matching traps hold different taxa, ",
              "so family/genus are left for you to determine")
  }
}

# ── 6. Fill blanks only ───────────────────────────────────────────────────────
# Lab is not in the same row order as Field, so it is matched on catalogNumber.
blank <- function(x) is.na(x) | trimws(x) == ""

lab_new <- lab |>
  left_join(proposals |> select(catalogNumber, order, family, genus, species,
                                his_ids, n_hits),
            by = "catalogNumber", suffix = c("", "_w")) |>
  mutate(
    touched = !is.na(n_hits) & n_hits > 0 &
              (blank(order)  & !is.na(order_w)  |
               blank(family) & !is.na(family_w) |
               blank(genus)  & !is.na(genus_w)),
    order   = if_else(blank(order)   & !is.na(order_w),   order_w,   order),
    family  = if_else(blank(family)  & !is.na(family_w),  family_w,  family),
    genus   = if_else(blank(genus)   & !is.na(genus_w),   genus_w,   genus),
    specificEpithet = if_else(blank(specificEpithet) & !is.na(species_w),
                              species_w, specificEpithet),
    taxonRank = case_when(
      !blank(specificEpithet) ~ "species",
      !blank(genus)           ~ "genus",
      !blank(family)          ~ "family",
      !blank(order)           ~ "order",
      TRUE                    ~ taxonRank
    ),
    # attribution, so a later reader knows this did not come off our own label
    identifiedBy = if_else(touched & blank(identifiedBy), IDENTIFIER, identifiedBy),
    identificationReferences = if_else(touched & blank(identificationReferences),
                                       DOI, identificationReferences),
    identificationRemarks = if_else(
      touched & blank(identificationRemarks),
      paste0("From the Theodorou et al. 2025 dataset, matched on fieldNumber = his ID ",
             his_ids, ". NOT yet verified on the specimen."),
      identificationRemarks
    )
    # idStatus is deliberately NOT touched. It tracks OUR determination, and an
    # identification imported from someone else's dataset is not one of ours --
    # it must not make a specimen look as though we had started on it.
  ) |>
  select(-ends_with("_w"), -his_ids, -n_hits, -touched)

changed <- sum(rowSums(is.na(lab) != is.na(lab_new) |
                       (lab != lab_new & !is.na(lab) & !is.na(lab_new))) > 0)
message(sprintf("\n%d Lab row(s) would change. No non-empty cell is overwritten.", changed))

if (PREVIEW) {
  message("PREVIEW is TRUE: nothing written. Set PREVIEW <- FALSE to apply.")
} else {
  range_write(sheet_url, lab_new, sheet = "Lab", range = "A1",
              col_names = TRUE, reformat = FALSE)
  message("Lab updated.")
}
