# ============================================================
#  One-off migration: add order / family / taxonRank to the Lab tab, and the
#  constants to Config. Run ONCE. Safe to rerun: what exists is skipped.
#
#  Safety: it writes only into EMPTY cells to the right of the existing
#  columns. Nothing is moved, no column is inserted, no validation range is
#  shifted. Column position does not matter — R takes them by name.
#
#  Usage:
#    1. PREVIEW <- TRUE (default): shows what would happen
#    2. read it
#    3. PREVIEW <- FALSE, run again
# ============================================================

PREVIEW <- TRUE

# start_script() lives in R/sheet.R and does the rest, IN THIS ORDER:
# checks the packages (it never installs -- the project is under renv and
# installing on the fly drifts from renv.lock), attaches them, loads the rest
# of R/, then authenticates and returns the Sheet URL. Do NOT call
# tar_source() before it: see the comment inside start_script().
if (!file.exists("R/sheet.R"))
  stop("Run this from the root of GU_ENT_COLLECTION.", call. = FALSE)
source("R/sheet.R")
url <- start_script(c("googlesheets4", "dplyr"))

# ── 1. Columns to add to the Lab tab ─────────────────────────────────────────
NEW_LAB_COLS <- c("order", "family", "taxonRank")

lab <- read_sheet(url, sheet = "Lab", col_types = "c")
existing <- names(lab)
to_add   <- setdiff(NEW_LAB_COLS, existing)

message("Lab tab: ", ncol(lab), " columns, ", nrow(lab), " rows")
message("  already there: ",
        paste(intersect(NEW_LAB_COLS, existing), collapse = ", ") %||% "none")
message("  to add:        ",
        if (length(to_add)) paste(to_add, collapse = ", ") else "none")

# col_letter() comes from R/sheet.R via tar_source()

# ── 2. Rows to add to the Config tab ─────────────────────────────────────────
NEW_CFG <- tibble::tribble(
  ~field,            ~value,                      ~notes,
  "institutionCode", "GU",                        "University of Gothenburg",
  "collectionCode",  "ENT",                       "Entomological collection",
  "kingdom",         "Animalia",                  "Constante, appliquee a l'export",
  "phylum",          "Arthropoda",                "Constante, appliquee a l'export",
  "class",           "Insecta",                   "Constante, appliquee a l'export"
)

config <- read_sheet(url, sheet = "Config", col_types = "c")
cfg_to_add <- NEW_CFG |> filter(!field %in% config$field)
cfg_to_upd <- NEW_CFG |> filter(field %in% config$field)

message("\nConfig tab: ", nrow(config), " rows")
if (nrow(cfg_to_add) > 0)
  message("  to add: ", paste(cfg_to_add$field, collapse = ", "))
if (nrow(cfg_to_upd) > 0) {
  message("  ALREADY THERE, current value vs wanted:")
  for (i in seq_len(nrow(cfg_to_upd))) {
    f   <- cfg_to_upd$field[i]
    cur <- config$value[config$field == f][1]
    message(sprintf("    %-16s %-22s -> %s", f,
                    if (is.na(cur)) "(empty)" else cur, cfg_to_upd$value[i]))
  }
  message("  These are NOT changed automatically:")
  message("  changing institutionCode changes what is printed on labels.")
  message("  Fix them by hand in the Sheet if the values above differ.")
}

# ── 3. Write ─────────────────────────────────────────────────────────────────
if (PREVIEW) {
  message("\nPREVIEW = TRUE: nothing was written.")
  message("Read the above, then set PREVIEW <- FALSE and run again.")
} else {

  if (length(to_add) > 0) {
    start <- ncol(lab) + 1
    for (k in seq_along(to_add)) {
      cell <- paste0(col_letter(start + k - 1), "1")
      range_write(url, sheet = "Lab",
                  data = data.frame(x = to_add[k]),
                  range = cell, col_names = FALSE, reformat = FALSE)
      message("Wrote: Lab!", cell, " = ", to_add[k])
    }
  }

  if (nrow(cfg_to_add) > 0) {
    sheet_append(url, cfg_to_add, sheet = "Config")
    message("Added to Config: ", paste(cfg_to_add$field, collapse = ", "))
  }

  message("\nDone. Now run tar_make() to check:")
  message("  tar_read(taxon_check)$checks")
}
