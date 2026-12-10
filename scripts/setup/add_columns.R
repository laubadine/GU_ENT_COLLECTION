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

library(googlesheets4)
library(dplyr)

tar_source_or_stop <- function() {
  if (file.exists("R/sheet.R")) { targets::tar_source(); return(invisible(TRUE)) }
  stop("Run this script from the root of GU_ENT_COLLECTION.")
}
tar_source_or_stop()

url <- get_sheet_url()
if (is.na(url))
  stop("No scripts/sheet_config.R. Run init_sheet_config(\"your-url\") first.")

gs4_auth(email = TRUE)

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
  "institutionCode", "GU",                        "Goteborgs Universitet",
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
