# ============================================================
#  GU_ENT_COLLECTION — pipeline
#  University of Gothenburg, entomological collection
#
#  tar_make()  builds everything. See the bottom of this file.
# ============================================================
library(targets)
library(qs2)      # needed by targets for format = "qs"

# grid and dplyr are attached here as well as in tar_option_set(packages=).
# tar_source() evaluates the top-level constants in R/ before any target
# runs, and those need gpar() (labels.R) and tribble() (taxonomy.R);
# tar_option_set() comes too late for them.
library(grid)
library(dplyr)

tar_option_set(
  packages = c("dplyr", "readr", "stringr", "tidyr", "lubridate",
               "googlesheets4", "grid", "qrcode"),
  format   = "qs"
)

tar_source()      # loads R/

list(

  # Read -------------------------------------------------------------------
  # The Sheet changes outside Git, so it is re-read on every run (cue
  # "always"). targets then compares the HASH of what was read: if nobody
  # touched the Sheet, everything downstream is skipped anyway.
  # No Sheet access falls back to data/*.csv — see read_tab().
  tar_target(sheet_url,   get_sheet_url(),                     cue = tar_cue(mode = "always")),
  tar_target(field_raw,   read_tab(sheet_url, "Field"),        cue = tar_cue(mode = "always")),
  tar_target(lab_raw,     read_tab(sheet_url, "Lab"),          cue = tar_cue(mode = "always")),
  tar_target(contrib_raw, read_tab(sheet_url, "Contributors"), cue = tar_cue(mode = "always")),
  tar_target(config_raw,  read_tab(sheet_url, "Config"),       cue = tar_cue(mode = "always")),
  tar_target(sites_raw,   read_tab(sheet_url, "Sites"),        cue = tar_cue(mode = "always")),
  tar_target(datasets_raw, read_tab(sheet_url, "Datasets"),   cue = tar_cue(mode = "always")),

  tar_target(cfg, as_config(config_raw)),

  # Backup -----------------------------------------------------------------
  # data/*.csv is the versioned snapshot of the Sheet, and the only record of
  # what it contained. format = "file" makes targets track it on disk.
  tar_target(field_csv,   write_backup(field_raw,   "data/field.csv"),        format = "file"),
  tar_target(lab_csv,     write_backup(lab_raw,     "data/lab.csv"),          format = "file"),
  tar_target(contrib_csv, write_backup(contrib_raw, "data/contributors.csv"), format = "file"),
  tar_target(config_csv,  write_backup(config_raw,  "data/config.csv"),       format = "file"),
  tar_target(sites_csv,   write_backup(sites_raw,   "data/sites.csv"),        format = "file"),
  tar_target(datasets_csv, write_backup(datasets_raw, "data/datasets.csv"),   format = "file"),

  # Build ------------------------------------------------------------------
  tar_target(specimens, build_specimens(field_raw, lab_raw, contrib_raw, cfg)),

  # Checks -----------------------------------------------------------------
  # Each returns a named logical vector plus the offending rows, and prints
  # OK or PROBLEM. tar_read(<name>) gives the detail.
  tar_target(data_check,     check_data(field_raw, lab_raw, contrib_raw)),
  tar_target(province_check, check_province(specimens)),
  tar_target(taxon_check,    check_taxonomy(specimens)),
  tar_target(site_check,     check_sites(field_raw, sites_raw)),
  tar_target(label_check,    check_labels(specimens)),
  tar_target(geography_check, check_geography(specimens)),

  # Export -----------------------------------------------------------------
  # datasets_raw and sites_raw carry the project-level and site-level terms
  # (protocol, effort, rightsHolder, license, dynamicProperties). They are
  # joined inside export_dwc, so they are stored once instead of on every row.
  tar_target(dwc_csv, export_dwc(specimens, cfg, datasets_raw, sites_raw,
                                 "export/GU_ENT_DarwinCore.csv"),
             format = "file"),

  # What is in which box. The drawer card carries the QR (always current);
  # this carries the list (a snapshot), so the card never goes stale.
  tar_target(inventory_csv, box_inventory(specimens), format = "file")
)

# TO COPY PASTE IN THE CONSOLE
# tar_make()                   # run the pipeline — DO NOT UNCOMMENT (loop)
# tar_read(data_check)         # duplicates, dates, coordinates
# tar_read(province_check)     # stateProvince values that are not landskap
# tar_read(taxon_check)        # unknown genera, rank mismatches
# tar_read(site_check)         # locationIDs, and cells edited away from the gazetteer
# tar_read(label_check)        # label lines that will print truncated
# tar_read(geography_check)    # stateProvince/county vs the coordinates
# tar_read(specimens)          # the joined table
# tar_visnetwork()             # the pipeline graph
#
# Labels are not a target: printing is a physical act you want to repeat,
# and targets skips what has not changed.
# source("scripts/print_labels.R")
