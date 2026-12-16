# ============================================================
#  Print labels — NOT part of the targets pipeline
#
#  Not a target: targets is a cache, built to NOT redo what has not changed.
#  But you reprint because a sheet fed through the printer crooked, not
#  because the data moved.
#
#  Usage:
#    1. tar_make()                      refresh the data
#    2. adjust the settings below
#    3. source("scripts/print_labels.R")
#
#  PRINT AT 100 % / actual size. Never "fit to page".
#  Laser, 1200 dpi, archival acid-free paper 100-120 g.
# ============================================================

library(targets)
library(dplyr)
library(stringr)
library(grid)
library(qrcode)

tar_source()   # charge R/

# ── Settings ─────────────────────────────────────────────────────────────────

# Both are ASKED in the Console when you source this script. The values here
# are only used when it runs non-interactively (Rscript).
# Which specimens. "" = all. Otherwise "10-25" or "3, 7, 10-14".
PRINT_WHICH <- ""

# Which labels, in pin order.
WHICH_LABELS <- c("locality", "det", "id")

if (interactive()) {
  PRINT_WHICH <- readline(
    "Which specimens? e.g. 10-25 or 3, 7, 10-14 (Enter = all): ")
  ans <- readline(
    "Which labels? l = locality, d = det, i = id, e.g. ldi or d (Enter = all): ")
  ans <- tolower(gsub("[^ldiLDI]", "", ans))
  if (ans != "") {
    WHICH_LABELS <- c(l = "locality", d = "det", i = "id")[
      unique(strsplit(ans, "")[[1]])]
    WHICH_LABELS <- unname(WHICH_LABELS)
  }
}

# ── Data ─────────────────────────────────────────────────────────────────────

specimens <- tar_read(specimens)

# The checks already ran in the pipeline. They are enforced again here because
# a wrong label, once pinned, is expensive to undo.
pc <- tar_read(province_check)
if (!all(pc$checks)) {
  print(pc$bad)
  stop("Unrecognised stateProvince on the rows above. ",
       "Fix the Sheet, rerun tar_make(), then come back here.")
}

# ── Selection ────────────────────────────────────────────────────────────────

parse_selection <- function(txt, available) {
  if (is.na(txt) || trimws(txt) == "") return(available)
  out <- integer(0)
  for (ch in str_trim(str_split(txt, ",")[[1]])) {
    if (ch == "") next
    if (str_detect(ch, "^\\d+\\s*-\\s*\\d+$")) {
      ends <- as.integer(str_trim(str_split(ch, "-")[[1]]))
      out  <- c(out, seq(min(ends), max(ends)))
    } else if (str_detect(ch, "^\\d+$")) {
      out <- c(out, as.integer(ch))
    } else {
      warning("Unreadable selection, ignored: ", ch)
    }
  }
  sort(unique(out))
}

nums      <- suppressWarnings(as.integer(specimens$catalogNumber))
available <- sort(nums[!is.na(nums)])
message(sprintf("Available: %s to %s (%d specimens)",
                pad_id(min(available)), pad_id(max(available)), length(available)))

want <- parse_selection(PRINT_WHICH, available)
sel  <- specimens[!is.na(nums) & nums %in% want, ]

absent <- setdiff(want, available)
if (length(absent) > 0 && trimws(PRINT_WHICH) != "")
  message("Not in the collection, skipped: ",
          paste(pad_id(absent), collapse = ", "))

# ── Print ────────────────────────────────────────────────────────────────────

pdf_path <- make_labels_pdf(sel, which = WHICH_LABELS)
log_print(sel, WHICH_LABELS, pdf_path)

message("\nPDF: ", pdf_path)
message("Pin order, top to bottom: Locality | Determination | ID")
