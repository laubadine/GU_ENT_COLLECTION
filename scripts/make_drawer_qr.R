# ============================================================
#  Drawer / cabinet QR cards
#
#  A card to tape on the drawer, with a QR big enough to scan and the line
#  telling people what to do with the number on the specimen label.
#
#  Why not on the specimen: at 6.2 mm a URL gives modules of about 0.15 mm,
#  under what a phone camera resolves. At 40 mm any URL scans comfortably.
#
#  Usage:  edit the block below, then source("scripts/make_drawer_qr.R")
# ============================================================

library(targets)
library(grid)
library(qrcode)
tar_source()

# ── Settings — this block is the only thing to change ────────────────────────

# MODE
#   "one"   a single card for the whole collection
#   "boxes" one card per storage box, each QR filtered to that box
MODE <- "one"

# "one" mode: what the QR opens. Any length, the code grows to fit.
# NULL uses the Google Sheet from scripts/sheet_config.R.
URL <- NULL

# "boxes" mode: which Field column holds the box, and which tab it is in.
BOX_COLUMN <- "storageLocation"
BOX_TAB    <- "Field"

# Which boxes. NULL = every box. Otherwise name them, to reprint just one
# card without regenerating the rest:
#   BOXES <- c("Box A")
BOXES <- NULL

# Also write a printable list of what is in those boxes, next to the cards.
# The cards and the inventory are independent: tar_make() writes the full
# inventory without making cards, and this writes cards without touching it.
ALSO_INVENTORY <- FALSE

TITLE    <- "GU Entomological Collection"
SUBTITLE <- "University of Gothenburg - VEK"

# Read standing in front of a cabinet, so keep it short.
FOOTER <- paste("Scan to open the collection database,",
                "then look up the 7-digit number printed",
                "on the specimen label.")

# In "one" mode you can also pass a NAMED vector to get several cards by hand;
# the names become the subtitles.

W_MM  <- 70    # card width
H_MM  <- 90    # card height
QR_MM <- 40    # QR side. Bigger is always safer; 40 mm is comfortable.

OUT <- "output/drawer_cards.pdf"

# ── Build ────────────────────────────────────────────────────────────────────

sheet_url <- get_sheet_url()

if (MODE == "boxes") {

  if (is.na(sheet_url))
    stop("\"boxes\" mode needs the Sheet. Run init_sheet_config(\"your-url\").")

  cards <- box_cards(tar_read(field_raw), sheet_url,
                     tab = BOX_TAB, column = BOX_COLUMN, only = BOXES)
  message(sprintf("%d box(es): %s", length(cards$urls),
                  paste(names(cards$urls), collapse = ", ")))

  make_drawer_pdf(cards$urls, TITLE, footer = FOOTER, notes = cards$notes,
                  out_path = OUT, w_mm = W_MM, h_mm = H_MM, qr_mm = QR_MM)

  if (ALSO_INVENTORY)
    box_inventory(tar_read(specimens), column = BOX_COLUMN,
                  path = "export/box_inventory_selected.csv",
                  only = names(cards$urls))

} else {

  if (is.null(URL)) {
    URL <- sheet_url
    if (is.na(URL))
      stop("No scripts/sheet_config.R, and URL is NULL. ",
           "Set URL above, or run init_sheet_config(\"your-url\").")
  }
  make_drawer_pdf(URL, TITLE, SUBTITLE, FOOTER,
                  out_path = OUT, w_mm = W_MM, h_mm = H_MM, qr_mm = QR_MM)
}

message("\nPrint at 100 % / actual size, like the labels.")
message("Unlike the specimen labels, these are meant to be reprinted:")
message("when the data moves to GBIF or elsewhere, change URL and run again.")
