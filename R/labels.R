# Label drawing
# used packages: grid, qrcode, stringr, dplyr
#
# Three labels per specimen, in pin order:
#   locality (irreplaceable) | determination (replaceable) | ID + QR
#
# Called by scripts/print_labels.R, not by the targets pipeline: printing is a
# physical act you want to repeat, and targets skips what has not changed.
# Sizes come from the constants below, not from these comments.


# Print settings ----------------------------------------------------------

# FONT_SCALE multiplies every font size: 1.00 = as designed.
# At 3 pt a stroke is about one dot on a 600 dpi printer, which is what makes
# type look soft. In order of effect: print at 1200 dpi on a laser, keep
# everything pure black (grey is halftone-screened and turns to mush), and
# only then raise FONT_SCALE.
FONT_SCALE <- 1.00

# Pin mark.
#   "guide" -- a small grey cross where the pin goes under an average bee:
#              left of centre (the head points to the label's left end and the
#              pin goes through the mesothorax, in the front half of the body)
#              and a little above mid-height (the pin is right of the midline,
#              and the specimen's right is the label's top edge). Sources:
#              National Museums Scotland, specimen preparation; Museum of
#              Southwestern Biology, Specimen Labels (2002).
#   "none"  -- no mark. The text still keeps clear of the pin band.
# Either way no text is drawn in PIN_BAND_MM, so a pin through a large or a
# small bee still goes through blank card, not through letters.
PIN_MARK      <- "guide"
PIN_OFFSET_MM <- 2.0          # left of the label centre: ~1.3 mm for a 10 mm Andrena, ~3 mm for a bumblebee
PIN_BAND_MM   <- c(4.6, 5.9)  # blank band from the bottom edge; centre 0.75 mm above mid-height
PAD_MM        <- 0.5          # text margin, left and right

# Short SEF codes on the label (SE, Vg) rather than full names.
USE_SEF_CODES <- TRUE

# What the QR encodes.
#   "id"  — institution:collection:number without leading zeros, e.g.
#           "GU:ENT:36" for 0000036. ~21x21 modules, large enough for a
#           phone to read at 6 mm. RECOMMENDED.
#   "url" — the full Sheet link. ~41x41 modules at 6 mm is 0.15 mm per module,
#           below what a phone camera resolves: sharp to the eye, will not scan.
QR_CONTENT <- "id"

# Physical dimensions, in mm
LOC_W_MM   <- 16    # locality label
LOC_H_MM   <- 9     # shared height: it sets the height of the printed strip
DET_W_MM   <- 14    # determination label
ID_W_MM    <- 15    # ID label: QR on the left, pin mark kept clear
GAP_MM     <- 0     # labels touch; cut marks stand in for a gap
ROW_GAP_MM <- 0


# Drawing -----------------------------------------------------------------
# All Arial (sans), no italic, no serif — standard for physical labels.
# Pure black throughout: grey at this size screens into dots.

# Font sizes tuned so nothing overflows the labels
gp4b  <- gpar(fontsize = 3.5*FONT_SCALE, fontface = "bold",  fontfamily = "sans") # genus/species, first line
gp3   <- gpar(fontsize = 3  *FONT_SCALE,   fontface = "plain", fontfamily = "sans") # main content
gp25  <- gpar(fontsize = 2.5*FONT_SCALE, fontface = "plain", fontfamily = "sans") # secondary info
gpgps <- gpar(fontsize = 3.0*FONT_SCALE, fontface = "plain", fontfamily = "sans") # GPS coordinates
gp3b  <- gpar(fontsize = 3.6*FONT_SCALE, fontface = "bold",  fontfamily = "mono") # specimen ID
gprl  <- gpar(col = "black", lwd = 0.5)

# Sex/caste symbols (female, male, worker, gynandromorph) are missing from
# Arial, so they get their own font. Drawn as a separate grob after the
# species text.
SYMBOL_FONT <- if (.Platform$OS.type == "windows") "Segoe UI Symbol" else "DejaVu Sans"
gpsym <- gpar(fontsize = 4.2*FONT_SCALE, fontface = "plain", fontfamily = SYMBOL_FONT)

# Pin mark, drawn first so the text sits on top of it.
#   x_mm  where to put it; NULL = the guide position for a bee.
pin_mark <- function(width_mm, x_mm = NULL) {
  if (identical(PIN_MARK, "none")) return(nullGrob())
  if (is.null(x_mm)) x_mm <- width_mm / 2 - PIN_OFFSET_MM
  xc <- unit(x_mm, "mm")
  yc <- unit(mean(PIN_BAND_MM), "mm")
  gp <- gpar(col = "grey55", lwd = 0.5)
  grobTree(
    segmentsGrob(x0 = xc - unit(0.35,"mm"), y0 = yc,
                 x1 = xc + unit(0.35,"mm"), y1 = yc, gp = gp),
    segmentsGrob(x0 = xc, y0 = yc - unit(0.35,"mm"),
                 x1 = xc, y1 = yc + unit(0.35,"mm"), gp = gp)
  )
}

# Text fitting ------------------------------------------------------------
# Lines are cut by their printed WIDTH, not by a character count: "Wilhelm"
# is far wider than "illit". Widths are measured with the font the label uses
# (Helvetica metrics on the measuring device equal Arial's).

text_mm <- function(txt, gp) {
  if (is.null(txt) || length(txt) == 0 || is.na(txt) || txt == "") return(0)
  if (grDevices::dev.cur() == 1) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
  }
  convertWidth(grobWidth(textGrob(txt, gp = gp)), "mm", valueOnly = TRUE)
}

# Cut txt until it fits, showing the cut with "...".
fit_text <- function(txt, gp, max_mm) {
  if (is.na(txt) || txt == "" || text_mm(txt, gp) <= max_mm) return(txt)
  for (n in seq(nchar(txt) - 1, 1)) {
    cut <- paste0(sub("[[:space:],;]+$", "", substr(txt, 1, n)), "...")
    if (text_mm(cut, gp) <= max_mm) return(cut)
  }
  "..."
}

# Spread txt over two lines, breaking between words.
# Returns list(l1, l2, fits) -- fits is FALSE when line 2 had to be cut.
wrap2 <- function(txt, gp, max_mm) {
  if (is.na(txt) || txt == "") return(list(l1 = "", l2 = "", fits = TRUE))
  if (text_mm(txt, gp) <= max_mm) return(list(l1 = txt, l2 = "", fits = TRUE))
  w <- strsplit(txt, "\\s+")[[1]]
  k <- 1
  while (k < length(w) &&
         text_mm(paste(w[1:(k + 1)], collapse = " "), gp) <= max_mm) k <- k + 1
  l1 <- paste(w[1:k], collapse = " ")
  rest <- if (k < length(w)) paste(w[(k + 1):length(w)], collapse = " ") else ""
  if (text_mm(l1, gp) > max_mm) l1 <- fit_text(l1, gp, max_mm)
  fits <- text_mm(rest, gp) <= max_mm
  list(l1 = l1, l2 = if (fits) rest else fit_text(rest, gp, max_mm), fits = fits)
}

# A person's name, longest form first: "Wilhelm Osterman", "W. Osterman",
# "W.O.". Several people are separated by "|" in the Sheet.
name_forms <- function(x) {
  if (is.null(x) || is.na(x) || trimws(x) == "") return("")
  ppl  <- trimws(strsplit(x, "|", fixed = TRUE)[[1]])
  full <- paste(ppl, collapse = " & ")
  short <- paste(vapply(ppl, function(n) {
    p <- strsplit(n, "\\s+")[[1]]
    if (length(p) < 2) n else
      paste(paste0(substr(p[-length(p)], 1, 1), ".", collapse = " "), p[length(p)])
  }, character(1)), collapse = " & ")
  unique(c(full, short, make_initials(x)))
}

# The longest name form that fits between prefix and suffix.
fit_name <- function(prefix, name, suffix, gp, max_mm) {
  forms <- name_forms(name)
  for (f in forms) {
    txt <- str_squish(paste(prefix, f, suffix))
    if (text_mm(txt, gp) <= max_mm) return(txt)
  }
  fit_text(str_squish(paste(prefix, forms[length(forms)], suffix)), gp, max_mm)
}

# QR ----------------------------------------------------------------------

# A QR drawn as VECTOR rectangles, one per module. A rasterGrob would embed a
# small bitmap stretched to size and print blurry; rects stay sharp at any
# printer resolution.
#
# Module size decides whether it scans at all. Below roughly 0.25 mm a phone
# camera cannot resolve the grid, however sharp it looks to the eye — which is
# why the specimen label encodes the catalogue number and not a URL.
# Shared by the specimen ID label and the drawer card.
make_qr_grob <- function(content, side_mm, x0_mm = 0, y0_mm = 0, quiet = FALSE) {

  m <- qr_code(content)
  # qr_code() pads the code with its own white border (3 modules each side),
  # which ate a fifth of the square and pushed modules below 0.25 mm. Trim
  # it, then keep a 1.5-module white margin inside side_mm: with the white
  # label around it, the quiet zone stays about 3 modules wide.
  dk   <- (m == 1 | m == TRUE)
  keep_r <- range(which(rowSums(dk) > 0))
  keep_c <- range(which(colSums(dk) > 0))
  m <- m[keep_r[1]:keep_r[2], keep_c[1]:keep_c[2], drop = FALSE]
  n <- nrow(m)
  margin  <- 1.5
  cell_mm <- side_mm / (n + 2 * margin)
  x0_mm   <- x0_mm + margin * cell_mm
  y0_mm   <- y0_mm + margin * cell_mm

  if (!quiet) {
    message(sprintf("QR: %d x %d modules, %.3f mm each (%.1f mm square)",
                    n, n, cell_mm, side_mm))
    if (cell_mm < 0.25)
      message("     under ~0.25 mm per module — a phone will probably fail. ",
              "Shorten the payload or enlarge the code.")
  }

  # Matrix row 1 is the TOP of the code, so y is flipped
  dark <- which(m == 1 | m == TRUE, arr.ind = TRUE)
  rectGrob(
    x      = unit(x0_mm + (dark[, "col"] - 1) * cell_mm, "mm"),
    y      = unit(y0_mm + (n - dark[, "row"]) * cell_mm, "mm"),
    width  = unit(cell_mm, "mm"),
    height = unit(cell_mm, "mm"),
    just   = c("left", "bottom"),
    gp     = gpar(fill = "black", col = NA)   # col = NA: no hairline seams
  )
}


# ── Label 1: LOCALITY (LOC_W_MM x LOC_H_MM) ──────────────────────────────────
# Sits ~1 cm below the specimen on the pin. Collection event only, no taxonomy.
# This is the irreplaceable one: print it only once the data is in.

# The text of label 1 BEFORE truncation, with the width each line is allowed.
# make_locality_grob() draws these; check_labels() measures them. One shared
# assembly means a change to the layout cannot silently invalidate the check.
locality_lines <- function(sp) {

  # SEF style: short country code (SE) + province code (Vg), then the town.
  # Falls back to full names if USE_SEF_CODES is FALSE or no code is known.
  ctry <- if (USE_SEF_CODES) sef_code(sp$country, SEF_COUNTRY) else sp$country
  prov <- if (USE_SEF_CODES) sef_code(sp$stateProvince, SEF_PROVINCE) else sp$stateProvince

  # Sweden and Germany: country, province code, municipality. county is not
  # printed there: the Swedish lan does not nest under the landskap, and a
  # Landkreis plus a Gemeinde does not fit ("DE ST Mansfeld-Suedharz
  # Gerbstedt" is 33 characters).
  # France follows the French rule instead -- country, departement, commune
  # (Mouret et al., Osmia vol. 1, p. 12) -- so the departement, held in
  # county, is printed as its number and the region is not: "FR 26 Upie".
  is_fr  <- !is.na(sp$country) && trimws(sp$country) == "France"
  dep    <- if (USE_SEF_CODES) sef_code(sp$county, FR_DEPARTEMENT) else sp$county
  parts1 <- c(ctry, if (is_fr) dep else prov, sp$municipality)
  parts1 <- parts1[!is.na(parts1) & trimws(parts1) != ""]

  # Line 2 runs widest to most local (Mouret et al., Osmia vol. 1, p. 12).
  # A Swedish locality is written in postal order -- street, then place -- so
  # for Sweden the comma-separated parts are reversed FOR THE LABEL ONLY. The
  # Sheet keeps the correct address; this is a view of it.
  loc_raw <- if (is.na(sp$locality) || trimws(sp$locality) == "") "" else
             trimws(sp$locality)
  if (loc_raw != "" && !is.na(sp$country) && trimws(sp$country) == "Sweden") {
    seg <- trimws(strsplit(loc_raw, ",", fixed = TRUE)[[1]])
    seg <- seg[seg != ""]
    if (length(seg) > 1) loc_raw <- paste(rev(seg), collapse = ", ")
  }

  # Trap stations stay in the Sheet (they tell stations apart in the data)
  # but not on the label: "station 3" or "(station not recorded)" is dropped.
  loc_raw <- gsub("\\s*,?\\s*\\(?\\bstation\\b[^,)]*\\)?", "", loc_raw,
                  ignore.case = TRUE, perl = TRUE)
  loc_raw <- trimws(sub("[[:space:],;]+$", "", loc_raw))

  # The whole locality: it gets two lines (wrap2), and check_labels() reports
  # any that still do not fit, to be shortened in the Sheet. A cut locality
  # ("1795 Rte de") tells nobody where the bee was.
  list(
    list(name = "country/province/municipality",
         text = paste(parts1, collapse = " "), gp = gp4b, lines = 1),
    list(name = "locality",
         text = loc_raw,                       gp = gp3,  lines = 2)
  )
}


# Which text goes in which slot of label 1, and what had to be cut.
# Slots: two above the pin band, one below. Normally line 1 takes the first
# slot and the locality the other two. A municipality too long for one line
# ("DE ST Seegebiet Mansfelder Land") takes both upper slots, and the
# locality then has the lower one only.
locality_layout <- function(sp) {
  lines  <- locality_lines(sp)
  max_mm <- LOC_W_MM - 2 * PAD_MM
  head   <- lines[[1]]$text
  loc    <- lines[[2]]$text
  cut    <- character(0)
  if (text_mm(head, gp4b) <= max_mm) {
    w <- wrap2(loc, gp3, max_mm)
    if (!w$fits) cut <- "locality"
    list(top = head, top_bold2 = "", above = w$l1, below = w$l2, cut = cut)
  } else {
    h <- wrap2(head, gp4b, max_mm)
    if (!h$fits) cut <- "country/province/municipality"
    below <- fit_text(loc, gp3, max_mm)
    if (!identical(below, loc)) cut <- c(cut, "locality")
    list(top = h$l1, top_bold2 = h$l2, above = "", below = below, cut = cut)
  }
}

make_locality_grob <- function(sp) {

  # Lines 1 and 2 come from locality_lines(), so the check in R/checks.R
  # measures exactly what gets printed. Every truncation shows its cut: without
  # the ellipsis a shortened name reads as a whole one, and
  # "DE ST Altmarkkreis Sa..." pinned under a specimen is expensive to undo.
  max_mm <- LOC_W_MM - 2 * PAD_MM
  L      <- locality_layout(sp)

  # Line 3: GPS at 5 decimals. Test for NA only — decimalLatitude may arrive
  # numeric or text depending on how the Sheet column is formatted.
  lat_val <- suppressWarnings(as.numeric(sp$decimalLatitude))
  lon_val <- suppressWarnings(as.numeric(sp$decimalLongitude))
  coords <- if (!is.na(lat_val) && !is.na(lon_val)) {
    paste0(formatC(lat_val, format = "f", digits = 5),
           "  ",
           formatC(lon_val, format = "f", digits = 5))
  } else ""

  # Line 4: date + collector, full name when it fits ("Wilhelm Osterman"),
  # else "W. Osterman", else initials.
  date_col <- fit_name(if (is.na(sp$eventDate)) "" else as.character(sp$eventDate),
                       sp$recordedBy, "", gp3, max_mm)

  # Heights in mm from the bottom edge. Nothing is drawn in PIN_BAND_MM.
  at <- function(mm) unit(mm, "mm")
  x  <- unit(PAD_MM, "mm")
  grobTree(
    rectGrob(gp = gpar(col = "black", fill = NA, lwd = 0.5)),
    pin_mark(LOC_W_MM),
    textGrob(L$top,       x = x, y = at(8.30), just = c("left","top"), gp = gp4b),
    textGrob(L$top_bold2, x = x, y = at(7.05), just = c("left","top"), gp = gp4b),
    textGrob(L$above,     x = x, y = at(6.95), just = c("left","top"), gp = gp3),
    # -- pin band --
    textGrob(L$below,     x = x, y = at(4.35), just = c("left","top"), gp = gp3),
    textGrob(coords,   x = x, y = at(3.30), just = c("left","top"), gp = gpgps),
    linesGrob(x = unit(c(PAD_MM, LOC_W_MM - PAD_MM), "mm"),
              y = at(c(2.15, 2.15)), gp = gprl),
    textGrob(date_col, x = x, y = at(1.85), just = c("left","top"), gp = gp3)
  )
}

# ── Label 2: DETERMINATION (DET_W_MM x LOC_H_MM) ─────────────────────────────
# Below the locality label. On redetermination, flip the old one upside down
# and pin the new one above it.
make_det_grob <- function(sp) {

  ok <- function(x) !is.null(x) && !is.na(x) && trimws(x) != ""

  # Line 1: genus. If empty, fall back to family then order, so a
  # family-level determination does not print a near-blank label.
  # A filled genus always wins: family never appears next to a genus.
  taxon_line <- if (ok(sp$genus))  sp$genus
           else if (ok(sp$family)) sp$family
           else if (ok(sp$order))  sp$order
           else ""
  max_mm <- DET_W_MM - 2 * PAD_MM
  genus_line <- fit_text(taxon_line, gp4b, max_mm)

  # Line 2: epithet + sex + qualifier.
  #   genus known, species unknown -> "sp."
  #   no genus (family or order)   -> "indet.", because "sp." under a family
  #                                   name would read as a species
  species_txt <- if (ok(sp$specificEpithet)) sp$specificEpithet
            else if (ok(sp$genus))           "sp."
            else                             "indet."
  qualifier   <- if (ok(sp$identificationQualifier))
                   paste0(sp$identificationQualifier, " ") else ""
  sym <- if (ok(sp$sex_label)) sp$sex_label else ""
  # The symbol at the right edge takes ~1.6 mm, plus a gap.
  species_line <- fit_text(str_squish(paste0(qualifier, species_txt)), gp4b,
                           max_mm - if (sym != "") 2.0 else 0)

  at <- function(mm) unit(mm, "mm")
  x  <- unit(PAD_MM, "mm")
  species_grob <- textGrob(species_line, x = x, y = at(7.15),
                           just = c("left","top"), gp = gp4b)
  # Right-aligned at the label edge: same place on every label, easy to scan
  # in a drawer. No source prescribes its position; the epithet is fitted to
  # leave it room.
  sym_grob <- textGrob(sym, x = unit(DET_W_MM - PAD_MM, "mm"),
                       y = at(7.45), just = c("right","top"), gp = gpsym)

  # Line 3: authorship. A cut must show: "(Radoszkowski, 18" reads as a typo.
  author <- fit_text(if (ok(sp$scientificNameAuthorship))
                       sp$scientificNameAuthorship else "", gp25, max_mm)

  # Line 4: "det. Laure Rapp 2026", shortened to "det. L. Rapp 2026" or
  # initials only when the full name does not fit.
  det <- if (ok(sp$identifiedBy))
           fit_name("det.", sp$identifiedBy,
                    if (ok(sp$det_year)) sp$det_year else "", gp3, max_mm)
         else ""

  grobTree(
    rectGrob(gp = gpar(col = "black", fill = NA, lwd = 0.5)),
    pin_mark(DET_W_MM),
    textGrob(genus_line, x = x, y = at(8.40), just = c("left","top"), gp = gp4b),
    species_grob,
    sym_grob,
    # -- pin band --
    textGrob(author,     x = x, y = at(4.30), just = c("left","top"), gp = gp25),
    linesGrob(x = unit(c(PAD_MM, DET_W_MM - PAD_MM), "mm"),
              y = at(c(2.15, 2.15)), gp = gprl),
    textGrob(det,        x = x, y = at(1.85), just = c("left","top"), gp = gp3)
  )
}

# ── Label 3: ID + QR (ID_W_MM x LOC_H_MM) ────────────────────────────────────
# Bottom of the pin — the database reference.
# QR on the left, the Darwin Core triplet in text on the right, so the label
# is readable by machine and by eye. What the QR holds is set by QR_CONTENT.
make_id_grob <- function(sp, sheet_id = NULL) {

  # QR_CONTENT == "url" builds a Sheet link filtered on this specimen;
  # anything else encodes the catalogue number alone (the default, and the
  # only payload small enough to scan reliably at this size).
  if (identical(QR_CONTENT, "url") &&
      !is.null(sheet_id) && !is.na(sheet_id) && sheet_id != "") {
    qr_content <- paste0(
      "https://docs.google.com/spreadsheets/d/",
      sheet_id,
      "/gviz/tq?tqx=out:html&tq=select%20*%20where%20A='",
      sp$lbl_id, "'")
  } else {
    # "GU:ENT:36". Leading zeros dropped to keep the QR small; a
    # non-numeric catalogue number is kept as written.
    num <- suppressWarnings(as.integer(sp$lbl_id))
    qr_content <- paste(sp$lbl_institution, sp$lbl_collection,
                        if (is.na(num)) sp$lbl_id else num, sep = ":")
  }

  qr_grob <- make_qr_grob(qr_content, side_mm = 6.2, x0_mm = 0.5, y0_mm = 0.5)

  grobTree(
    rectGrob(gp = gpar(col = "black", fill = NA, lwd = 0.5)),
    # The QR fills the left part, so the mark goes in the blank column
    # between the QR (ends at 6.7 mm) and the text.
    pin_mark(ID_W_MM, x_mm = 7.5),
    # QR code bottom-left (square) — drawn FIRST so the cross sits on top of it
    qr_grob,
    # Text to the right of the QR: institution / collection / number
    # on three stacked lines (reconstructs the Darwin Core triplet for humans)
    # institutionCode — top
    textGrob(sp$lbl_institution,
             x = 0.73, y = 0.80, just = c("centre","top"),
             gp = gpar(fontsize = 3.1*FONT_SCALE, fontfamily = "sans", col = "black")),
    # collectionCode — middle, black
    textGrob(sp$lbl_collection,
             x = 0.73, y = 0.56, just = c("centre","top"),
             gp = gpar(fontsize = 3.1*FONT_SCALE, fontfamily = "sans", col = "black")),
    # catalogNumber — the key info, bold, larger
    textGrob(sp$lbl_id,
             x = 0.73, y = 0.32, just = c("centre","top"), gp = gp3b)
  )
}


# PDF rendering -----------------------------------------------------------

# Draws the chosen labels at true physical size on A4 pages.
#   specimens  table from build_specimens(), already filtered
#   which      subset of c("locality","det","id"), in pin order
#   out_path   where to write the PDF
#   sheet_id   Google Sheet id, only used when QR_CONTENT == "url"
# Returns the path to the PDF.
make_labels_pdf <- function(specimens,
                            which    = c("locality", "det", "id"),
                            out_path = NULL,
                            sheet_id = NULL) {

  which <- intersect(c("locality", "det", "id"), which)   # garde l'ordre epingle
  if (length(which) == 0)
    stop("No valid label type: use locality, det, id.")
  if (nrow(specimens) == 0)
    stop("No specimens to print.")

  if (is.null(out_path)) {
    dir.create("output", showWarnings = FALSE)
    out_path <- file.path("output",
      paste0("labels_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".pdf"))
  }
  dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)

  to_in <- function(mm) mm / 25.4

  PANELS <- list(
    locality = list(w = to_in(LOC_W_MM), draw = function(sp) make_locality_grob(sp)),
    det      = list(w = to_in(DET_W_MM), draw = function(sp) make_det_grob(sp)),
    id       = list(w = to_in(ID_W_MM),  draw = function(sp) make_id_grob(sp, sheet_id = sheet_id))
  )[which]

  gap     <- to_in(GAP_MM)
  row_gap <- to_in(ROW_GAP_MM)
  loc_h   <- to_in(LOC_H_MM)

  panel_w <- vapply(PANELS, function(p) p$w, numeric(1))
  panel_x <- cumsum(c(0, head(panel_w + gap, -1)))
  cut_x   <- c(panel_x, panel_x[length(panel_x)] + tail(panel_w, 1))
  strip_w <- sum(panel_w) + gap * (length(panel_w) - 1)
  strip_h <- loc_h

  page_w <- 8.27; page_h <- 11.69; margin <- 0.20
  cols_pp <- floor((page_w - 2 * margin) / strip_w)
  rows_pp <- floor((page_h - 2 * margin) / (strip_h + row_gap))
  n_pp    <- cols_pp * rows_pp
  n_pages <- ceiling(nrow(specimens) / n_pp)

  message(sprintf("Strip: %s = %.1f mm wide x %d mm high",
                  paste(which, collapse = " + "), strip_w * 25.4, LOC_H_MM))
  message(sprintf("Layout: %d cols x %d rows = %d specimens per page",
                  cols_pp, rows_pp, n_pp))
  message(sprintf("%d specimen(s) across %d page(s)", nrow(specimens), n_pages))
  message("PRINT AT 100 % / actual size — never \"fit to page\"")

  # cairo_pdf embeds fonts as outlines and handles accented characters
  # (Ugglarp, Goteborg, Aland) — both matter for sharp printing.
  if (capabilities("cairo")) {
    grDevices::cairo_pdf(out_path, width = page_w, height = page_h, onefile = TRUE)
  } else {
    grDevices::pdf(out_path, width = page_w, height = page_h, paper = "a4")
  }
  on.exit(grDevices::dev.off(), add = TRUE)

  for (page in seq_len(n_pages)) {

    idx   <- ((page - 1) * n_pp + 1):min(page * n_pp, nrow(specimens))
    pg_sp <- specimens[idx, ]
    grid.newpage()

    for (i in seq_len(nrow(pg_sp))) {
      sp  <- pg_sp[i, ]
      col <- ((i - 1) %% cols_pp) + 1
      row <- ceiling(i / cols_pp)

      x0 <- (margin + (col - 1) * strip_w) / page_w
      y0 <- 1 - (margin + row * strip_h + (row - 1) * row_gap) / page_h

      for (k in seq_along(PANELS)) {
        pushViewport(viewport(
          x = x0 + panel_x[k] / page_w, y = y0,
          width = panel_w[k] / page_w, height = loc_h / page_h,
          just = c("left", "bottom")))
        grid.draw(PANELS[[k]]$draw(sp))
        popViewport()
      }
    }

    # Crop marks, aligned exactly on the label viewports
    n_rows_page <- ceiling(nrow(pg_sp) / cols_pp)
    pushViewport(viewport())

    for (c in seq_len(cols_pp)) {
      strip_left <- margin + (c - 1) * strip_w
      for (bx in cut_x) {
        x_at <- (strip_left + bx) / page_w
        grid.lines(
          x = unit(c(x_at, x_at), "npc"),
          # npc counts from the page BOTTOM: measure from the top, like the rows.
          y = unit(1 - c((margin - 0.08) / page_h,
                         (margin + n_rows_page * strip_h + 0.08) / page_h), "npc"),
          gp = gpar(col = "grey55", lwd = 0.5))
      }
    }

    for (r in seq_len(n_rows_page)) {
      row_bottom <- 1 - (margin + r * strip_h) / page_h
      for (y_at in c(row_bottom + strip_h / page_h, row_bottom)) {
        grid.lines(
          x = unit(c((margin - 0.08) / page_w,
                     (margin + cols_pp * strip_w + 0.08) / page_w), "npc"),
          y = unit(c(y_at, y_at), "npc"),
          gp = gpar(col = "grey55", lwd = 0.5))
      }
    }
    popViewport()
  }

  out_path
}


# Print log ---------------------------------------------------------------

# Printing is not a target, so the record of what was printed is kept here.
# This file IS versioned: for a museum collection, knowing which label was
# produced when has value.
log_print <- function(specimens, which, out_path, path = "export/print_log.csv") {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  entry <- data.frame(
    printed_at    = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    labels        = paste(which, collapse = "+"),
    n_specimens   = nrow(specimens),
    first_id      = specimens$catalogNumber[1],
    last_id       = specimens$catalogNumber[nrow(specimens)],
    pdf           = basename(out_path),
    stringsAsFactors = FALSE
  )
  if (file.exists(path)) {
    old <- utils::read.csv(path, colClasses = "character")
    entry <- rbind(old, entry)
  }
  utils::write.csv(entry, path, row.names = FALSE)
  message("Print log updated: ", path)
  invisible(path)
}
