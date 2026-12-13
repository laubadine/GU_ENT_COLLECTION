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

# Where to draw the pin mark: "centre" (museum standard), "top", "none".
PIN_MARK <- "centre"

# Short SEF codes on the label (SE, Vg) rather than full names.
USE_SEF_CODES <- TRUE

# What the QR encodes.
#   "id"  — the catalogue number alone. ~21x21 modules, large enough for a
#           phone to read at 6 mm. RECOMMENDED.
#   "url" — the full Sheet link. ~41x41 modules at 6 mm is 0.15 mm per module,
#           below what a phone camera resolves: sharp to the eye, will not scan.
QR_CONTENT <- "id"

# Physical dimensions, in mm
LOC_W_MM   <- 16    # locality label
LOC_H_MM   <- 9     # shared height: it sets the height of the printed strip
DET_W_MM   <- 16    # determination label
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

# Pin mark, drawn first so the text sits on top of it.
pin_mark <- function() {
  if (identical(PIN_MARK, "none")) return(nullGrob())
  yc <- unit(1, "npc") - unit(0.7, "mm")
  if (identical(PIN_MARK, "centre")) yc <- unit(0.5, "npc")
  gp <- gpar(col = if (identical(PIN_MARK, "centre")) "grey55" else "black",
             lwd = 0.5)
  grobTree(
    segmentsGrob(x0 = unit(0.5,"npc") - unit(0.35,"mm"), y0 = yc,
                 x1 = unit(0.5,"npc") + unit(0.35,"mm"), y1 = yc, gp = gp),
    segmentsGrob(x0 = unit(0.5,"npc"), y0 = yc - unit(0.35,"mm"),
                 x1 = unit(0.5,"npc"), y1 = yc + unit(0.35,"mm"), gp = gp)
  )
}                               # divider line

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
  n <- nrow(m)
  cell_mm <- side_mm / n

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
# How many characters each text line of label 1 may hold.
LOC_LINE_MAX <- 25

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

  # First 3 words of locality, guarding against NA from word()
  loc2 <- if (loc_raw == "") "" else {
    w <- word(loc_raw, 1, pmin(3, str_count(loc_raw, "\\S+")))
    if (is.na(w)) loc_raw else w
  }
  # Cutting at a word can leave the separator that followed it dangling:
  # "Eisleben, urban wasteland, 100 x 50 m plot" gives "Eisleben, urban
  # wasteland,". That trailing comma costs a character and reads as an
  # unfinished sentence. Only comma and semicolon are stripped -- a full stop
  # can belong to an abbreviation.
  loc2 <- sub("[[:space:],;]+$", "", loc2)

  list(
    list(name = "country/province/municipality",
         text = paste(parts1, collapse = " "), max = LOC_LINE_MAX),
    list(name = "locality",
         text = loc2,                          max = LOC_LINE_MAX)
  )
}


make_locality_grob <- function(sp) {

  # Lines 1 and 2 come from locality_lines(), so the check in R/checks.R
  # measures exactly what gets printed. Every truncation shows its cut: without
  # the ellipsis a shortened name reads as a whole one, and
  # "DE ST Altmarkkreis Sa..." pinned under a specimen is expensive to undo.
  lines <- locality_lines(sp)
  loc1  <- str_trunc(lines[[1]]$text, lines[[1]]$max, ellipsis = "...")
  loc2  <- str_trunc(lines[[2]]$text, lines[[2]]$max, ellipsis = "...")

  # Line 3: GPS at 5 decimals. Test for NA only — decimalLatitude may arrive
  # numeric or text depending on how the Sheet column is formatted.
  lat_val <- suppressWarnings(as.numeric(sp$decimalLatitude))
  lon_val <- suppressWarnings(as.numeric(sp$decimalLongitude))
  coords <- if (!is.na(lat_val) && !is.na(lon_val)) {
    paste0(formatC(lat_val, format = "f", digits = 5),
           "  ",
           formatC(lon_val, format = "f", digits = 5))
  } else ""

  # Line 4: Date + collector initials (after divider line)
  date_col <- str_trunc(
    str_squish(paste(
      sp$eventDate,
      if_else(!is.na(sp$collector_initials) & sp$collector_initials != "",
              paste0("  ", sp$collector_initials), "")
    )),
    25, ellipsis = "...")

  grobTree(
    rectGrob(gp = gpar(col = "black", fill = NA, lwd = 0.5)),
    pin_mark(),
    # Lines fill more of the height; divider lower to give locality room
    textGrob(loc1,     x = 0.04, y = 0.83, just = c("left","top"), gp = gp4b),
    textGrob(loc2,     x = 0.04, y = 0.66, just = c("left","top"), gp = gp3),
    textGrob(coords,   x = 0.04, y = 0.40, just = c("left","top"), gp = gpgps),
    # Divider lower down, leaving little bottom margin
    linesGrob(x = c(0.04, 0.96), y = c(0.26, 0.26), gp = gprl),
    textGrob(date_col, x = 0.04, y = 0.18, just = c("left","top"), gp = gp3)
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
  genus_line <- str_trunc(taxon_line, 22, ellipsis = "...")

  # Line 2: epithet + sex + qualifier.
  #   genus known, species unknown -> "sp."
  #   no genus (family or order)   -> "indet.", because "sp." under a family
  #                                   name would read as a species
  species_txt <- if (ok(sp$specificEpithet)) sp$specificEpithet
            else if (ok(sp$genus))           "sp."
            else                             "indet."
  qualifier   <- if (ok(sp$identificationQualifier))
                   paste0(sp$identificationQualifier, " ") else ""
  species_line <- str_trunc(
    str_squish(paste0(qualifier, species_txt, " ", sp$sex_label)),
    22, ellipsis = "...")

  # Line 3: Authorship in parentheses if combination changed
  author <- str_trunc(
    if_else(!is.na(sp$scientificNameAuthorship) &
              sp$scientificNameAuthorship != "",
            sp$scientificNameAuthorship, ""),
    # Cut authorship must show it: "(Radoszkowski, 18" reads as a typo in the
    # year rather than as missing text.
    25, ellipsis = "...")

  # Line 4: Determination — initials + year
  det <- str_trunc(
    if_else(!is.na(sp$identifiedBy) & sp$identifiedBy != "",
            paste0("det. ", sp$identifier_initials,
                   if_else(!is.na(sp$det_year) & sp$det_year != "",
                           paste0(" ", sp$det_year), "")),
            ""),
    25, ellipsis = "...")

  grobTree(
    rectGrob(gp = gpar(col = "black", fill = NA, lwd = 0.5)),
    pin_mark(),
    # Genus line 1, species line 2 (bold), author line 3, det line 4
    textGrob(genus_line,   x = 0.04, y = 0.83, just = c("left","top"), gp = gp4b),
    textGrob(species_line, x = 0.04, y = 0.66, just = c("left","top"), gp = gp4b),
    textGrob(author,       x = 0.04, y = 0.46, just = c("left","top"), gp = gp25),
    # Divider lower down, leaving little bottom margin
    linesGrob(x = c(0.04, 0.96), y = c(0.26, 0.26), gp = gprl),
    textGrob(det,          x = 0.04, y = 0.18, just = c("left","top"), gp = gp3)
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
    qr_content <- sp$lbl_id   # fallback: encode just the ID text
  }

  qr_grob <- make_qr_grob(qr_content, side_mm = 6.2, x0_mm = 0.5, y0_mm = 0.5)

  grobTree(
    rectGrob(gp = gpar(col = "black", fill = NA, lwd = 0.5)),
    pin_mark(),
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
          y = unit(c((margin - 0.08) / page_h,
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
