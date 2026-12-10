# Taxonomy: genus lookup, catalogue numbers
# used packages: dplyr, tibble, stringr


# Genus lookup ------------------------------------------------------------

# ── Taxonomy lookup table: genus -> family + tribe ────────────────────────────
# Covers the Swedish bee genera (all 6 families present in Sweden).
# family is reliable; tribe is given where well-established.
# Add new genera here as you encounter them.
GENUS_TAXONOMY <- tribble(
  ~genus,          ~family,         ~tribe,
  # -- Andrenidae --
  "Andrena",       "Andrenidae",    "Andrenini",
  "Panurginus",    "Andrenidae",    "Panurgini",
  "Panurgus",      "Andrenidae",    "Panurgini",
  # -- Apidae --
  "Anthophora",    "Apidae",        "Anthophorini",
  "Apis",          "Apidae",        "Apini",
  "Biastes",       "Apidae",        "Biastini",
  "Bombus",        "Apidae",        "Bombini",
  "Ceratina",      "Apidae",        "Ceratinini",
  "Epeolus",       "Apidae",        "Epeolini",
  "Eucera",        "Apidae",        "Eucerini",
  "Melecta",       "Apidae",        "Melectini",
  "Nomada",        "Apidae",        "Nomadini",
  "Xylocopa",      "Apidae",        "Xylocopini",
  # -- Colletidae --
  "Colletes",      "Colletidae",    "Colletini",
  "Hylaeus",       "Colletidae",    "Hylaeini",
  # -- Halictidae --
  "Dufourea",      "Halictidae",    "Rophitini",
  "Halictus",      "Halictidae",    "Halictini",
  "Lasioglossum",  "Halictidae",    "Halictini",
  "Rophites",      "Halictidae",    "Rophitini",
  "Seladonia",     "Halictidae",    "Halictini",
  "Sphecodes",     "Halictidae",    "Sphecodini",
  # -- Megachilidae --
  "Aglaoapis",     "Megachilidae",  "Dioxyini",
  "Anthidium",     "Megachilidae",  "Anthidiini",
  "Chelostoma",    "Megachilidae",  "Osmiini",
  "Coelioxys",     "Megachilidae",  "Megachilini",
  "Heriades",      "Megachilidae",  "Osmiini",
  "Hoplitis",      "Megachilidae",  "Osmiini",
  "Megachile",     "Megachilidae",  "Megachilini",
  "Osmia",         "Megachilidae",  "Osmiini",
  "Stelis",        "Megachilidae",  "Anthidiini",
  "Trachusa",      "Megachilidae",  "Anthidiini",
  # -- Melittidae --
  "Dasypoda",      "Melittidae",    "Dasypodaini",
  "Macropis",      "Melittidae",    "Macropidini",
  "Melitta",       "Melittidae",    "Melittini"
)


# Catalogue numbers -------------------------------------------------------

# catalogNumber is a NUMBER in the Sheet with a "0000000" display format: you
# type 43, the Sheet shows 0000043, and 43 is what reaches the CSV. All padding
# happens here, in one place.
#
# So never use a raw catalogNumber on a label or in an export. build_specimens()
# applies pad_id() on entry, and everything downstream sees the padded form.
ID_WIDTH <- 7

pad_id <- function(x) {
  n <- suppressWarnings(as.integer(as.character(x)))
  out <- sprintf(paste0("%0", ID_WIDTH, "d"), n)
  out[is.na(n)] <- NA_character_          # garde les NA au lieu de "NA" padde
  out
}
