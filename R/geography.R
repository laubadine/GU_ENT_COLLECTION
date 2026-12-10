# Geography: SEF label codes, landskap
# used packages: stringr


# ── SEF label conventions (Swedish Entomological Society) ─────────────────────
# On the physical label, SEF recommends short codes:
#   country  -> ISO code (SE for Sweden, DE for Germany...)
#   province -> Riksmuseum two-letter codes (Vg, Bo, Ha...)
# The Google Sheet keeps the full names (Sweden, Vastergotland) for GBIF;
# these lookups convert to short codes only for printing.
#
# IMPORTANT — landskap, NOT lan. SEF and Artportalen both record the historical
# province (landskap), not the modern county (lan). The two are not
# interchangeable: "Vastra Gotaland" is a lan covering THREE landskap
# (Vastergotland, Bohuslan, Dalsland), so it cannot be mapped to one code.
# stateProvince in the Sheet must therefore hold the landskap.
# Set USE_SEF_CODES <- FALSE to print full names instead.

# Country full name -> ISO 3166-1 alpha-2 code
SEF_COUNTRY <- c(
  "Sweden"  = "SE",
  "Finland" = "FI",
  "Germany" = "DE",
  "Norway"  = "NO",
  "Denmark" = "DK"
)

# Province / state full name -> short code.
# Sweden: the Riksmuseum landskap codes recommended by SEF.
# Germany: the ISO 3166-2:DE codes (SEF says to use ISO codes where they exist),
#          given without the "DE-" prefix because the country code is printed
#          just before it, so the label reads "DE BY Muenchen".
SEF_PROVINCE <- c(
  # ── Germany (ISO 3166-2:DE) ──
  "Baden-Wurttemberg"      = "BW", "Baden-Württemberg"      = "BW",
  "Bayern"                 = "BY", "Bavaria"                = "BY",
  "Berlin"                 = "BE",
  "Brandenburg"            = "BB",
  "Bremen"                 = "HB",
  "Hamburg"                = "HH",
  "Hessen"                 = "HE", "Hesse"                  = "HE",
  "Mecklenburg-Vorpommern" = "MV",
  "Niedersachsen"          = "NI", "Lower Saxony"           = "NI",
  "Nordrhein-Westfalen"    = "NW", "North Rhine-Westphalia" = "NW",
  "Rheinland-Pfalz"        = "RP", "Rhineland-Palatinate"   = "RP",
  "Saarland"               = "SL",
  "Sachsen"                = "SN", "Saxony"                 = "SN",
  "Sachsen-Anhalt"         = "ST", "Saxony-Anhalt"          = "ST",
  "Schleswig-Holstein"     = "SH",
  "Thuringen"              = "TH", "Thüringen"              = "TH",
  "Thuringia"              = "TH",
  # ── Sweden (Riksmuseum landskap codes, as recommended by SEF) ──
  # SEF lists these explicitly: Sk Bl Ha Sm Öl Go Ög Vg Bo Ds.
  # The rest follow the same two-letter pattern — worth checking against
  # Dyntaxa or the Riksmuseum list before publishing.
  # Keys are matched without accents, so "Skåne" in the Sheet finds "Skane".
  "Skane"            = "Sk",
  "Blekinge"         = "Bl",
  "Halland"          = "Ha",
  "Smaland"          = "Sm",
  "Oland"            = "\u00d6l",
  "Gotland"          = "Go",
  "Ostergotland"     = "\u00d6g",
  "Vastergotland"    = "Vg",
  "Bohuslan"         = "Bo",
  "Dalsland"         = "Ds",
  "Narke"            = "Na",
  "Sodermanland"     = "So",
  "Uppland"          = "Up",
  "Vastmanland"      = "Vs",
  "Varmland"         = "Vr",
  "Dalarna"          = "Dr",
  "Gastrikland"      = "Ga",
  "Halsingland"      = "Hs",
  "Medelpad"         = "Me",
  "Harjedalen"       = "Hr",
  "Jamtland"         = "Ja",
  "Angermanland"     = "\u00c5n",
  "Vasterbotten"     = "Vb",
  "Norrbotten"       = "Nb",
  "Asele Lappmark"   = "\u00c5s",
  "Lycksele Lappmark"= "Ly",
  "Pite Lappmark"    = "Pi",
  "Lule Lappmark"    = "Lu",
  "Torne Lappmark"   = "To"
)

# Convert a value using a lookup; returns the code if found, else the original.
# Accent-insensitive matching so "Vastra Gotaland" or "Västra Götaland" both work.
sef_code <- function(value, lookup) {
  if (is.na(value) || trimws(value) == "") return(value)
  v <- trimws(value)
  # strip accents for matching
  v_ascii <- iconv(v, to = "ASCII//TRANSLIT")
  names_ascii <- iconv(names(lookup), to = "ASCII//TRANSLIT")
  hit <- which(tolower(names_ascii) == tolower(v_ascii))
  if (length(hit) > 0) unname(lookup[hit[1]]) else value
}

# TRUE when the value was found in the table, rather than returned unchanged.
# Used to spot what is neither a landskap nor a Bundesland.
sef_known <- function(value, lookup) {
  if (is.na(value) || trimws(value) == "") return(TRUE)   # empty is not an error
  v <- iconv(trimws(value), to = "ASCII//TRANSLIT")
  n <- iconv(names(lookup), to = "ASCII//TRANSLIT")
  any(tolower(n) == tolower(v))
}

# Swedish lan spanning several landskap: no single code can be derived.
# Used only to give a useful message when one of them shows up.
LAN_SPANNING <- list(
  "Vastra Gotaland" = "Vastergotland / Bohuslan / Dalsland",
  "Kalmar"          = "Smaland / Oland",
  "Vasternorrland"  = "Angermanland / Medelpad",
  "Gavleborg"       = "Gastrikland / Halsingland",
  "Stockholm"       = "Uppland / Sodermanland",
  "Orebro"          = "Narke / Vastmanland / Vastergotland"
)
