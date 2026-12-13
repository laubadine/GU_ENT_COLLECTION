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
  "Denmark" = "DK",
  "France"  = "FR"
)

# Province / state full name -> short code.
# Sweden: the Riksmuseum landskap codes recommended by SEF.
# Germany: the ISO 3166-2:DE codes (SEF says to use ISO codes where they exist),
#          given without the "DE-" prefix because the country code is printed
#          just before it, so the label reads "DE BY Muenchen".
# France:  the ISO 3166-2:FR codes of the 13 metropolitan regions in force
#          since 2016. Used to VALIDATE stateProvince, not printed: French
#          labels carry the departement number instead (FR_DEPARTEMENT below). A pre-2016
#          region such as "Rhone-Alpes" is not listed, so check_province()
#          flags it. The departement goes in county.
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
  # ── France (ISO 3166-2:FR, metropolitan regions since 2016) ──
  "Auvergne-Rh\u00f4ne-Alpes"       = "ARA", "Auvergne-Rhone-Alpes"       = "ARA",
  "Bourgogne-Franche-Comt\u00e9"    = "BFC", "Bourgogne-Franche-Comte"    = "BFC",
  "Bretagne"                    = "BRE",
  "Centre-Val de Loire"         = "CVL",
  "Corse"                       = "20R",
  "Grand Est"                   = "GES",
  "Hauts-de-France"             = "HDF",
  "\u00cele-de-France"              = "IDF", "Ile-de-France"              = "IDF",
  "Normandie"                   = "NOR",
  "Nouvelle-Aquitaine"          = "NAQ",
  "Occitanie"                   = "OCC",
  "Pays de la Loire"            = "PDL", "Pays-de-la-Loire"           = "PDL",
  "Provence-Alpes-C\u00f4te d'Azur" = "PAC", "Provence-Alpes-Cote d'Azur" = "PAC",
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

# Departement -> number, for French labels. The French rule (Mouret et al.,
# Osmia vol. 1, p. 12) puts country, departement and commune on the locality
# line; the number is the short form ("FR 26 Upie"). Source: ISO 3166-2:FR,
# whose department codes are these numbers -- except Paris, coded 75C there,
# given here as 75, the number in everyday use. Unaccented spellings map too.
FR_DEPARTEMENT <- c(
  "Ain" = "01",
  "Aisne" = "02",
  "Allier" = "03",
  "Alpes-de-Haute-Provence" = "04",
  "Hautes-Alpes" = "05",
  "Alpes-Maritimes" = "06",
  "Ard\u00e8che" = "07", "Ardeche" = "07",
  "Ardennes" = "08",
  "Ari\u00e8ge" = "09", "Ariege" = "09",
  "Aube" = "10",
  "Aude" = "11",
  "Aveyron" = "12",
  "Bouches-du-Rh\u00f4ne" = "13", "Bouches-du-Rhone" = "13",
  "Calvados" = "14",
  "Cantal" = "15",
  "Charente" = "16",
  "Charente-Maritime" = "17",
  "Cher" = "18",
  "Corr\u00e8ze" = "19", "Correze" = "19",
  "Corse-du-Sud" = "2A",
  "Haute-Corse" = "2B",
  "C\u00f4te-d'Or" = "21", "Cote-d'Or" = "21",
  "C\u00f4tes-d'Armor" = "22", "Cotes-d'Armor" = "22",
  "Creuse" = "23",
  "Dordogne" = "24",
  "Doubs" = "25",
  "Dr\u00f4me" = "26", "Drome" = "26",
  "Eure" = "27",
  "Eure-et-Loir" = "28",
  "Finist\u00e8re" = "29", "Finistere" = "29",
  "Gard" = "30",
  "Haute-Garonne" = "31",
  "Gers" = "32",
  "Gironde" = "33",
  "H\u00e9rault" = "34", "Herault" = "34",
  "Ille-et-Vilaine" = "35",
  "Indre" = "36",
  "Indre-et-Loire" = "37",
  "Is\u00e8re" = "38", "Isere" = "38",
  "Jura" = "39",
  "Landes" = "40",
  "Loir-et-Cher" = "41",
  "Loire" = "42",
  "Haute-Loire" = "43",
  "Loire-Atlantique" = "44",
  "Loiret" = "45",
  "Lot" = "46",
  "Lot-et-Garonne" = "47",
  "Loz\u00e8re" = "48", "Lozere" = "48",
  "Maine-et-Loire" = "49",
  "Manche" = "50",
  "Marne" = "51",
  "Haute-Marne" = "52",
  "Mayenne" = "53",
  "Meurthe-et-Moselle" = "54",
  "Meuse" = "55",
  "Morbihan" = "56",
  "Moselle" = "57",
  "Ni\u00e8vre" = "58", "Nievre" = "58",
  "Nord" = "59",
  "Oise" = "60",
  "Orne" = "61",
  "Pas-de-Calais" = "62",
  "Puy-de-D\u00f4me" = "63", "Puy-de-Dome" = "63",
  "Pyr\u00e9n\u00e9es-Atlantiques" = "64", "Pyrenees-Atlantiques" = "64",
  "Hautes-Pyr\u00e9n\u00e9es" = "65", "Hautes-Pyrenees" = "65",
  "Pyr\u00e9n\u00e9es-Orientales" = "66", "Pyrenees-Orientales" = "66",
  "Bas-Rhin" = "67",
  "Haut-Rhin" = "68",
  "Rh\u00f4ne" = "69", "Rhone" = "69",
  "Haute-Sa\u00f4ne" = "70", "Haute-Saone" = "70",
  "Sa\u00f4ne-et-Loire" = "71", "Saone-et-Loire" = "71",
  "Sarthe" = "72",
  "Savoie" = "73",
  "Haute-Savoie" = "74",
  "Paris" = "75",
  "Seine-Maritime" = "76",
  "Seine-et-Marne" = "77",
  "Yvelines" = "78",
  "Deux-S\u00e8vres" = "79", "Deux-Sevres" = "79",
  "Somme" = "80",
  "Tarn" = "81",
  "Tarn-et-Garonne" = "82",
  "Var" = "83",
  "Vaucluse" = "84",
  "Vend\u00e9e" = "85", "Vendee" = "85",
  "Vienne" = "86",
  "Haute-Vienne" = "87",
  "Vosges" = "88",
  "Yonne" = "89",
  "Territoire de Belfort" = "90",
  "Essonne" = "91",
  "Hauts-de-Seine" = "92",
  "Seine-Saint-Denis" = "93",
  "Val-de-Marne" = "94",
  "Val-d'Oise" = "95",
  "Guadeloupe" = "971",
  "Martinique" = "972",
  "Guyane" = "973",
  "La R\u00e9union" = "974", "La Reunion" = "974",
  "Mayotte" = "976"
)
