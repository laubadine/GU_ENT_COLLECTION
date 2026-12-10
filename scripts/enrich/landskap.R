# ============================================================
#  Enrich: derive the Swedish landskap from the coordinates
#
#  SEF and Artportalen record the LANDSKAP (historical province), not the LAN
#  (modern county). One cannot be derived from the other: "Vastra Gotaland" is
#  a lan spanning three landskap, and Goteborg itself straddles a boundary —
#  the Gota alv divides Vastergotland from Bohuslan.
#
#  Landskap borders are geographic, so the only exact answer is a
#  point-in-polygon test on the specimen's coordinates. That is what this does.
#
#  Borders: swemapdata::landskap, from Lantmateriet (CC0), reworked by
#  github.com/perliedman/svenska-landskap
#
#  Sweden only. German records keep their Bundesland untouched.
#
#  Usage:  PREVIEW <- TRUE, read the table, then PREVIEW <- FALSE and rerun.
# ============================================================

library(targets)
tar_source()          # loads R/

need <- c("googlesheets4", "sf", "dplyr", "remotes")
miss <- need[!need %in% rownames(installed.packages())]
if (length(miss) > 0) install.packages(miss)
invisible(lapply(setdiff(need, "remotes"), library, character.only = TRUE))

sheet_url <- get_sheet_url()
if (is.na(sheet_url))
  stop("This script writes to the Google Sheet. ",
       "Run init_sheet_config(\"your-url\") first.")
gs4_auth(email = TRUE)

# ── Configuration ─────────────────────────────────────────────────────────────
PREVIEW <- TRUE     # TRUE = show what would change; FALSE = write it

# A coastal site can fall a few metres outside the polygon because of the
# resolution of the coastline. The nearest landskap is then accepted, but only
# under this distance, and it is reported.
MAX_SNAP_M <- 500

# ── Paquets ───────────────────────────────────────────────────────────────────
need <- c("sf", "googlesheets4", "dplyr", "remotes")

# swemapdata n'est pas sur le CRAN
if (!requireNamespace("swemapdata", quietly = TRUE)) {
  message("Installation de swemapdata (limites des landskap)...")
  remotes::install_github("borstell/swemapdata")
}

landskap <- swemapdata::landskap
message(sprintf("Limites chargees : %d landskap, CRS %s",
                nrow(landskap), sf::st_crs(landskap)$input))

# ── Lire le Sheet ─────────────────────────────────────────────────────────────

field <- read_sheet(sheet_url, sheet = "Field", col_types = "c")

# Position of the stateProvince column, to write it back later
col_i <- match("stateProvince", names(field))
if (is.na(col_i)) stop("No stateProvince column in the Field tab.")
col_at <- col_letter(col_i)         # from R/sheet.R, handles AA, AB...
message(sprintf("stateProvince = column %s", col_at))

# ── Selectionner les lignes traitables ────────────────────────────────────────
# On ne touche QUE la Suede : les limites chargees sont suedoises.
# Les specimens allemands gardent leur Bundesland tel quel.
lat <- suppressWarnings(as.numeric(field$decimalLatitude))
lon <- suppressWarnings(as.numeric(field$decimalLongitude))

ok <- !is.na(lat) & !is.na(lon) &
      !is.na(field$country) & trimws(field$country) == "Sweden"

message(sprintf("\n%d Swedish row(s) with coordinates, out of %d",
                sum(ok), nrow(field)))

if (sum(ok) == 0) {
  message("Rien a faire. Verifie que country = 'Sweden' et que les ",
          "coordonnees sont remplies.")
} else {

  # ── Point dans polygone ─────────────────────────────────────────────────────
  pts <- sf::st_as_sf(
    data.frame(row_idx = which(ok), lon = lon[ok], lat = lat[ok]),
    coords = c("lon", "lat"), crs = 4326
  ) |>
    sf::st_transform(sf::st_crs(landskap))   # jamais supposer le CRS, le lire

  hit  <- sf::st_within(pts, landskap, sparse = TRUE)
  derived <- rep(NA_character_, nrow(pts))
  snapped <- rep(NA_real_,      nrow(pts))

  for (i in seq_len(nrow(pts))) {
    h <- hit[[i]]
    if (length(h) >= 1) {
      derived[i] <- landskap$name[h[1]]
    } else {
      # hors de tout polygone : on prend le plus proche s'il est assez pres
      nr <- sf::st_nearest_feature(pts[i, ], landskap)
      d  <- as.numeric(sf::st_distance(pts[i, ], landskap[nr, ]))
      snapped[i] <- d
      if (d <= MAX_SNAP_M) derived[i] <- landskap$name[nr]
    }
  }

  # ── Tableau de controle ─────────────────────────────────────────────────────
  cmp <- data.frame(
    id       = field$catalogNumber[ok],
    actuel   = ifelse(is.na(field$stateProvince[ok]), "",
                      field$stateProvince[ok]),
    derive   = ifelse(is.na(derived), "— AUCUN —", derived),
    # "" si le landskap n'a pas de code SEF (cas de Lappland, que la SEF
    # subdivise en cinq lappmarks) — sef_known() distingue "trouve dans la
    # table" de "renvoye tel quel faute de mieux".
    code     = vapply(derived, function(x) {
                 if (is.na(x)) return("")
                 if (!sef_known(x, SEF_PROVINCE)) return("")
                 sef_code(x, SEF_PROVINCE)
               }, character(1), USE.NAMES = FALSE),
    snap_m   = ifelse(is.na(snapped), "", sprintf("%.0f m", snapped)),
    stringsAsFactors = FALSE
  )
  cmp$change <- ifelse(trimws(cmp$actuel) == trimws(cmp$derive), "", "  <-- CHANGE")

  message("\n--- Landskap derive des coordonnees ---")
  print(cmp, row.names = FALSE)

  # Avertissements qui demandent une decision humaine
  if (any(cmp$code == "" & cmp$derive != "— AUCUN —")) {
    bad <- unique(cmp$derive[cmp$code == "" & cmp$derive != "— AUCUN —"])
    message("\nSans code SEF : ", paste(bad, collapse = ", "))
    if ("Lappland" %in% bad)
      message("  Lappland n'a pas de code SEF unique : la SEF subdivise en ",
              "cinq lappmarks (As, Ly, Pi, Lu, To). A choisir a la main.")
  }
  if (any(!is.na(snapped) & snapped > MAX_SNAP_M))
    message(sprintf("\n%d point(s) a plus de %d m de tout landskap — ",
                    sum(!is.na(snapped) & snapped > MAX_SNAP_M), MAX_SNAP_M),
            "coordonnees probablement fausses, a verifier.")
  if (any(!is.na(snapped) & snapped <= MAX_SNAP_M))
    message(sprintf("\n%d point(s) hors polygone mais rattache(s) au plus ",
                    sum(!is.na(snapped) & snapped <= MAX_SNAP_M)),
            "nearest landskap (coastal site, expected).")

  # ── Ecriture ────────────────────────────────────────────────────────────────
  if (PREVIEW) {
    message("\nPREVIEW = TRUE: nothing was written.")
    message("Read the table, then set PREVIEW <- FALSE and rerun.")
  } else {
    # On n'ecrase que les lignes ou un landskap a bien ete trouve.
    new_col <- field$stateProvince
    found   <- which(ok)[!is.na(derived)]
    new_col[found] <- derived[!is.na(derived)]

    range_write(
      sheet_url, sheet = "Field",
      data  = data.frame(stateProvince = new_col),
      range = paste0(col_at, "1"),
      col_names = TRUE, reformat = FALSE
    )
    message(sprintf("\nWrote: %d row(s) updated in stateProvince.",
                    length(found)))
    message("Relance 02_sync_backup.R pour rafraichir data/field.csv.")
  }
}
