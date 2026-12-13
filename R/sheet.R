# Sheet access and small utilities
# used packages: googlesheets4, readr, dplyr, stringr


# Sheet ------------------------------------------------------------------

# Two read modes, and this is what makes the repository usable by anyone:
#
#   with scripts/sheet_config.R  -> read the live Google Sheet, then rewrite
#                                   data/*.csv
#   without it, or no access     -> read the committed data/*.csv
#
# The fallback is not a convenience: without it tar_make() would fail on the
# first target for everyone but the Sheet owner.

get_sheet_url <- function(path = "scripts/sheet_config.R") {
  if (!file.exists(path)) return(NA_character_)
  e <- new.env()
  sys.source(path, envir = e)
  url <- get0("SHEET_URL", envir = e, ifnotfound = "")
  if (length(url) != 1 || is.na(url) || url == "" || grepl("PASTE_YOUR", url))
    return(NA_character_)
  url
}

# Creates scripts/sheet_config.R to fill in. Run once, by hand.
init_sheet_config <- function(url = "PASTE_YOUR_SHEET_URL_HERE") {
  if (!dir.exists("scripts")) dir.create("scripts", showWarnings = FALSE)
  writeLines(
    c("# Google Sheet URL — this file is NOT versioned (the repo is public).",
      paste0('SHEET_URL <- "', url, '"')),
    "scripts/sheet_config.R"
  )
  message("Created: scripts/sheet_config.R")
}

# Standard opening for every script in scripts/: check packages, find the
# Sheet, authenticate. Replaces the same thirty lines in each.
#
# Packages are CHECKED, never installed: renv.lock describes this library,
# and installing on the fly drifts from it. A missing one errors with the
# renv command to run.
#
# Returns the Sheet URL. Load with source("R/sheet.R"); it loads R/ itself --
# order matters, see below.
start_script <- function(packages = character(), need_sheet = TRUE,
                         source_r = TRUE) {

  absent <- packages[!vapply(packages, requireNamespace, logical(1),
                             quietly = TRUE)]
  if (length(absent))
    stop("Missing package(s): ", paste(absent, collapse = ", "), "\n",
         "  This project is under renv. To match renv.lock:\n",
         "    renv::restore()\n",
         "  For a package not in the lock yet:\n",
         "    renv::install(\"", absent[1], "\") ; renv::snapshot()",
         call. = FALSE)

  invisible(lapply(packages, library, character.only = TRUE))

  # R/ loads HERE, after the packages. tar_source() EVALUATES the top-level
  # constants in R/, and two need a package: GENUS_TAXONOMY (taxonomy.R) uses
  # tribble() from dplyr, the label grobs (labels.R) use gpar() from grid.
  # Reversed, a script dies on "could not find function tribble".
  # _targets.R carries the same two library() lines for this reason.
  if (source_r) {
    for (p in c("dplyr", "grid"))
      if (requireNamespace(p, quietly = TRUE))
        library(p, character.only = TRUE)
    targets::tar_source()
  }

  if (!need_sheet) return(invisible(NA_character_))

  url <- get_sheet_url()
  if (is.na(url))
    stop("No scripts/sheet_config.R, or no URL in it.\n",
         "  Create it once with:  init_sheet_config(\"your-sheet-url\")",
         call. = FALSE)

  # email = TRUE uses the cached token silently, so a script never stalls on
  # an authentication prompt.
  googlesheets4::gs4_auth(email = TRUE)
  url
}


# Fallback CSV for a tab: "Field" -> data/field.csv
backup_path <- function(tab) file.path("data", paste0(tolower(tab), ".csv"))

# Everything is read as TEXT: catalogNumber is a number in the Sheet but must
# stay a string here, or the leading zeros are lost when the CSV is read back.
read_tab <- function(url, tab) {

  csv <- backup_path(tab)

  read_csv_backup <- function(why) {
    if (!file.exists(csv))
      stop("No access to the Google Sheet (", why, ") and ", csv,
           " is missing. Nothing to read for tab ", tab, ".")
    message("Tab ", tab, ": reading ", csv, " (", why, ")")
    readr::read_csv(csv, col_types = readr::cols(.default = "c"),
                    show_col_types = FALSE)
  }

  if (is.na(url)) return(read_csv_backup("no scripts/sheet_config.R"))

  # email = TRUE uses the cached token silently, so tar_make() never stalls
  # on an authentication prompt.
  ok <- try(googlesheets4::gs4_auth(email = TRUE), silent = TRUE)
  if (inherits(ok, "try-error")) return(read_csv_backup("Google authentication failed"))

  out <- try(googlesheets4::read_sheet(url, sheet = tab, col_types = "c"),
             silent = TRUE)
  if (inherits(out, "try-error")) return(read_csv_backup("could not read the Sheet"))

  out
}

# Spreadsheet column letter for a 1-based index, past Z as well (AA, AB...)
col_letter <- function(i) {
  out <- ""
  while (i > 0) {
    r   <- (i - 1) %% 26
    out <- paste0(LETTERS[r + 1], out)
    i   <- (i - 1) %/% 26
  }
  out
}

# gid of a tab, needed to point a gviz query at the right sheet.
# Looked up rather than hard-coded: a gid pasted from a browser URL goes stale
# the day a tab is recreated.
sheet_gid <- function(url, tab) {
  meta <- googlesheets4::gs4_get(url)
  i <- match(tab, meta$sheets$name)
  if (is.na(i)) stop("No tab called ", tab, " in this Sheet.")
  meta$sheets$id[i]
}

# Config: two columns, field / value -> named list
as_config <- function(config_raw) {
  stats::setNames(as.list(config_raw$value), config_raw$field)
}

# CSV backup, versioned in Git. Returns the path (format = "file").
write_backup <- function(x, path) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(x, path, na = "")
  path
}


# ── Null coalescing operator ──────────────────────────────────────────────────
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a) && a != "") a else b


# People -----------------------------------------------------------------

# ── Short initials for label ──────────────────────────────────────────────────
# "Anna Svensson"        -> "A.S."
# "Anna Svensson | Lars Berg" -> "A.S./L.B."
make_initials <- function(name) {
  if (is.na(name) || trimws(name) == "") return("")
  collectors <- str_trim(str_split(name, "\\|")[[1]])
  inits <- sapply(collectors, function(n) {
    parts <- str_split(trimws(n), "\\s+")[[1]]
    paste0(paste(substr(parts, 1, 1), collapse = "."), ".")
  })
  paste(inits, collapse = "/")
}

# ── Resolve full name -> ORCID from contributors dataframe ───────────────────
# Used at GBIF export only — not needed for labels
resolve_orcid <- function(full_name, contrib_df) {
  if (is.na(full_name) || trimws(full_name) == "") return(NA_character_)
  parts  <- str_trim(str_split(full_name, "\\|")[[1]])
  orcids <- sapply(parts, function(nm) {
    m <- contrib_df[trimws(contrib_df$full_name) == trimws(nm), ]
    if (nrow(m) > 0 && !is.na(m$orcid[1]) && m$orcid[1] != "") m$orcid[1]
    else NA_character_
  })
  result <- paste(na.omit(orcids), collapse = " | ")
  if (result == "") NA_character_ else result
}
