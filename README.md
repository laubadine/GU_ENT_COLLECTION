# GU Entomological Collection

**Teaching and research insect collection — University of Gothenburg & Västsvenska Entomologklubben (VEK)**

Darwin Core compliant, built for publication to GBIF. Specimen data is entered
collaboratively in a Google Sheet, versioned here as CSV, and turned into
print-ready pinning labels by a reproducible `targets` pipeline.

![R](https://img.shields.io/badge/built%20with-R-276DC3?logo=r&logoColor=white)
![targets](https://img.shields.io/badge/pipeline-targets-1f6f8b)
![renv](https://img.shields.io/badge/env-renv-4c8c4a)
![Darwin Core](https://img.shields.io/badge/standard-Darwin%20Core-2E7D32)
![Licence CC BY 4.0](https://img.shields.io/badge/data-CC%20BY%204.0-F5A623)

---

## The collection

| | |
|---|---|
| **Institution** | University of Gothenburg — `institutionCode` = `GU` |
| **Collection** | Entomology — `collectionCode` = `ENT` |
| **Catalogue number** | seven digits, `0000001` upward |
| **Scope** | insects; the bee fauna (Apiformes) is the part currently worked on |
| **Data standard** | [Darwin Core](https://dwc.tdwg.org/terms/) + [Big-Bee wild-bee-data-standard](https://github.com/Big-Bee-Network/wild-bee-data-standard) |
| **Label standard** | [SEF — Sveriges Entomologiska Förening](https://www.sef.nu/smakryp-som-hobby/samla-insekter/etikettering/) |

The Darwin Core triplet is stored as three separate columns and only
reassembled into `GU ENT 0000001` for the human-readable label.
`occurrenceID` is derived from that triplet (`urn:catalog:GU:ENT:0000043`), so
it is identical on every export — GBIF uses it to match records between versions
of a dataset, and a changing identifier deletes the old record and its URL.

---

## What you actually need, depending on why you are here

| You want to | What you need | How long |
|---|---|---|
| **read the data** | nothing — open `data/field.csv` and `data/lab.csv` in Excel | seconds |
| **run the pipeline** | R, then `renv::restore()` and `tar_make()` | 10–20 min the first time, seconds after |
| **print labels** | the above, plus a laser printer | — |
| **reuse it for another collection** | the above, plus the section at the end | an afternoon |

Most people only ever need the first row. The CSVs are plain text, committed at
every session, and readable without installing anything.

`renv::restore()` is the slow step: it reinstalls the exact package versions
from `renv.lock`, which is what makes a result from today reproducible in five
years. That cost is paid once per machine.

---

## Running it

```r
renv::restore()   # exact package versions from renv.lock
targets::tar_make()
```

That is the whole thing. It reads the data, runs every quality check, writes
the CSV backup and produces the Darwin Core export.

```r
tar_read(data_check)       # duplicates, dates, coordinates
tar_read(province_check)   # stateProvince values that are not landskap
tar_read(taxon_check)      # unknown genera, missing order/family
tar_read(specimens)        # the joined table
tar_visnetwork()           # the pipeline graph
```

### Two ways the data is read

| You have | What happens |
|---|---|
| `scripts/sheet_config.R` with the Sheet URL, and access | reads the live Google Sheet, then rewrites `data/*.csv` |
| neither | reads the committed `data/*.csv` |

So **anyone can clone this repository and run the full pipeline** without a
Google account — on the state of the Sheet at the last commit. `sheet_config.R`
is not versioned (this repository is public); `init_sheet_config("your-url")`
creates it.

This is also why committing matters: `data/*.csv` is the only record of what
the Sheet contained. Commit at the end of any session where data changed.

```bash
git add -A && git commit -m "what changed" && git push
```

---

## Layout

```
GU_ENT_COLLECTION/
├── _targets.R        the pipeline, declared
├── renv.lock         locked package versions
├── R/                functions, loaded by tar_source()
│   ├── sheet.R       Sheet access, CSV fallback, contributors
│   ├── taxonomy.R    genus → family/tribe, catalogue numbers
│   ├── geography.R   SEF country and landskap codes
│   ├── specimens.R   joins Field + Lab + taxonomy
│   ├── checks.R      data quality checks
│   ├── labels.R      label drawing and PDF
│   ├── drawer.R      drawer / box cards, with a QR big enough to scan
│   └── gbif.R        Darwin Core export
├── scripts/
│   ├── print_labels.R   printing — run often, deliberately outside the pipeline
│   ├── make_drawer_qr.R one card for the collection, or one per storage box
│   ├── enrich/          occasional, each fills a gap in the Sheet
│   │   ├── coordinates.R  geocodes localities via OpenStreetMap
│   │   ├── landskap.R     derives the landskap from the coordinates
│   │   └── authorship.R   fills scientificNameAuthorship from GBIF
│   └── setup/           one-off, run once and forget
│       ├── create_sheet.R   builds a new Google Sheet from scratch
│       └── add_columns.R    adds columns to an existing Sheet (migration)
├── data/             CSV backup of the Sheet        (versioned)
├── export/           Darwin Core CSV, box inventory, print log (versioned)
└── output/           label PDFs                      (not versioned)
```

### Three kinds of script, and why none of them is a target

| | Runs | Why it is not in the pipeline |
|---|---|---|
| `scripts/print_labels.R` | often | see below |
| `scripts/setup/create_sheet.R` | once per collection | it *creates* the data source the pipeline reads; it cannot be a step inside it |
| `scripts/setup/add_columns.R` | once per schema change | a migration is history, not a step that should rerun forever |

A `targets` pipeline should describe what is true every time it runs. A one-off
migration put in a pipeline becomes a step everyone reruns for years, long after
the thing it migrated has been forgotten.

### Why printing is not a target

`targets` is a cache: its job is to *not* redo what has not changed. But you
reprint because a sheet fed through the printer crooked, not because the data
moved. A target that refused to regenerate the PDF would work against you.
`targets` owns the data; `scripts/print_labels.R` owns the physical act, and
appends to `export/print_log.csv` so there is a record of what was printed when.

---

## Labels

Three labels per specimen, printed as one strip and cut apart:

```
┌────────────────┬────────────────┬───────────────┐
│    LOCALITY    │ DETERMINATION  │   ID + QR     │
│    16 × 9 mm   │    16 × 9 mm   │   15 × 9 mm   │
└────────────────┴────────────────┴───────────────┘
```

On the pin, top to bottom: **locality** (irreplaceable — the collection event),
**determination** (replaceable on redetermination), **ID** (database reference).

Print at **100 % / actual size**, never "fit to page". Laser at 1200 dpi,
archival acid-free paper 100–120 g. All type Arial, pure black — grey at 3 pt
is halftone-screened and turns to mush.

Settings sit at the top of `R/labels.R`: `FONT_SCALE`, `PIN_MARK`,
`USE_SEF_CODES`, `QR_CONTENT`, and the millimetre dimensions.

> **`QR_CONTENT` must stay `"id"`.** Encoding the full spreadsheet URL gives a
> 41 × 41 module matrix; at 6.2 mm that is 0.15 mm per module, below what a
> phone camera resolves. It looks sharp to the eye and will not scan.

---

## Drawer cards

The specimen label cannot carry a working link: at 6.2 mm a URL gives modules of
about 0.15 mm, below what a phone camera resolves. A card on the drawer can be
40 mm, where any URL scans comfortably.

```r
source("scripts/make_drawer_qr.R")   # MODE <- "one" or "boxes"
```

`"boxes"` reads the distinct values of `storageLocation` and makes one card per
box, each QR filtered to that box alone.

The card carries the box name, the QR and a count — and no list of numbers.
That is deliberate: the QR's whole virtue is being **dynamic**, showing current
contents at every scan, while a printed list is a snapshot that is wrong the
moment a specimen moves box. The list lives in `export/box_inventory.csv`,
regenerated by the pipeline and dated by its commit, so the card never goes
stale and never needs reprinting when the contents change.

The split is deliberate. The specimen carries the permanent identifier, which
depends on nothing. The drawer carries the access route, which will change — to
a database, to GBIF, to a new account — and is reprinted in seconds when it
does. Each card also prints the box name and its catalogue numbers as compact
ranges, so when the QR eventually stops working the card still says what is in
the box.

---

## Filling gaps

Three scripts under `scripts/enrich/` write back to the Sheet. All three open in
preview: `PREVIEW <- TRUE` prints what would change and writes nothing. Read the
table, then set it to `FALSE` and rerun.

| Script | Fills | From |
|---|---|---|
| `coordinates.R` | `decimalLatitude` / `Longitude` | the locality text, via OpenStreetMap |
| `landskap.R` | `stateProvince` | a point-in-polygon test on the coordinates |
| `authorship.R` | `scientificNameAuthorship` | the GBIF taxonomic backbone |

`coordinates.R` never touches `coordinateUncertaintyInMeters`. A geocoded point
and a GPS reading taken at the net are not the same measurement, and only the
collector knows how wide the first one really is.

Run them in that order when a batch is fresh: coordinates first, then landskap,
which needs them.

---

## Geography: landskap, not län

**Rule: `stateProvince` = landskap (historical province), `county` = län
(modern county).** Source: the Swedish Species Observation System data model
(`biodiversitydata-se/SOS`, `Docs/Observation.md`), which maps province to
`dwc:stateProvince` and county to `dwc:county` — the mapping behind
Artportalen, Sweden's largest GBIF dataset.

Neither interchangeable nor convertible: *Västra Götaland* (län) spans
**three** landskap — Västergötland, Bohuslän, Dalsland. Only the coordinates
give either one. `LAN_SPANNING` in `R/geography.R` lists such län, to
*reject* one typed into `stateProvince` — not to translate it.

> **Göteborg.** Boundary runs through the city: the Göta älv divides
> Västergötland from Bohuslän — Hisingen is Bohuslän, the centre and
> Slottsskogen Västergötland. Per site, not per city.

> **On the label: landskap code only.** The län is data, not label — two
> non-nesting geographies would state the same place twice.

`check_province` fails the pipeline check if `stateProvince` is not a
recognised landskap or Bundesland, and `print_labels.R` refuses to print.
A wrong label pinned under a specimen is expensive to undo.

On the label, SEF's short forms are used: ISO 3166-1 for the country (`SE`,
`DE`) and the Riksmuseum two-letter landskap codes (`Sk Bl Ha Sm Öl Go Ög Vg Bo
Ds Nä Sö Up Vs Vr Dr Gä Hs Me Hr Jä Ån Vb Nb Ås Ly Pi Lu To`). There is no ISO
standard for Swedish landskap. German states use ISO 3166-2:DE without the
`DE-` prefix, so a label reads `DE ST Helmsdorf`.

---

## Conventions

- **Dates** ISO 8601 (`2026-06-15`), never a locale-dependent format.
- **Coordinates** decimal degrees, WGS 84, five decimals on the label.
  `coordinateUncertaintyInMeters` is never overwritten by a geocoder.
- **`catalogNumber`** is a *number* in the Sheet with a `0000000` display
  format — you type `43`. R pads it to seven digits via `pad_id()`, applied at
  the top of `build_specimens()` so labels and the GBIF export always agree.
- **Collector and determiner** are full names in the Sheet; R reduces them to
  initials (`A.S.`) for the label and resolves ORCID iDs from `Contributors`.
- **Higher taxonomy**: `kingdom`, `phylum`, `class` are constants in the Config
  tab. `order` and `family` are columns, needed as soon as a non-bee specimen
  arrives. `taxonRank` records how far a determination went — many student
  determinations stop at genus, and `scientificName = "Lasioglossum"` is
  ambiguous without it. `subfamily` and `tribe` stay derived from the genus.

---

## Reusing this for another collection

Built to be forked: no collection name is hard-coded. Institution, codes,
geography defaults and Sheet structure all come from settings.

**1. Copy, without the history.**

```bash
git clone --depth 1 https://github.com/laubadine/GU_ENT_COLLECTION.git new-collection
cd new-collection
rm -rf .git data export output
git init && git branch -M main
```

**2. Make the Sheet.** Edit the `PROJECT SETTINGS` block at the top of
`scripts/setup/create_sheet.R` — every setting documents itself there — and
run it once. It builds the eight tabs (Field, Lab, Sites, Datasets,
Contributors, Config, MetaData, Lists) with their dropdowns, date guards and
column descriptions, and saves the Sheet URL itself.

**3. Adjust what is specific to bees.** Two files:

| File | What to change |
|---|---|
| `R/taxonomy.R` | `GENUS_TAXONOMY` maps genus to family and tribe, currently the 34 Swedish bee genera. A genus missing from it leaves `family` to fill by hand; nothing breaks. |
| `R/geography.R` | `SEF_COUNTRY` and `SEF_PROVINCE` hold the label codes. Outside Sweden and Germany, set `USE_SEF_CODES <- FALSE` in `R/labels.R` to print full names. |

**4. Run.**

```r
renv::restore()
targets::tar_make()
```

### What will need thought, not just editing

- **The catalogue number width.** `ID_WIDTH` in `R/taxonomy.R` is 7. Pick it
  from the collection you expect to end up with, not the one you have — it is
  painful to change once labels are pinned.
- **The institution code.** Check whether the institution already has a
  registered code in [GRSciColl](https://www.gbif.org/grscicoll) before
  inventing one. GBIF uses it to link records to the institution.
- **`check_province()`** only knows Swedish landskap and German Bundesländer.
  For another country it will flag every row. Either extend `SEF_PROVINCE` or
  widen the `country %in%` test in `R/checks.R`.
- **Label dimensions.** The 16 × 9 mm and 15 × 9 mm in `R/labels.R` suit bees
  on standard pins. A collection of beetles or micro-Lepidoptera may want
  different sizes, and the layout recomputes from those constants.

---

## Known data issues

Findings kept on record rather than silently corrected. **In every case the
value as received is what sits in the data.** A correction is only applied once
the source confirms it, because a plausible reconstruction that turns out wrong
is worse than a flagged anomaly.

### Aseleben oilseed rape, station 1 — unresolved

Its longitude places it 675 and 719 m from the other two stations of the same
field. Every other triplet in the study sits within 28–269 m, and the median
spacing is 74 m, so this is 2.7× the next largest.

Three things were ruled out:

| Explanation | Verdict |
|---|---|
| Difference in recorded precision | No. The gap is in the **second** decimal; dropping from 6 to 3 decimals moves a point by at most 69 m, never 720 m. |
| A deliberately wider placement in a large field | No. Across the 24 fields, field size and station spacing correlate at r = +0.10 — the protocol was followed regardless of size, with 258 ha fields holding stations 52 m apart. |
| A reading error in the latitude | No. The three latitudes agree within 38 m. |

Changing one digit of that longitude — `1165673` to `1164673` — brings all three
stations within 70 m, in line with every other site. **That reconstruction is
not applied.** It rests on a single keystroke being wrong, which is plausible
but unproven.

Until the field notes, the original GPS file or the paper settles it, the value
stands as recorded and the doubt is carried where it belongs: the site-level
fallback `Aseleben Raps` has `coordinateUncertaintyInMeters = 495`, against 30
for a known station. Plotting the three points on satellite imagery would
resolve it in a minute — whether station 1 is in the same field or the next one.

### Two coordinates in the Word table are wrong

`Table_Laure.docx` gives one centroid per site; the pan-trap spreadsheet gives
the three real stations. Where they disagree, **the spreadsheet is right**.

Its "Oilseed rape" column has slipped by one row: Naumburg carries Höhnstedt's
coordinates (identical to the tenth of a second, for fields 37 km apart) and
Querfurt carries Naumburg's. The other 22 pairs agree within 6–443 m, the normal
offset between a centroid and a mean of three stations.

The Word table is therefore not used for coordinates at all, not even as a
fallback — site-level fallbacks are computed from the spreadsheet instead. What
it does contribute is the landscape and weather context: `pctOilseedRape1km`,
`fieldSizeHa`, `middayTempC`, `windSpeedMs`.

### Precision varies by crop, and means less than it looks

All 36 apple rows carry 6 decimals, all 36 oilseed rape rows 5 — two recording
conventions, probably two devices or two people. Two rape rows lost a trailing
zero in Excel. One longitude, `11647000`, is really 11.647 padded out: three
decimals, so about ±35 m, next to a latitude given to six.

None of this changes what the coordinates are worth. A handheld GPS is good to
3–10 m whatever it prints, so `coordinateUncertaintyInMeters` is 30 for every
station regardless of digit count. Six decimals claiming 11 cm is false
precision.

---

## Before publishing to GBIF

A checklist, because these are the things that are easy to forget and awkward
to undo once records carry a DOI.

### Permission for the donated material

Two of the three datasets were collected by other people and given to this
collection. **Julia Osterman and Wilhelm Osterman supplied the specimens and
the coordinates so that the collection could hold them; that is not the same
as consent to republish the occurrence data.** Both papers are CC BY 4.0, so
agreement is likely, but it has to be asked for rather than assumed.

| | |
|---|---|
| **Still to confirm** | who holds rights over the occurrence data — the collector or Martin-Luther-Universität Halle-Wittenberg |
| **Still to confirm** | that CC BY 4.0 publication through GBIF, attributed to each paper, is acceptable |
| **Recorded as** | `rightsHolder` in the Datasets tab, one row per project: each collector holds their own records, Config holds our default. Recorded, not consented. |

Wilhelm's material is Master's work, Julia's is PhD work. For student research
the rights may sit with the author or the institution depending on the
contract, which is why the question is worth asking explicitly.

### The rest

- Determinations verified, not left as student identifications — carried in
  `idStatus` in the Lab tab. An imported identification is `needs
  verification`, never `identified`: it is their determination, not ours.
  (Darwin Core calls this `identificationVerificationStatus`; the Sheet has
  no such column.)
- `tar_read(site_check)`, `tar_read(taxon_check)` and `tar_read(data_check)`
  all passing
- `institutionCode`, `collectionCode` and `ID_WIDTH` frozen from the first
  publication onward, because `occurrenceID` is derived from them
- An endorsed publisher arranged — in Sweden, GBIF-Sweden or the university.
  This takes time and is worth starting early, before the data is ready.
- Source note for the German municipalities. `municipality` in the Sites tab
  (and in the Field rows that point to a site) was derived from the
  coordinates, by point-in-polygon against the official municipality
  boundaries: BKG VG250, as of 2021-01-01, read from the npm package
  `german-administrative-areas`. Its licence, dl-de/by-2-0, requires the
  source note **© GeoBasis-DE / BKG (2021)**. Put it in the GBIF dataset
  metadata (EML), next to the data licence.

---

## Data licence

Occurrence data under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
Please cite the collection when reusing records.

German municipality names derived from © GeoBasis-DE / BKG (2021), VG250,
[dl-de/by-2-0](https://www.govdata.de/dl-de/by-2-0).

---

## References

- Du Clos, B. *et al.* (2025). A data standard for wild bee occurrence records.
  *Journal of Melittology*. — [wild-bee-data-standard](https://github.com/Big-Bee-Network/wild-bee-data-standard)
- SEF — [Etikettering](https://www.sef.nu/smakryp-som-hobby/samla-insekter/etikettering/)
- [Artfakta](https://artfakta.se/) · [Dyntaxa](https://dyntaxa.se/) · [GBIF](https://www.gbif.org/)
