/**
 * GU_ENT_COLLECTION — auto-fill from the Sites and Datasets tabs
 *
 * WHAT IT DOES
 *   Pick a locationID  -> every location column fills, plus datasetName.
 *   Pick a datasetName -> the protocol, reference and licence fill.
 *   Leave both empty -> nothing is touched, you type freely.
 *
 *   The two chain: choosing a site fills its datasetName, which then fills
 *   that dataset's columns. One choice, both levels.
 *
 * WHY A SCRIPT AND NOT A FORMULA
 *   A formula OCCUPIES the cell, so a column of formulas can never be typed
 *   into. This writes plain VALUES, so a filled cell stays editable. That
 *   matters: Wilhelm's study used pan traps for all but one specimen, which
 *   was a transect catch. The protocol fills from the dataset, and that one
 *   row is corrected by hand afterwards.
 *
 * HOW THE MAPPING WORKS
 *   Every column of a source tab EXCEPT its key is copied into the Field
 *   column of the same header name. Nothing is hard-coded: add a column to
 *   both tabs with the same header and it is carried over automatically.
 *   A column that exists only in the source stays there as reference —
 *   that is how siteSamplingDate documents the site without overwriting the
 *   specimen's own eventDate.
 *
 * INSTALL (once)
 *   Extensions > Apps Script, paste this file, Save.
 *   The first edit asks for authorisation. Accept.
 */

var FIELD_TAB = 'Field';

// Applied in order. Each step can fill the key of the next one.
var LOOKUPS = [
  { tab: 'Sites',    key: 'locationID'    },
  { tab: 'Datasets', key: 'datasetName' }
];

// Columns never carried down, even when both tabs carry the header.
//   samplingProtocol describes the DATASET, not the specimen. Field keeps the
//   short value from Lists; the full description stays in Datasets and is
//   joined at GBIF export time, rather than repeated on every row.
var SKIP = ['samplingProtocol'];

function onEdit(e) {
  if (!e || !e.range) return;
  var sh = e.range.getSheet();
  if (sh.getName() !== FIELD_TAB) return;

  var head = headerRow_(sh);
  var cols = [];
  for (var i = 0; i < LOOKUPS.length; i++) {
    var c = head.indexOf(LOOKUPS[i].key) + 1;
    if (c > 0) cols.push(c);
  }
  if (!cols.length) return;

  // React only to edits touching one of the key columns. A fill-down or a
  // paste edits many rows at once, so the whole range is walked below.
  var c0 = e.range.getColumn(), c1 = c0 + e.range.getNumColumns() - 1;
  var hit = false;
  for (var k = 0; k < cols.length; k++) if (cols[k] >= c0 && cols[k] <= c1) hit = true;
  if (!hit) return;

  var r0 = e.range.getRow(), n = e.range.getNumRows();
  for (var r = Math.max(r0, 2); r < r0 + n; r++) fillRow_(sh, head, r);
}

function fillRow_(sh, head, row) {
  var ss = sh.getParent();
  for (var i = 0; i < LOOKUPS.length; i++) {
    var L = LOOKUPS[i];
    var keyCol = head.indexOf(L.key) + 1;
    if (!keyCol) continue;

    var code = String(sh.getRange(row, keyCol).getValue()).trim();
    if (!code) continue;                       // empty: leave the row alone

    var src = ss.getSheetByName(L.tab);
    if (!src) { notify_(ss, 'No "' + L.tab + '" tab.'); continue; }

    var sHead = headerRow_(src);
    var sKey  = sHead.indexOf(L.key);
    if (sKey < 0) { notify_(ss, L.tab + ' has no ' + L.key + ' column.'); continue; }

    var data = src.getDataRange().getValues();
    var match = null;
    for (var d = 1; d < data.length; d++) {
      if (String(data[d][sKey]).trim() === code) { match = data[d]; break; }
    }
    if (!match) {                              // unknown: never overwrite
      notify_(ss, 'Not in ' + L.tab + ': "' + code + '". Row ' + row +
                  ' was left untouched.');
      continue;
    }

    for (var j = 0; j < sHead.length; j++) {
      if (j === sKey) continue;
      var name = String(sHead[j]).trim();
      if (!name || SKIP.indexOf(name) >= 0) continue;
      var target = head.indexOf(name);
      if (target < 0) continue;

      // A column with STRICT data validation refuses a value outside its list
      // by THROWING, which would abort the rest of the row without a trace.
      // Each write is therefore isolated and a refusal is reported, so one
      // narrow column can no longer swallow the columns after it.
      try {
        sh.getRange(row, target + 1).setValue(match[j]);
      } catch (err) {
        notify_(ss, 'Row ' + row + ': the column "' + name + '" refused the ' +
                    'value from ' + L.tab + ' (strict validation). Every other ' +
                    'column was filled; set this one by hand.');
      }
    }
  }
}

function headerRow_(sheet) {
  return sheet.getRange(1, 1, 1, sheet.getLastColumn())
              .getValues()[0].map(function (h) { return String(h).trim(); });
}

function notify_(ss, msg) {
  try { ss.toast(msg, 'Autofill', 8); } catch (err) {}
}

/**
 * Menu action: re-apply both tables to every row that has a key.
 * Use after correcting a coordinate or a protocol at the source.
 * Rows without a locationID or datasetName are never touched.
 */
function refillAll() {
  var ss = SpreadsheetApp.getActive();
  var sh = ss.getSheetByName(FIELD_TAB);
  var n  = sh.getLastRow();
  if (n < 2) return;
  var head = headerRow_(sh);
  for (var r = 2; r <= n; r++) fillRow_(sh, head, r);
  notify_(ss, 'Re-applied to ' + (n - 1) + ' row(s).');
}

function onOpen() {
  SpreadsheetApp.getUi()
    .createMenu('Collection')
    .addItem('Re-apply sites and datasets', 'refillAll')
    .addToUi();
}
