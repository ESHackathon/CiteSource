## Update

This updates CiteSource from 0.2.1 (current CRAN version) to 1.1.0. Main
changes (full list in NEWS.md):

* Deduplication no longer merges records that carry different DOIs; these
  pairs are returned for manual review instead.
* Document type (RIS `TY` / BibTeX entry type) is kept through import,
  deduplication and export.
* Bug fixes in `compare_sources()`, `calculate_detailed_records()` and the
  included 'shiny' app.

## Test environments

* Local: Windows 11, R 4.5.2
* GitHub Actions: ubuntu-latest and macOS-latest, R release

## R CMD check results

Ubuntu and macOS (12c4f47, before the final Shiny manual-review fixes):
0 errors | 0 warnings | 0 notes on each platform.

Windows after the Shiny fixes (--as-cran --no-manual): 0 errors, 1 warning
(qpdf unavailable) and 2 notes. Connections to www.gnu.org timed out for two
README license links. Four examples took over 5 seconds elapsed, each using
less than 2 seconds of CPU time. Tests and vignette rebuilds passed.

## Reverse dependencies

There are no reverse dependencies on CRAN.

## Notes

`R/asys_dedup.R` contains code vendored from the ASySD package
(GPL >= 3, CAMARADES Group / Kaitlyn Hair) with attribution in the file
header, which also notes the changes made in CiteSource. CiteSource is also
GPL >= 3, so the licenses are compatible.
