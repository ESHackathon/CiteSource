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
* win-builder: R-devel
* GitHub Actions: ubuntu-latest and macOS-latest, R release

## R CMD check results

0 errors | 0 warnings | 0 notes

The local Windows check gave two notes that come from the local machine: a
timeout connecting to www.gnu.org (the README license links are valid), and
example elapsed times over 5 s on a busy machine (CPU time was under 3 s for
every example).

## Reverse dependencies

There are no reverse dependencies on CRAN.

## Notes

`R/asys_dedup.R` contains code vendored from the ASySD package
(GPL >= 3, CAMARADES Group / Kaitlyn Hair) with attribution in the file
header, which also notes the changes made in CiteSource. CiteSource is also
GPL >= 3, so the licenses are compatible.
