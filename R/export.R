#' Export deduplicated citations with source data as CSV file
#'
#' This function saves deduplicated citations as a CSV file for further analysis and/or reporting.
#' Metadata can be separated into one column per source, label or string, which facilitates analysis.
#' Note that *existing files are overwritten without warning.*
#'
#' @param unique_citations Dataframe with unique citations, resulting from `dedup_citations()`
#' @param filename Name (and path) of file, should end in .csv
#' @param fields Controls which columns are included. Use `"full"` (default) to export all columns
#'   (required for reimport into CiteSource via `reimport_csv()`); `"standard"` to export core
#'   bibliographic fields plus `cite_source`, `cite_label`, and `cite_string` (suitable for import
#'   into RELApp or other screening tools); or a character vector of column names for a custom
#'   selection. Note that exports other than `"full"` cannot be reimported into CiteSource.
#' @param separate Character vector indicating which (if any) of cite_source, cite_string and cite_label should be split into separate columns to facilitate further analysis.
#' @param trim_abstracts Some databases may return full-text that is misidentified as an abstract. This inflates file size and may lead to issues with Excel,
#' which cannot deal with more than 32,000 characters per field. Therefore, the default is to trim very long abstracts to 32,000 characters. Set a lower number to reduce file size, or
#' NULL to retain abstracts as they are.
#' @param manual_dedup_complete Logical. Records, in a `manual_dedup_complete`
#'   column, whether manual deduplication has been completed for this set
#'   (default `FALSE`). Set `TRUE` after confirming manual pairs with
#'   [dedup_citations_add_manual()]. This flag is read back by [reimport_csv()]
#'   and lets later steps know whether candidate pairs still need review. Only
#'   written when `fields = "full"`.
#' @return No return value, called for side effects. Saves the deduplicated citations as a 'CSV' file to the specified location.
#' @export
#' @examples
#' if (interactive()) {
#'   # Load example data from the package
#'   examplecitations_path <- system.file("extdata", "examplecitations.rds", package = "CiteSource")
#'   examplecitations <- readRDS(examplecitations_path)
#'   dedup_results <- dedup_citations(examplecitations, merge_citations = TRUE)
#'   export_csv(dedup_results, tempfile(fileext = ".csv"), separate = "cite_source")
#'   # Standard export for RELApp / screening tools (not reimportable into CiteSource):
#'   export_csv(dedup_results, tempfile(fileext = ".csv"), fields = "standard")
#' }

export_csv <- function(unique_citations, filename, fields = "full", separate = NULL, trim_abstracts = 32000, manual_dedup_complete = FALSE) {
  # Warn if the filename doesn't end with .csv
  if (tolower(tools::file_ext(filename)) != "csv") {
    warning("Function saves a CSV file, so filename should (usually) end in .csv. For now, name is used as provided.")
  }

  # Apply field selection
  if (!identical(fields, "full")) {
    standard_fields <- c(
      "title", "author", "year", "journal", "volume", "issue",
      "pages", "doi", "url", "abstract", "keywords", "type",
      "isbn", "issn", "cite_source", "cite_label", "cite_string"
    )
    selected_cols <- if (identical(fields, "standard")) standard_fields else fields
    unique_citations <- unique_citations |> dplyr::select(dplyr::any_of(selected_cols))
    required_cs <- c("cite_source", "cite_label", "cite_string", "duplicate_id", "record_ids")
    if (!all(required_cs %in% names(unique_citations))) {
      warning("Exported file will not be reimportable into CiteSource via reimport_csv(). ",
              "Use fields = 'full' to retain all required CiteSource metadata.")
    }
  }

  if (!is.null(separate)) {
    separate <- match.arg(separate, choices = c("cite_source", "cite_label", "cite_string"), several.ok = TRUE)

    separated <- purrr::map_dfc(separate, function(x) {
      unique_citations |>
        dplyr::select(tidyselect::all_of(x), .data$duplicate_id, .data$record_ids) |>
        tidyr::separate_rows(1, sep = ", ", convert = TRUE) |>
        unique() |>
        tidyr::pivot_wider(
          id_cols = .data$duplicate_id, names_prefix = paste0(stringr::str_remove(x, "cite_"), "_"),
          names_from = 1, values_from = c(.data$record_ids),
          values_fn = function(x) TRUE,
          values_fill = FALSE
        ) |>
        dplyr::select(tidyselect::starts_with(paste0(stringr::str_remove(x, "cite_"))))
    })
    
    # Trim abstracts if required
    if (!is.null(trim_abstracts)) {
      unique_citations <- unique_citations |> 
        dplyr::mutate(abstract = stringr::str_sub(.data$abstract, 1, trim_abstracts))
    }
    

    unique_citations <- unique_citations |>
      dplyr::select(-tidyselect::all_of(separate)) |>
      dplyr::bind_cols(separated)
  }

  # Record manual-dedup status on reimportable (full) exports only, so that
  # later steps (and the Shiny app) know whether manual review is still pending.
  if (identical(fields, "full")) {
    unique_citations$manual_dedup_complete <- isTRUE(manual_dedup_complete)
  }

  utils::write.csv(unique_citations, filename, row.names = FALSE)
}

#' Export manual-review candidate pairs to a CSV file
#'
#' Saves the candidate duplicate pairs returned as the `$manual_dedup` element
#' of `dedup_citations(manual = TRUE)` so that manual review can be completed
#' later. Combine with [export_csv()] to defer manual deduplication: export the
#' automatically deduplicated unique citations *and* these candidate pairs now,
#' then re-import both later with [reimport_csv()] and
#' [reimport_dedup_candidates()] to finish the review. Note that *existing files
#' are overwritten without warning.*
#'
#' @param manual_dedup Data frame of candidate pairs, i.e. the `$manual_dedup`
#'   element of `dedup_citations(manual = TRUE)`.
#' @param filename Name (and path) of file, should end in .csv
#' @return No return value, called for side effects. Saves the candidate pairs
#'   as a 'CSV' file to the specified location.
#' @export
#' @seealso [reimport_dedup_candidates()], [dedup_citations_add_manual()]
#' @examples
#' if (interactive()) {
#'   examplecitations_path <- system.file("extdata", "examplecitations.rds", package = "CiteSource")
#'   examplecitations <- readRDS(examplecitations_path)
#'   dedup_results <- dedup_citations(examplecitations, manual = TRUE)
#'   export_dedup_candidates(dedup_results$manual_dedup, tempfile(fileext = ".csv"))
#' }
export_dedup_candidates <- function(manual_dedup, filename) {
  if (tolower(tools::file_ext(filename)) != "csv") {
    warning("Function saves a CSV file, so filename should (usually) end in .csv. For now, name is used as provided.")
  }

  if (!all(c("duplicate_id.x", "duplicate_id.y") %in% names(manual_dedup))) {
    stop(
      "manual_dedup must contain duplicate_id.x and duplicate_id.y columns. ",
      "Pass the $manual_dedup element of dedup_citations(manual = TRUE)."
    )
  }

  # Seed an empty result column to prompt reviewers to mark confirmed duplicates
  # (dedup_citations_add_manual() merges only rows where result == "match").
  if (!"result" %in% names(manual_dedup)) {
    manual_dedup$result <- ""
  }

  utils::write.csv(manual_dedup, filename, row.names = FALSE)
}

#' Export data frame to RIS file
#'
#' This function saves a data frame as a RIS file with specified columns mapped to RIS fields. Note that
#' *existing files are overwritten without warning.*
#'
#' The document type (`type`) is written as the first tag of each record (`TY`).
#' BibTeX entry types are translated to RIS codes (e.g. `article` to `JOUR`,
#' `incollection` to `CHAP`); other values are written as they are.
#'
#' @param citations Dataframe to be exported to RIS file
#' @param filename Name (and path) of file, should end in .ris
#' @param source_field Field in `citations` representing the source. Default is "DB".
#' @param label_field Field in `citations` representing the label. Default is "C7".
#' @param string_field Field in `citations` representing additional string information. Default is "C8".
#' @return No return value, called for side effects. Saves the citations as a 'RIS' file to the specified location.
#' @export
#' @examples
#' if (interactive()) {
#'   # Load example data from the package
#'   examplecitations_path <- system.file("extdata", "examplecitations.rds", package = "CiteSource")
#'   examplecitations <- readRDS(examplecitations_path)
#'   dedup_results <- dedup_citations(examplecitations, merge_citations = TRUE)
#'   export_ris(dedup_results$unique, tempfile(fileext = ".ris"))
#' }

export_ris <- function(citations, filename, source_field = "DB", label_field = "C7", string_field = "C8") {

  if (tolower(tools::file_ext(filename)) != "ris") warning("Function saves a RIS file, so filename should (usually) end in .ris. For now, name is used as provided.")

  synthesisr_codes <- dplyr::bind_rows(
    tibble::tribble(
      ~code, ~field, ~ris_synthesisr,
      source_field, "cite_source", TRUE,
      string_field, "cite_string", TRUE,
      label_field, "cite_label", TRUE,
      "C1", "duplicate_id", TRUE,
      "C2", "record_ids", TRUE,
      "TY", "type", TRUE
    ),
    synthesisr_code_lookup |> dplyr::filter(.data$ris_synthesisr)
  ) |> dplyr::distinct(.data$code, .keep_all = TRUE) # Remove fields from synthesisr specification used for CiteSource metadata

  # Fields are written in column order, and RIS readers expect TY first
  if ("type" %in% names(citations)) {
    citations$type <- ris_type(citations$type)
    citations <- dplyr::relocate(citations, "type")
  }

  # Currently, write_refs does not accept tibbles, thus converted
  write_refs(as.data.frame(citations), file = filename, tag_naming = synthesisr_codes)
}

#' Translate BibTeX entry types to RIS reference types; other values are kept
#' @noRd
ris_type <- function(x) {
  bib_to_ris <- c(
    article = "JOUR", book = "BOOK", booklet = "PAMP", inbook = "CHAP",
    incollection = "CHAP", inproceedings = "CPAPER", conference = "CPAPER",
    proceedings = "CONF", mastersthesis = "THES", phdthesis = "THES",
    thesis = "THES", techreport = "RPRT", report = "RPRT", unpublished = "UNPB",
    manual = "GEN", misc = "GEN", online = "ELEC"
  )
  x <- as.character(x)
  ris <- unname(bib_to_ris[tolower(trimws(x))])
  ifelse(is.na(ris), x, ris)
}

#' Export deduplicated citations to .bib file
#'
#' This function saves deduplicated citations as a BibTex file with sources, labels and strings
#' included in the `note` field (if they were initially provided for any of the citations). Therefore,
#' beware that **any `note` field that might be included in `citations` will be overwritten**. Also note that
#' *existing files are overwritten without warning.*
#'
#' @param citations Dataframe with unique citations, resulting from `dedup_citations()`
#' @param filename Name (and path) of file, should end in .ris
#' @param include Character. One or more of sources, labels or strings
#' @return No return value, called for side effects. Saves deduplicated citations as a 'BibTeX' file to the specified location.
#' @export
#' @examples
#' if (interactive()) {
#'   # Load example data from the package
#'   examplecitations_path <- system.file("extdata", "examplecitations.rds", package = "CiteSource")
#'   examplecitations <- readRDS(examplecitations_path)
#'   dedup_results <- dedup_citations(examplecitations, merge_citations = TRUE)
#'   export_bib(dedup_results$unique, tempfile(fileext = ".bib"), include = "sources")
#' }

export_bib <- function(citations, filename, include = c("sources", "labels", "strings")) {
  if (tolower(tools::file_ext(filename)) != "bib") warning("Function saves a BibTex file, so filename should (usually) end in .bib. For now, name is used as provided.")

  include <- paste0("cite_", stringr::str_remove(include, "s$"))

  notes <- citations |> dplyr::select(tidyselect::all_of(include))

  for (i in seq_along(include)) {
    notes[include[i]] <- paste(include[i], notes[[include[i]]], sep = ": ")
  }

  notes <- notes |>
    tidyr::unite("note", dplyr::everything(), sep = "; ") |>
    dplyr::pull(.data$note)

  citations["note"] <- notes

  citations <- citations |>
    dplyr::select(-dplyr::starts_with("cite_"), -tidyselect::any_of(c("duplicate_id", "record_ids", "record_id")))

  write_refs(as.data.frame(citations), format = "bib", file = filename)
}
