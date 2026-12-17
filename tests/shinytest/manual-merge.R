pkgload::load_all(quiet = TRUE)
library(shiny)
options(device = function(...) grDevices::pdf(NULL))
app <- new.env()
sys.source("inst/shiny-app/CiteSource/app.R", envir = app, chdir = TRUE)

records <- data.frame(
  author = "Silva, J. and Costa, M. and Pereira, A. and Souza, R.",
  title = paste0("Cancer incidence in a linked cohort, 2005-2020: ",
                 c(rep("Part I. Design and denominators", 2), "Part II. Results and interpretation")),
  year = "2024", journal = "Cancer Epidemiology", abstract = NA_character_,
  doi = c("10.1016/j.canep.2024.102501", NA, "10.1016/j.canep.2024.102502"),
  number = "2", pages = c("101-112", "101-112", "113-125"), volume = "88", issn = "1877-7821",
  cite_source = c("Embase", "WoS", "PubMed"), cite_label = "search", cite_string = NA_character_,
  type = c("JOUR", "BOOK", "RPRT")
)
review <- dedup_citations(records, manual = TRUE)
stopifnot(nrow(review$manual_dedup) == 3L)

for (scenario in c("reject", "single", "forward", "reverse")) {
  testServer(app$server, {
    session$setInputs(comp_type = "sources", dedup_view_mode = "card")
    rv$latest_unique <- review$unique
    rv$pairs_to_check <- review$manual_dedup
    reset_review_state()
    session$flushReact()
    pair <- function(first, second) {
      row <- which(rv$pairs_to_check$record_id1 == first & rv$pairs_to_check$record_id2 == second)
      stopifnot(length(row) == 1L)
      row
    }
    if (scenario == "reject") {
      mark_not_duplicate(pair("1002", "1003"))
      rv$selected_pairs_card <- pair("1001", "1002")
      session$setInputs(manualdedupsubmit = 1)
      stopifnot(nrow(rv$pairs_to_check) == 0L, nrow(rv$latest_unique) == 2L)
      session$setInputs(manualdedup_undo = 1)
      stopifnot(identical(pair_keys(rv$pairs_to_check), "1001 1003"))
    } else {
      rows <- c(pair("1001", "1002"), pair("1002", "1003"))
      set_field_preference(rows[1], "type", "A")
      if (scenario != "single") set_field_preference(rows[2], "type", "B")
      rv$selected_pairs_card <- if (scenario == "reverse") rev(rows) else rows
      if (scenario == "single") {
        session$setInputs(manualdedupsubmit = 1)
        stopifnot(identical(rv$latest_unique$type, "JOUR"))
      } else {
        testthat::expect_warning(session$setInputs(manualdedupsubmit = 1), "chose different types")
        stopifnot(identical(rv$latest_unique$type, "GEN"))
      }
    }
  })
  message("Passed: ", scenario)
}

testServer(app$server, {
  session$setInputs(comp_type = "sources", dedup_view_mode = "table")
  rv$latest_unique <- review$unique
  rv$pairs_to_check <- review$manual_dedup
  reset_review_state()
  row <- which(rv$pairs_to_check$record_id1 == "1001" & rv$pairs_to_check$record_id2 == "1003")
  rv$pairs_to_check$isbn2[row] <- "9780306406157"
  rv$latest_unique$isbn[rv$latest_unique$duplicate_id == "1003"] <- "9780306406157"
  rv$latest_unique$issn[rv$latest_unique$duplicate_id == "1003"] <- "1234-5679"
  session$setInputs(manual_dedup_dt_rows_selected = row, edit_table_review = 1)
  note <- 'Keep the published version, per "Methods".'
  session$setInputs(review_relationship = "Different versions", review_preferred = "1003",
                    review_note = note, save_review = 1)
  set_field_preference(row, "title", "A")
  pending <- output$downloadCandidates
  candidates <- reimport_dedup_candidates(pending)
  stopifnot(sum(candidates$note == note) == 1L, nrow(dedup_log_data()) == 0L)
  session$setInputs(file_reimport = data.frame(name = "pending.csv", datapath = pending, size = file.size(pending), type = "text/csv"))
  stopifnot(identical(get_pair_preferences(row)$title, "A"), identical(get_pair_preferences(row)$doi, "B"))
  session$setInputs(manual_dedup_dt_rows_selected = row, manualdedupsubmit = 1)
  log <- read.csv(output$downloadDedupLog, colClasses = "character")
  exported <- read.csv(output$downloadCsv, colClasses = "character")
  retained <- exported[exported$doi %in% records$doi[3], ]
  stopifnot(nrow(retained) == 1L, identical(retained$isbn, "9780306406157"),
            identical(retained$issn, "1234-5679"), identical(jsonlite::fromJSON(log$field_preferences)$isbn, "B"))
  stopifnot(nrow(log) == 1L, log$relationship == "Different versions", log$note == note,
            log$preferred_record_id == "1003", log$doi1 == records$doi[1], log$doi2 == records$doi[3],
            !"duplicate_id.x" %in% names(log), nrow(rv$latest_unique) == 2L,
            any(rv$latest_unique$doi == records$doi[3] & rv$latest_unique$title == records$title[1], na.rm = TRUE))
})
message("Passed: version details, resume and export")