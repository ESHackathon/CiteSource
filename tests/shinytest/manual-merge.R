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