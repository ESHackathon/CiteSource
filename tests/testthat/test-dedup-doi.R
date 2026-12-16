# Records with different DOIs must never be merged automatically (#264).

companion <- function(src, part, pages, doi, abstract = NA_character_) {
  data.frame(
    author = "Silva, J. and Costa, M. and Pereira, A. and Souza, R.",
    title = paste0("Cancer incidence in a linked cohort, 2005-2020: ", part),
    year = "2024", journal = "Cancer Epidemiology", abstract = abstract, doi = doi,
    number = "2", pages = pages, volume = "88", issn = "1877-7821",
    cite_source = src, cite_label = "search", cite_string = NA_character_,
    stringsAsFactors = FALSE
  )
}

# A genuine cross-database duplicate, so runs also have an automatic merge
fisheries <- function() {
  data.frame(
    author = "Lee, K.", title = "Unrelated paper on fisheries", year = "2019",
    journal = "Fish Biology", abstract = NA_character_, doi = "10.1000/fish.1",
    number = NA_character_, pages = "1-10", volume = "5", issn = NA_character_,
    cite_source = c("Scopus", "WoS"), cite_label = "search", cite_string = NA_character_,
    stringsAsFactors = FALSE
  )
}

part1 <- "Part I. Design and denominators"
part2 <- "Part II. Results and interpretation"
doi1  <- "10.1016/j.canep.2024.102501"
doi2  <- "10.1016/j.canep.2024.102502"
shared_background <- paste(
  "Background: Population-based cancer registries are essential for monitoring",
  "cancer burden, yet linked cohorts remain rare. We assembled a linked cohort of",
  "1.2 million adults followed between 2005 and 2020 using hospital and census records."
)

run_dedup <- function(x) {
  suppressWarnings(suppressMessages(dedup_citations(x, manual = TRUE)))
}

# Record ids (assigned 1001, 1002, ... in input order) that ended up in one record
merged_with <- function(res, id) {
  hit <- vapply(strsplit(res$unique$record_ids, ",\\s*"), function(x) id %in% x, logical(1))
  strsplit(res$unique$record_ids[hit], ",\\s*")[[1]]
}

test_that("DOIs are compared on their 10.xxxx core", {
  expect_false(dois_differ("https://doi.org/10.1000/ABC", "10.1000/abc."))
  expect_false(dois_differ("https://doi.org/10.1000/ABC?utm_source=test", "10.1000/abc"))
  expect_false(dois_differ("HTTP://dx.doi.org/10.1000/abc#section", "10.1000/abc"))
  expect_false(dois_differ("https://doi.org/10.1000/a%3Fb%23c?ref=x", "10.1000/a?b#c"))
  expect_true(dois_differ("https://doi.org/10.1000/a%23b", "10.1000/a"))
  expect_false(dois_differ("10.1000/abc [doi]", "doi:10.1000/ABC"))
  expect_false(dois_differ("10.1037//0022-3514.83.3.606", "10.1037/0022-3514.83.3.606"))
  expect_false(dois_differ("10.1659/0276-4741(2002)022[0056:PAIOLU]2.0.CO;2",
                           "10.1659/0276-4741(2002)022 [ 0056:PAIOLU]2.0.CO;2"))
  expect_true(dois_differ("10.1000/abc.1", "10.1000/abc.2"))
  expect_true(dois_differ("10.1000/doi123", "10.1000/123"))
  expect_false(dois_differ("10.1000/%28abc%29", "10.1000/(ABC)"))
  expect_false(dois_differ(
    "https://doi.org/10.1002%2F%28SICI%291097-0258%2819980430%2917%3A8%3C857%3A%3AAID-SIM777%3E3.0.CO%3B2-E",
    "10.1002/(SICI)1097-0258(19980430)17:8<857::AID-SIM777>3.0.CO;2-E"
  ))
  expect_false(dois_differ("NA", "10.1000/abc"))
  expect_false(dois_differ(NA, "10.1000/abc"))
  expect_false(dois_differ("", "10.1000/abc"))
})

test_that("companion articles with different DOIs go to review instead of merging", {
  raw <- rbind(
    companion("Embase", part1, "101-112", doi1, paste(shared_background, "This paper describes the design.")),
    companion("PubMed", part2, "113-125", doi2, paste(shared_background, "This paper reports the results.")),
    fisheries()
  )
  res <- run_dedup(raw)

  expect_equal(nrow(res$unique), 3)
  expect_setequal(merged_with(res, "1001"), "1001")
  expect_true(any(grepl("Part II", res$unique$title)))
  expect_false(any(res$auto_pairs$record_id1 %in% c("1001", "1002") &
                     res$auto_pairs$record_id2 %in% c("1001", "1002")))
  expect_equal(nrow(res$manual_dedup), 1)
  expect_setequal(c(res$manual_dedup$record_id1, res$manual_dedup$record_id2), c("1001", "1002"))
})

test_that("DOIs that differ only by 'doi' inside the suffix are not merged", {
  raw <- rbind(
    companion("Embase", part1, "101-112", "10.1000/doi123"),
    companion("PubMed", part1, "101-112", "10.1000/123"),
    fisheries()
  )
  res <- run_dedup(raw)

  expect_equal(nrow(res$unique), 3)
  expect_equal(nrow(res$manual_dedup), 1)
})

test_that("a copy without a DOI cannot link two different DOIs into one record", {
  raw <- rbind(
    companion("Embase", part1, "101-112", doi1),
    companion("WoS",    part1, "101-112", NA),
    companion("PubMed", part2, "113-125", doi2),
    fisheries()
  )
  res <- run_dedup(raw)

  expect_false("1003" %in% merged_with(res, "1001"))
  expect_true(any(grepl("Part II", res$unique$title)))
  review_ids <- c(res$manual_dedup$record_id1, res$manual_dedup$record_id2)
  expect_true(all(c("1001", "1002", "1003") %in% review_ids))
})

test_that("the same DOI written differently still merges automatically", {
  raw <- rbind(
    companion("Embase", part1, "101-112", paste0("https://doi.org/", doi1)),
    companion("PubMed", part1, "101-112", paste0(toupper(doi1), ".")),
    companion("WoS",    part1, "101-112", paste(doi1, "[doi]")),
    fisheries()
  )
  res <- run_dedup(raw)

  expect_equal(nrow(res$unique), 2)
  expect_setequal(merged_with(res, "1001"), c("1001", "1002", "1003"))
})

test_that("a duplicate without a DOI still merges automatically", {
  raw <- rbind(
    companion("Embase", part1, "101-112", doi1),
    companion("WoS",    part1, "101-112", NA),
    fisheries()
  )
  res <- run_dedup(raw)

  expect_equal(nrow(res$unique), 2)
  expect_setequal(merged_with(res, "1001"), c("1001", "1002"))
})

test_that("review candidates are returned when nothing merges automatically", {
  raw <- rbind(
    companion("Embase", part1, "101-112", doi1),
    companion("PubMed", part2, "113-125", doi2),
    fisheries()[1, ]
  )
  res <- run_dedup(raw)

  expect_equal(nrow(res$unique), 3)
  expect_equal(nrow(res$manual_dedup), 1)
  expect_true(all(c("duplicate_id.x", "duplicate_id.y") %in% names(res$manual_dedup)))
})

test_that("a confirmed pair merges when nothing merged automatically, even with numeric years", {
  raw <- rbind(
    companion("Embase", part1, "101-112", doi1),
    companion("PubMed", part2, "113-125", doi2),
    fisheries()[1, ]
  )
  raw$year <- as.numeric(raw$year)
  res <- run_dedup(raw)

  merged <- suppressWarnings(suppressMessages(dedup_citations_add_manual(res$unique, res$manual_dedup)))
  expect_equal(nrow(merged), 2)
})

test_that("a near match is offered for review when its DOIs are the same written differently", {
  # Similarity scores below every automatic-merge rule, above the review threshold
  pairs <- data.frame(
    id1 = 1L, id2 = 2L,
    author1 = "A", author2 = "A", author = 0.8,
    title1 = "T1", title2 = "T2", title = 0.87,
    abstract1 = NA, abstract2 = NA, abstract = 0,
    year1 = "2020", year2 = "2020", year = 1,
    number1 = NA, number2 = NA, number = 1,
    pages1 = NA, pages2 = NA, pages = 1,
    volume1 = NA, volume2 = NA, volume = 1,
    journal1 = "J1", journal2 = "J2", journal = 0.5,
    isbn = 0, isbn1 = NA, isbn2 = NA,
    doi1 = "10.1/X", doi2 = "10.1/X []", doi = 0.9,
    record_id1 = "1001", record_id2 = "1002",
    label1 = "search", label2 = "search", source1 = "A", source2 = "B",
    stringsAsFactors = FALSE
  )
  same <- identify_true_matches(pairs, c("1001" = "https://doi.org/10.1000/x", "1002" = "10.1000/X [doi]"))
  expect_equal(nrow(same$true_pairs), 0)
  expect_equal(nrow(same$maybe_pairs), 1)

  different <- identify_true_matches(pairs, c("1001" = "10.1000/x", "1002" = "10.1000/y"))
  expect_equal(nrow(different$maybe_pairs), 0)
})
