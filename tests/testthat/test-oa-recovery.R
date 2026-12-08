mk_at <- function(d) {
  at <- tibble::tibble(
    id = as.character(1:6), key = paste0("k", 1:6), type = c("article", "article", "book", "incollection", "article", "book"),
    year = c(2001, 2010, 1999, 2005, 2015, 2012),
    title = c("Decision analysis under uncertainty in forestry", "Bayesian value of information for water", "Handbook of decision trees",
              "Monte Carlo simulation chapter", "Unknown thing", "Text exists"),
    author = "A, B", doi_final_v2 = c("10.1/a", "10.1/b", NA, NA, NA, "10.1/f"),
    text_available_for_coding = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)
  )
  csv <- file.path(d, "at.csv")
  readr::write_csv(at, csv)
  csv
}

mock_get <- function(url, query = list(), rate = 3, headers = list(), ua = "") {
  if (grepl("unpaywall", url) && grepl("10.1/a", url, fixed = TRUE)) {
    return(list(code = 200, body = list(is_oa = TRUE, oa_status = "green", doi = "10.1/a", title = "Decision analysis under uncertainty in forestry",
      best_oa_location = list(license = "cc-by", url_for_pdf = "https://x.org/a.pdf", url = "https://x.org/a"))))
  }
  if (grepl("core.ac.uk", url) && grepl("10.1/b", query$q, fixed = TRUE)) {
    return(list(code = 200, body = list(results = list(list(
      title = "Bayesian value of information for water", doi = "10.1/b", abstract = paste(rep("Abstract text about value of information.", 8), collapse = " "),
      downloadUrl = "https://core.ac.uk/download/b.pdf", license = "cc-by")))))
  }
  list(code = 404, body = NULL)
}

test_that("oa_title_sim and oa_query_core reject mismatched titles", {
  expect_gt(oa_title_sim("Decision Analysis!", "decision analysis"), 0.9)
  g <- function(...) list(code = 200, body = list(results = list(list(title = "Something else entirely", doi = "10.9/z"))))
  expect_false(oa_query_core(NA, "Decision analysis under uncertainty", "k", g)$found)
  expect_false(oa_query_core("10.1/b", "t", "k", g)$found)
})

test_that("dry run makes no request and writes nothing", {
  d <- withr::local_tempdir()
  csv <- mk_at(d)
  boom <- function(...) stop("network used")
  p <- suppressMessages(recover_oa(csv, file.path(d, "c"), file.path(d, "r.csv"), dry_run = TRUE, email = "a@b.c", core_key = "", getter = boom))
  expect_equal(nrow(p), 5)
  expect_equal(p$id[1:2], c("1", "2")) # DOIs first
  expect_false(file.exists(file.path(d, "r.csv")))
  expect_false(dir.exists(file.path(d, "c")))
})

test_that("recover_oa without credentials asks nothing", {
  d <- withr::local_tempdir()
  csv <- mk_at(d)
  boom <- function(...) stop("network used")
  r <- suppressMessages(recover_oa(csv, file.path(d, "c"), file.path(d, "r.csv"), email = "", core_key = "", getter = boom))
  expect_equal(nrow(r), 0)
  expect_false(file.exists(file.path(d, "r.csv")))
})

test_that("recover_oa recovers, caches, resumes and never overwrites", {
  skip_if_not_installed("pdftools")
  d <- withr::local_tempdir()
  csv <- mk_at(d)
  cache <- file.path(d, "c")
  res <- file.path(d, "r.csv")
  no_pdf <- function(url, ...) NULL
  r <- suppressMessages(recover_oa(csv, cache, res, n_max = 2, email = "a@b.c", core_key = "KEY", getter = mock_get, downloader = no_pdf, today = as.Date("2026-01-02")))
  expect_equal(r$status[r$id == "1"], "oa_found_no_text")
  expect_equal(r$license[r$id == "1"], "cc-by")
  expect_equal(r$status[r$id == "2"], "recovered_abstract")
  expect_equal(r$retrieved[1], "2026-01-02")
  expect_setequal(list.files(cache), c("1.json", "2.json"))
  before <- readLines(file.path(cache, "1.json"))
  r2 <- suppressMessages(recover_oa(csv, cache, res, n_max = 10, email = "a@b.c", core_key = "KEY", getter = mock_get, downloader = no_pdf))
  expect_setequal(r2$id, c("3", "4", "5")) # resumed, ids 1-2 not asked again
  expect_equal(readLines(file.path(cache, "1.json")), before)
  all <- readr::read_csv(res, show_col_types = FALSE, col_types = readr::cols(.default = "c"))
  expect_equal(sort(all$id), as.character(1:5))
  expect_equal(oa_recovered_abstracts(res)$id, "2")
  expect_true(all(all$status[all$id %in% c("3", "4", "5")] == "not_found"))
})

test_that("PDF lead text is used only when the title matches", {
  skip_if_not_installed("pdftools")
  d <- withr::local_tempdir()
  pdf <- file.path(d, "a.pdf")
  grDevices::pdf(pdf)
  graphics::plot.new()
  graphics::text(0.5, 0.5, "x")
  grDevices::dev.off()
  expect_equal(oa_pdf_lead_text(pdf, "Whatever title here")$status, "no_text_layer_needs_ocr")
})

test_that("build_ill_list ranks, batches and keeps tracking; characterise reads results", {
  skip_if_not_installed("writexl")
  d <- withr::local_tempdir()
  csv <- mk_at(d)
  rmd <- file.path(d, "index.Rmd")
  fams <- paste(sprintf("  list(main_methods = 'kw%02d', subcategory_1 = 'sub%02d', subcategory_2 = 'x%02d', subcategory_3 = 'y%02d')", 1:13, 1:13, 1:13, 1:13), collapse = ",\n")
  writeLines(c("```{r method_categories}", paste0("method_categories <- list(\n", fams, "\n)"), "```"), rmd)
  bib <- file.path(d, "bib")
  dir.create(bib)
  writeLines(c("@book{k3,", "  title = {Handbook},", "  publisher = {Springer},", "  isbn = {978-3-16-148410-0},", "}"), file.path(bib, "a.bib"))
  l <- suppressMessages(build_ill_list(csv, bib, file.path(d, "none.csv"), d, batch_size = 1, rmd = rmd))
  expect_equal(sort(l$id), c("3", "4"))
  expect_equal(l$batch, c(1L, 2L))
  expect_equal(l$publisher[l$id == "3"], "Springer")
  expect_equal(l$isbn[l$id == "3"], "978-3-16-148410-0")
  expect_setequal(readxl::excel_sheets(file.path(d, "ill_request_list.xlsx")), c("requests", "tracking"))
  # user enters a request date in the Excel tracking sheet; a rebuild keeps it and the batches
  tr <- readr::read_csv(file.path(d, "ill_tracking.csv"), show_col_types = FALSE, col_types = readr::cols(.default = "c"))
  tr$requested_date[tr$id == "4"] <- "2026-02-01"
  writexl::write_xlsx(list(requests = l, tracking = tr), file.path(d, "ill_request_list.xlsx"))
  l2 <- suppressMessages(build_ill_list(csv, bib, file.path(d, "none.csv"), d, batch_size = 1, rmd = rmd))
  expect_equal(l2$requested_date[l2$id == "4"], "2026-02-01")
  expect_equal(l2$batch, l$batch)
  # the protocol picks up the request and an ingested result
  readr::write_csv(tibble::tibble(id = "3", status = "recovered_lead_text"), file.path(d, "ill_recovery_results.csv"))
  readr::write_csv(tibble::tibble(id = "1", status = "recovered_abstract"), file.path(d, "oa_recovery_results.csv"))
  lrules <- file.path(d, "rules.csv")
  writeLines(c("dimension,code_id,pattern", "STAGE,S3_UNCERTAINTY,uncertain"), lrules)
  at <- readr::read_csv(csv, show_col_types = FALSE)
  at$crossref_status <- "verified"
  at$journal <- "J"
  at$abstract <- NA_character_
  at$ft_methods_excerpt <- NA_character_
  at$text_status <- "no_text"
  at <- rbind(at, at[rep(6, 30), ])
  at$id <- seq_len(nrow(at))
  readr::write_csv(at, csv)
  p <- suppressWarnings(characterise_missing_text(csv, file.path(d, "n.csv"), file.path(d, "n.csv"), lrules, rmd, out_dir = d, min_level = 5))$protocol
  expect_equal(p$source_record_found[p$step == "3"], 1)
  expect_equal(p$source_record_found[p$step == "4"], 1)
  expect_equal(p$status[p$step == "4"], "partial")
  expect_match(p$note[p$step == "end"], "2 of 5")
})

test_that("the e-mail comes only from UNPAYWALL_EMAIL and Unpaywall is skipped without it", {
  withr::local_envvar(UNPAYWALL_EMAIL = "")
  expect_equal(oa_email(), "")
  d <- withr::local_tempdir()
  csv <- mk_at(d)
  urls <- character()
  g <- function(url, ...) {
    urls <<- c(urls, url)
    list(code = 404, body = NULL)
  }
  suppressMessages(recover_oa(csv, file.path(d, "c"), file.path(d, "r.csv"), n_max = 2, core_key = "K", getter = g, downloader = function(...) NULL))
  expect_false(any(grepl("unpaywall", urls)))
  expect_true(any(grepl("core.ac.uk", urls)))
  withr::local_envvar(UNPAYWALL_EMAIL = " me@x.org ")
  expect_equal(oa_email(), "me@x.org")
})
