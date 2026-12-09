test_that("known_attachment_keys pulls storage keys from file fields", {
  f <- c("a:storage/ABCD1234/x.pdf:application/pdf;b:storage/WXYZ5678/y.pdf:application/pdf", NA, "")
  expect_setequal(known_attachment_keys(f), c("ABCD1234", "WXYZ5678"))
})

test_that("new_attachments keeps only unseen PDFs", {
  att <- data.frame(
    att_key = c("AAAAAAAA", "BBBBBBBB", "CCCCCCCC"),
    content_type = c("application/pdf", "application/pdf", "text/html")
  )
  expect_equal(new_attachments(att, "AAAAAAAA")$att_key, "BBBBBBBB")
})

test_that("find_fulltext_outcome classifies each case", {
  o <- find_fulltext_outcome(
    has_new_pdf = c(FALSE, TRUE, TRUE, TRUE, TRUE),
    has_features = c(FALSE, FALSE, TRUE, FALSE, FALSE),
    local_source = c(NA, "zotero_fulltext", NA, NA, NA),
    local_note = c(NA, NA, NA, "title_not_in_text_wrong_attachment", NA)
  )
  expect_equal(o, c(
    "no_new_pdf", "recovered_abstract", "recovered_fulltext_features",
    "pdf_unusable_wrong_attachment", "pdf_unusable_too_short"
  ))
})

test_that("diff_live_items reports added, removed and moved records", {
  mk <- function(key, col) {
    data.frame(key = key, title = key, type = "article", collections = col,
      zotero_retracted_flag = FALSE, retract_text = FALSE, stringsAsFactors = FALSE)
  }
  d <- diff_live_items(mk(c("a", "b", "c"), c("x", "x", "x")), mk(c("a", "c", "d"), c("x", "y", "x")))
  expect_setequal(d$category, c("added", "removed", "collections_changed"))
  expect_equal(nrow(diff_live_items(mk("a", "x"), mk("a", "x"))), 0)
})

test_that("read_ft_text reads plain-text caches", {
  f <- withr::local_tempfile()
  writeLines("Plain text of a paper", f)
  expect_match(read_ft_text(f), "Plain text")
})
