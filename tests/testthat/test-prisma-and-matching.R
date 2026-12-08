test_that("judge_match accepts, queues for review, or rejects", {
  r <- list(title_n = "decision analysis", year = 2010, surname = "smith")
  expect_equal(judge_match("Decision analysis", 2010, "Smith, J.", r)$verdict, "accept")
  expect_equal(judge_match("Decision analysis", 2010, "Jones, K.", r)$verdict, "review")
  expect_equal(judge_match("Completely different title", 2010, "Smith, J.", r)$verdict, "reject")
  expect_equal(judge_match("Decision analysis", 2020, "Smith, J.", r)$verdict, "reject")
})

test_that("title_sim is 1 for identical titles and low for unrelated ones", {
  expect_equal(title_sim("decision analysis", "decision analysis"), 1)
  expect_lt(title_sim("decision analysis", "soil carbon in forests"), 0.9)
})

test_that("prisma_screening_counts reports included as NA until screening is complete", {
  base <- tibble::tibble(
    stage = c("identification", "included"),
    item = c("Records identified", "TOTAL included"),
    n = c(10, 3),
    source = "test"
  )
  recs <- tibble::tibble(
    id = 1:3, key = letters[1:3], year = 2020L, title = LETTERS[1:3],
    abstract = "x", tag_read = c(TRUE, FALSE, FALSE)
  )
  res <- prisma_screening_counts(base, recs)
  n_of <- function(prefix) res$counts$n[startsWith(res$counts$item, prefix)]
  expect_equal(n_of("Retained after dedup"), 3)
  expect_equal(n_of("Not yet screened"), 3)
  expect_true(is.na(n_of("INCLUDED")))
  expect_equal(nrow(res$queue), 0)

  llm <- tibble::tibble(id = 1:3, decision = c("include", "exclude", "include"), reason = "")
  res2 <- prisma_screening_counts(base, recs, llm)
  expect_equal(res2$counts$n[startsWith(res2$counts$item, "INCLUDED")], 2)
})

resync_master <- function() {
  data.frame(
    id = 1:7,
    status = c("included", "included", "included", "included", "included", "removed", "new_unscreened"),
    zotero_status = c("unchanged", "removed_from_zotero", "unchanged", "moved_out_of_export_collections", "removed_from_zotero", "removed_from_zotero", "new"),
    retracted = c(FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE),
    retraction_source = c(NA, NA, "crossref:x", NA, "crossref:y", NA, NA)
  )
}

test_that("resync_class excludes removed and retracted, keeps moved-out flagged", {
  expect_equal(
    resync_class(resync_master()),
    c("retained", "removed_from_zotero", "retracted", "moved_out_flagged", "removed_from_zotero", "not_included", "new_unscreened")
  )
})

test_that("drop_gold_affected drops removed/retracted records only and does not refill", {
  g <- drop_gold_affected(data.frame(id = 1:4, key = letters[1:4]), resync_master())
  expect_equal(g$kept$id, c(1, 4))
  expect_equal(g$kept$zotero_flag, c("", "moved_out_of_export_collections_kept"))
  expect_equal(g$dropped$id, c(2, 3))
  expect_match(g$dropped$drop_reason[2], "retracted")
})

test_that("identification_route tags only new Zotero items as citation chasing", {
  expect_equal(
    identification_route(resync_master()),
    c(rep("zotero_import", 6), "citation_chasing")
  )
})
