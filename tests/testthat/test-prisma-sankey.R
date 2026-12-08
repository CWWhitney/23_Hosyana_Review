test_that("Sankey flow in equals flow out for every node with both", {
  skip_if_not(file.exists(here::here("data", "prisma", "v2", "prisma_counts_full.csv")))
  r <- build_prisma_sankey(out_dir = NULL, snapshot_date = "test")
  both <- r$nodes[!is.na(r$nodes$n_in) & !is.na(r$nodes$n_out), ]
  expect_gt(nrow(both), 0)
  expect_equal(both$n_in, both$n_out)
  expect_s3_class(r$plot, "ggplot")
})

test_that("Sankey draws missing numbers as pending instead of failing", {
  d <- withr::local_tempdir()
  r <- build_prisma_sankey(
    prisma_dir = d, analysis_dir = d, gold_dir = d, bib_dir = d, out_dir = NULL, snapshot_date = "test"
  )
  expect_true(all(is.na(r$flows$n)))
})
