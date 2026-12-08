test_that("characterise_missing_text partitions the missing records and keeps scenarios consistent", {
  d <- withr::local_tempdir()
  rmd <- file.path(d, "index.Rmd")
  fams <- paste(sprintf("  list(main_methods = 'kw%02d', subcategory_1 = 'sub%02d', subcategory_2 = 'x%02d', subcategory_3 = 'y%02d')", 1:13, 1:13, 1:13, 1:13), collapse = ",\n")
  writeLines(c("```{r method_categories}", paste0("method_categories <- list(\n", fams, "\n)"), "```"), rmd)
  rules <- file.path(d, "rules.csv")
  writeLines(c("dimension,code_id,pattern", "STAGE,S3_UNCERTAINTY,uncertain"), rules)
  n <- 120
  set.seed(1)
  at <- tibble::tibble(
    id = seq_len(n),
    type = rep(c("article", "book", "incollection", "techreport"), length.out = n),
    year = rep(c(1995, 2005, 2015), length.out = n),
    journal = "J", crossref_status = "verified",
    doi_final_v2 = ifelse(seq_len(n) %% 3 == 0, NA, "10.1/x"),
    title = ifelse(seq_len(n) %% 2 == 0, "kw01 uncertain", "other"),
    abstract = NA_character_, ft_methods_excerpt = NA_character_,
    text_status = ifelse(seq_len(n) %% 10 == 0, "lead_text_only_unreviewed", "abstract"),
    text_available_for_coding = seq_len(n) %% 4 != 0 & seq_len(n) %% 10 != 0
  )
  csv <- file.path(d, "at.csv")
  readr::write_csv(at, csv)
  r <- characterise_missing_text(csv, file.path(d, "none.csv"), file.path(d, "none.csv"), rules, rmd, out_dir = d, min_level = 5)
  expect_equal(sum(r$subgroups$n), sum(!at$text_available_for_coding))
  expect_true(all(c("missing_text_subgroups.csv", "missing_text_bias_tests.csv", "missing_text_sensitivity_cells.csv") %in% list.files(d)))
  expect_true(all(c("not_attempted", "result") %in% r$protocol$status))
  s <- r$summary
  expect_equal(s$max_abs_share_diff_pp[s$scenario == "proportional"], 0)
  expect_equal(s$n_records_in_denominator[s$scenario == "observed"], sum(at$text_available_for_coding))
  expect_true(all(r$cells$n_reweighted >= 0))
})
