make_rmd <- function(dir) {
  f <- file.path(dir, "index.Rmd")
  fams <- paste(sprintf("  list(main_methods = 'kw%02d', subcategory_1 = 'sub%02d', subcategory_2 = 'x%02d', subcategory_3 = 'y%02d')", 1:13, 1:13, 1:13, 1:13), collapse = ",\n")
  writeLines(c("```{r method_categories}", paste0("method_categories <- list(\n", fams, "\n)"), "```"), f)
  f
}

test_that("load_keyword_families names the 13 families", {
  d <- withr::local_tempdir()
  kw <- load_keyword_families(make_rmd(d))
  expect_equal(names(kw), family_codes())
  expect_equal(unname(kw[["M03_BAYESIAN"]][1]), "kw03")
})

test_that("detect_families matches whole words case-insensitively", {
  kw <- list(M03 = "bayesian", M04 = c("mcda", "multi-criteria"))
  m <- detect_families(c("A Bayesian model", "bayesianism", "Multi-criteria", NA), kw)
  expect_equal(unname(m[, "M03"]), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(unname(m[, "M04"]), c(FALSE, FALSE, TRUE, FALSE))
})

test_that("label_keyword labels method and rule-based dimensions, skipping no-text records", {
  d <- withr::local_tempdir()
  rmd <- make_rmd(d)
  rules <- file.path(d, "rules.csv")
  writeLines(c("dimension,code_id,pattern", "DOMAIN,D01_HEALTH,health"), rules)
  at <- tibble::tibble(
    id = c(1, 2, 3), title = c("kw03 in health", "nothing", "kw01 health"),
    abstract = NA_character_, ft_methods_excerpt = NA_character_,
    text_available_for_coding = c(TRUE, TRUE, FALSE)
  )
  l <- label_keyword(at, rules = rules, rmd = rmd)
  expect_setequal(l$id, "1")
  expect_setequal(paste(l$dimension, l$code_id), c("METHOD M03_BAYESIAN", "DOMAIN D01_HEALTH"))
  expect_true(all(l$source == "keyword"))
})

test_that("resolve_labels keeps the highest-priority source per id x dimension", {
  l <- tibble::tibble(
    id = c("1", "1", "2", "3"), dimension = "METHOD",
    code_id = c("a", "b", "c", "d"), source = c("keyword", "gold", "keyword", "ai_precode")
  )
  r <- resolve_labels(l, c("gold", "keyword"))
  expect_setequal(paste(r$id, r$code_id), c("1 b", "2 c"))
})

test_that("is_provisional is FALSE only when every label is gold", {
  expect_true(is_provisional(data.frame(source = character())))
  expect_true(is_provisional(data.frame(source = c("gold", "keyword"))))
  expect_false(is_provisional(data.frame(source = "gold")))
})

test_that("read_gold_labels and read_ai_labels return empty tables when inputs are absent", {
  d <- withr::local_tempdir()
  expect_equal(nrow(read_gold_labels(file.path(d, "none.csv"))), 0)
  expect_equal(nrow(read_ai_labels(d)), 0)
})

test_that("compare_sources reports overlap between sources", {
  l <- tibble::tibble(
    id = "1", dimension = "METHOD", code_id = c("a", "b", "b"),
    source = c("keyword", "keyword", "ai_precode")
  )
  r <- compare_sources(l)
  expect_equal(c(r$both, r$only_a, r$only_b), c(1, 1, 0))
})
