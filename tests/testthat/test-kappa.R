test_that("cohen_kappa matches a hand calculation", {
  a <- c("include", "include", "exclude", "exclude")
  b <- c("include", "exclude", "exclude", "exclude")
  k <- cohen_kappa(a, b)
  # po = .75, pe = .5 * .25 + .5 * .75 = .5 -> kappa = .5
  expect_equal(unname(k[["kappa"]]), 0.5)
  expect_equal(unname(k[["agree"]]), 0.75)
  expect_equal(unname(k[["n"]]), 4)
})

test_that("cohen_kappa drops missing pairs and is 1 for identical labels", {
  a <- c("include", "exclude", NA, "unsure")
  k <- cohen_kappa(a, c("include", "exclude", "include", "unsure"))
  expect_equal(unname(k[["n"]]), 3)
  expect_equal(unname(k[["kappa"]]), 1)
})

test_that("fleiss_kappa is 1 for perfect agreement and drops incomplete rows", {
  m <- cbind(
    r1 = c("include", "exclude", "unsure", NA),
    r2 = c("include", "exclude", "unsure", "include"),
    r3 = c("include", "exclude", "unsure", "include")
  )
  k <- fleiss_kappa(m)
  expect_equal(unname(k[["n_records"]]), 3)
  expect_equal(unname(k[["kappa"]]), 1)
})

test_that("kappa_binary handles the degenerate all-same case", {
  expect_true(is.na(kappa_binary(c(1, 1, 1), c(1, 1, 1))))
  expect_equal(kappa_binary(c(1, 0, 1, 0), c(1, 0, 1, 0)), 1)
})
