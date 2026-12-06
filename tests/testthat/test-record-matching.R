test_that("norm_doi strips prefixes and blanks", {
  expect_equal(
    norm_doi(c("https://doi.org/10.1000/ABC", " 10.1000/abc ", "", "NA", NA, "http://dx.doi.org/10.1/x")),
    c("10.1000/abc", "10.1000/abc", NA, NA, NA, "10.1/x")
  )
})

test_that("norm_title removes markup and punctuation", {
  expect_equal(norm_title("A <i>Bayesian</i> Approach: {Decision} Analysis!"), "a bayesian approach decision analysis")
})
