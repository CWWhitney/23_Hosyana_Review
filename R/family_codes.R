#' Codebook METHOD codes in index.Rmd family order
#'
#' @return Character vector of the 13 METHOD codes M01 to M13, in the order of
#'   the `method_categories` families in `index.Rmd`.
#' @family label sources
#' @export
#' @examples
#' family_codes()
family_codes <- function() {
  c(
    "M01_DA", "M02_PROBABILISTIC", "M03_BAYESIAN", "M04_MCDA", "M05_TREES", "M06_OPTIMIZATION",
    "M07_GAME", "M08_FUZZY", "M09_RDM", "M10_AI", "M11_REAL_OPTIONS", "M12_EXPERT", "M13_BEHAVIORAL"
  )
}
