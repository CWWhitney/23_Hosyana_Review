#' Normalise DOIs for matching
#'
#' Lower-cases, trims, strips a `doi.org` URL prefix and turns empty or `"na"`
#' values into `NA`.
#'
#' @param x Character vector of DOIs (or DOI URLs).
#'
#' @return Character vector of bare lower-case DOIs.
#' @family record matching
#' @export
#' @examples
#' norm_doi(c("https://doi.org/10.1000/ABC", " 10.1000/abc ", "", NA))
norm_doi <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub("^(https?://)?(dx\\.)?doi\\.org/", "", x)
  x[is.na(x) | x %in% c("", "na")] <- NA
  x
}
