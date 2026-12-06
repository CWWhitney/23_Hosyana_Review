#' Detect keyword families in texts
#'
#' Same rule as `detect_methods_hierarchical()` in the report: lower-case,
#' word-boundary match of any keyword.
#'
#' @param text Character vector of texts.
#' @param kw Named list of keyword vectors, e.g. from [load_keyword_families()].
#'
#' @return Logical matrix (rows = texts, columns = families).
#' @family label sources
#' @export
#' @examples
#' detect_families("a bayesian network", list(M03 = c("bayesian"), M04 = c("mcda")))
detect_families <- function(text, kw) {
  t <- tolower(ifelse(is.na(text), "", text))
  out <- sapply(kw, function(k) {
    pat <- paste0("\\b(", paste(stringr::str_escape(k), collapse = "|"), ")\\b")
    stringr::str_detect(t, pat)
  })
  if (is.null(dim(out))) out <- matrix(out, nrow = 1, dimnames = list(NULL, names(kw)))
  out
}
