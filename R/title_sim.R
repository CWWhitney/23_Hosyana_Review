#' Title similarity (0-1)
#'
#' Crossref/OpenAlex often drop the subtitle, so if one normalised title is the
#' start of the other (at least 7 characters) the similarity is 1; otherwise
#' the Jaro-Winkler similarity of the normalised titles is returned. Missing or
#' empty titles give 0.
#'
#' @param a,b Single titles (character scalars).
#'
#' @return A number between 0 and 1.
#' @family record matching
#' @export
#' @examples
#' title_sim("Decision analysis: a primer", "Decision analysis")
title_sim <- function(a, b) {
  a <- norm_text(a)
  b <- norm_text(b)
  if (is.na(a) || is.na(b) || a == "" || b == "") {
    return(0)
  }
  if (min(nchar(a), nchar(b)) >= 7 && (startsWith(a, b) || startsWith(b, a))) {
    return(1)
  }
  stringdist::stringsim(a, b, "jw")
}
