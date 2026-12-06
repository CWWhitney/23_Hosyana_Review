#' Normalise titles for matching
#'
#' Lower-cases, transliterates to ASCII, removes markup and LaTeX escapes and
#' collapses everything that is not a letter or digit into single spaces.
#'
#' @param x Character vector of titles.
#'
#' @return Character vector of normalised titles.
#' @family record matching
#' @export
#' @examples
#' norm_title("A <i>Bayesian</i> approach: {decision} analysis!")
norm_title <- function(x) {
  x <- tolower(iconv(as.character(x), to = "ASCII//TRANSLIT", sub = ""))
  x <- gsub("<[^>]+>|\\\\[a-z]+|[{}$]", " ", x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  trimws(gsub("\\s+", " ", x))
}
