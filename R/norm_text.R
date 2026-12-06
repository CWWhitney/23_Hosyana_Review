#' Normalise free text for title/author comparison
#'
#' Lower-cases and removes HTML tags and entities and LaTeX commands, then
#' collapses everything that is not a letter or digit into single spaces.
#' Both sides of a comparison are cleaned the same way (Crossref double-encodes
#' entities, BibTeX carries LaTeX markup).
#'
#' @param x Character vector.
#' @return Character vector of normalised text.
#' @noRd
norm_text <- function(x) {
  x |>
    str_replace_all("&amp;", "&") |>
    str_replace_all("&lt;", "<") |>
    str_replace_all("&gt;", ">") |>
    str_remove_all("<[^>]+>") |>
    str_remove_all("&[a-z]+;") |>
    str_remove_all("\\\\(textsc|textit|textbf|textrm|texttt|text|emph|mathrm|mathit)") |>
    tolower() |>
    str_replace_all("[^a-z0-9]+", " ") |>
    str_squish()
}
