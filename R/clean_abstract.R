#' Clean a recovered abstract
#'
#' Strips tags and a leading "Abstract" label and squishes whitespace.
#' Returns `NA` for missing input or text shorter than 50 characters.
#'
#' @param ab A single abstract string (or `NULL`/`NA`).
#'
#' @return Cleaned abstract or `NA_character_`.
#' @noRd
clean_abstract <- function(ab) {
  if (is.null(ab) || is.na(ab)) {
    return(NA_character_)
  }
  ab <- ab |>
    str_remove_all("<[^>]+>") |>
    str_remove("^\\s*Abstract[:.]?\\s*") |>
    str_squish()
  if (nchar(ab) < 50) NA_character_ else ab
}
