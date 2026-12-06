#' First-author surname from a bib author string ("Last, First and Last2, First2")
#'
#' @param a Character vector of bib author strings.
#' @return Normalised surname of the first author.
#' @noRd
first_surname <- function(a) {
  a |>
    str_split(" and ") |>
    map_chr(1) |>
    str_remove(",.*$") |>
    norm_text()
}
