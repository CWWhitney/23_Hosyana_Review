#' Count distinct papers per cell
#'
#' @param ex Output of [expand_records()].
#' @param by Character vector of dimensions (any pair or triple of `method`,
#'   `stage`, `domain`).
#'
#' @return Tibble with the `by` columns and `n`.
#' @family matrix outputs
#' @export
count_cells <- function(ex, by) {
  ex |>
    distinct(across(all_of(c("id", by)))) |>
    count(across(all_of(by)), name = "n")
}
