#' Empty long labels table
#'
#' @return Zero-row tibble with the labels-table columns.
#' @noRd
empty_labels <- function() {
  tibble(
    id = character(), dimension = character(), code_id = character(),
    source = character(), confidence = numeric()
  )
}
