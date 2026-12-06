#' Validated gold labels
#'
#' Contract: `data/gold/gold_labels.csv` in coding_template format (`id`,
#' `dimension`, `code_id`, `value` in 0/1) after adjudication. Empty until the
#' gold sample is coded.
#'
#' @param path Path to the gold labels CSV.
#'
#' @return Labels tibble with `source = "gold"` (zero rows if the file is absent).
#' @family label sources
#' @export
read_gold_labels <- function(path = here::here("data", "gold", "gold_labels.csv")) {
  if (!file.exists(path)) {
    return(empty_labels())
  }
  read_csv(path, show_col_types = FALSE, col_types = cols(.default = "c")) |>
    filter(value == "1", dimension %in% c("METHOD", "STAGE", "DOMAIN")) |>
    transmute(id, dimension, code_id, source = "gold", confidence = NA_real_)
}
