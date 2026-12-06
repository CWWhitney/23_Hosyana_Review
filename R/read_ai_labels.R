#' AI pre-code labels
#'
#' Blind-subagent pre-codes for the 400-record gold sample, as a labels table.
#' These are not human labels and are not used in the headline outputs.
#'
#' @param dir Directory with `raw_batch_*.json`.
#'
#' @return Labels tibble with `source = "ai_precode"` (zero rows if no batches).
#' @family label sources
#' @export
read_ai_labels <- function(dir = here::here("data", "gold", "ai_precoded")) {
  if (!length(list.files(dir, "^raw_batch_.*json$"))) {
    return(empty_labels())
  }
  ai_json_to_long(dir) |>
    filter(value == "1", dimension %in% c("METHOD", "STAGE", "DOMAIN")) |>
    transmute(id, dimension, code_id, source = "ai_precode", confidence = suppressWarnings(as.numeric(confidence)))
}
