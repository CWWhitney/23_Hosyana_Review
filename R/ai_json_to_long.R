#' AI pre-code JSON batches to long format
#'
#' Reads `raw_batch_*.json` (present / unclear lists) and returns labels in
#' coding_template long format. Everything not listed is 0. `coder_type` is
#' `"llm"`: these are never to be merged with human labels.
#'
#' @param dir Directory with `raw_batch_*.json`.
#' @param codebook Path to the codebook CSV.
#' @param coder_id Coder identifier written to the output.
#'
#' @return Data frame, one row per record x codebook code.
#' @family label sources
#' @export
ai_json_to_long <- function(dir = here::here("data", "gold", "ai_precoded"),
                            codebook = here::here("data", "codebook", "keeney_codebook.csv"),
                            coder_id = "AI_subagent") {
  cb <- readr::read_csv(codebook, show_col_types = FALSE)
  f <- list.files(dir, pattern = "^raw_batch_.*\\.json$", full.names = TRUE)
  recs <- unlist(lapply(f, jsonlite::fromJSON, simplifyVector = FALSE), recursive = FALSE)
  dplyr::bind_rows(lapply(recs, function(r) {
    p <- unlist(r$present)
    u <- unlist(r$unclear)
    data.frame(
      id = as.character(r$id), key = NA_character_, coder_id = coder_id, coder_type = "llm",
      dimension = cb$dimension, code_id = cb$code_id,
      value = ifelse(cb$code_id %in% u, "unclear", ifelse(cb$code_id %in% p, "1", "0")),
      confidence = as.character(r$confidence %||% NA), evidence_quote = NA_character_, notes = "AI pre-code (blind subagent), not a human label"
    )
  }))
}
