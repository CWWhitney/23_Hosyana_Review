#' Route 1: abstracts from Zotero's extracted full text (local, free, no API)
#'
#' Output: `abstracts_local_candidates.csv` with columns id, key, abstract,
#' source, confidence, ft_chars, note.
#' * source `"zotero_fulltext"`: text after an 'Abstract'/'Summary' heading,
#'   title words found in text.
#' * source `"zotero_fulltext_lead"`: no heading, first 1800 chars. FLAG ONLY,
#'   never merged as an abstract.
#'
#' Uses the abstract-from-text logic of [ft_abstract_for_record()]
#' (wrong-attachment and contents-list checks included).
#'
#' @param enriched_csv Path to `records_enriched.csv`.
#' @param records_rds Path to `records_full.rds`.
#' @param out_csv Output path of the candidates file.
#'
#' @return Invisibly, the candidates tibble.
#' @family abstract recovery
#' @export
recover_abstracts_local <- function(enriched_csv = here::here("data", "prisma", "records_enriched.csv"),
                                    records_rds = here::here("data", "prisma", "records_full.rds"),
                                    out_csv = here::here("data", "prisma", "abstracts_local_candidates.csv")) {
  m <- load_missing(enriched_csv, records_rds)
  m$ft <- map_chr(m$file, ft_file_for_record)
  todo <- m |> filter(!is.na(ft))
  message("Zotero text files to read: ", nrow(todo))

  res <- map2_dfr(todo$ft, todo$title, local_ft_candidate)
  out <- bind_cols(todo[, c("id", "key")], res) |>
    mutate(confidence = case_when(
      source == "zotero_fulltext" ~ "medium",
      source == "zotero_fulltext_lead" ~ "low", TRUE ~ NA_character_
    ))

  write_csv(out, out_csv)
  cat("\nBy source:\n")
  print(count(out, source, confidence, note))
  invisible(out)
}

#' One record's local full-text candidate
#' @noRd
local_ft_candidate <- function(f, title) {
  txt <- read_ft_text(f)
  n <- nchar(txt)
  if (n < 300) {
    return(tibble(abstract = NA_character_, source = NA_character_, ft_chars = n, note = "text_too_short"))
  }
  if (!title_in_text(title, txt)) {
    return(tibble(abstract = NA_character_, source = NA_character_, ft_chars = n, note = "title_not_in_text_wrong_attachment"))
  }
  a <- abstract_from_text(txt, title)
  tibble(abstract = a$abstract, source = a$source, ft_chars = n, note = NA_character_)
}
