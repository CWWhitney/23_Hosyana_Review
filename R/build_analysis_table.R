#' Build the unified analysis table
#'
#' @description
#' Unified analysis table: records + abstract (v2) + full-text features + flags.
#' Run after `recover_abstracts_merge()`. Output is documented in
#' `data/analysis/ANALYSIS_TABLE_README.md`. Join key: `id` (unique; `key` is checked
#' to agree). Left join from `records_enriched_v2.csv`, so one row per included
#' record (11,151).
#'
#' @param enriched_v2_file Included records with v2 DOIs and abstracts.
#' @param features_file Full-text features (`fulltext_features.csv`).
#' @param review_queue_file Abstracts human-review queue (`abstracts_review_queue.csv`).
#' @param out_file Output path for the analysis table.
#'
#' @return Invisibly, the analysis table (also written to `out_file`).
#' @export
build_analysis_table <- function(enriched_v2_file = here::here("data", "prisma", "records_enriched_v2.csv"),
                                 features_file = here::here("data", "fulltext", "fulltext_features.csv"),
                                 review_queue_file = here::here("data", "prisma", "abstracts_review_queue.csv"),
                                 out_file = here::here("data", "analysis", "analysis_table.csv")) {
  dir.create(dirname(out_file), showWarnings = FALSE)

  v2 <- read_csv(enriched_v2_file, show_col_types = FALSE)
  ft <- read_csv(features_file, show_col_types = FALSE)
  stopifnot(!anyDuplicated(ft$id), !anyDuplicated(v2$id), all(ft$id %in% v2$id))
  chk <- inner_join(select(ft, id, key), select(v2, id, key), by = "id", suffix = c("_ft", "_v2"))
  stopifnot(all(chk$key_ft == chk$key_v2))

  ft_cols <- setdiff(names(ft), c("id", "key"))
  names(ft)[match(ft_cols, names(ft))] <- paste0("ft_", ft_cols)

  tab <- v2 |>
    select(
      id, key, type, source_file, year, title, author, journal, doi_original, doi_final, doi_final_v2,
      crossref_status, abstract_final_v2, abstract_source_v2, abstract_confidence, text_status
    ) |>
    rename(abstract = abstract_final_v2, abstract_source = abstract_source_v2) |>
    left_join(select(ft, -key), by = "id") |>
    mutate(
      has_abstract = !is.na(abstract),
      has_fulltext_features = !is.na(ft_n_chars),
      in_review_queue = id %in% read_csv(review_queue_file, show_col_types = FALSE)$id,
      text_available_for_coding = has_abstract | has_fulltext_features
    )
  write_csv(tab, out_file)

  cat(
    "rows", nrow(tab), "| has_abstract", sum(tab$has_abstract), "| has features", sum(tab$has_fulltext_features),
    "| text available", sum(tab$text_available_for_coding), "| no text", sum(!tab$text_available_for_coding), "\n"
  )
  print(count(tab, has_abstract, has_fulltext_features))
  invisible(tab)
}
