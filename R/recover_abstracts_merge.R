#' Merge recovered abstracts -> NEW files only
#'
#' `records_enriched.csv` is never modified. Run after
#' [recover_abstracts_local()] and [recover_abstracts_api()].
#'
#' Output (all in `out_dir`):
#' * `abstracts_recovered.csv`: accepted recoveries (one row per record)
#' * `abstracts_review_queue.csv`: needs a human: weak matches + lead-text
#'   fallbacks
#' * `records_enriched_v2.csv`: `records_enriched.csv` + `*_v2` columns (see
#'   R/ANALYSIS_TABLE doc)
#' * `abstract_recovery_report.md`: before/after counts by route
#'
#' @param enriched_csv Path to `records_enriched.csv`.
#' @param local_csv Path to the local-route candidates.
#' @param api_csv Path to the API-route candidates.
#' @param features_csv Path to `fulltext_features.csv` (optional).
#' @param out_dir Directory for the output files.
#'
#' @return Invisibly, a list with `recovered`, `review_queue` and `v2`.
#' @family abstract recovery
#' @export
recover_abstracts_merge <- function(enriched_csv = here::here("data", "prisma", "records_enriched.csv"),
                                    local_csv = here::here("data", "prisma", "abstracts_local_candidates.csv"),
                                    api_csv = here::here("data", "prisma", "abstracts_api_candidates.csv"),
                                    features_csv = here::here("data", "fulltext", "fulltext_features.csv"),
                                    out_dir = here::here("data", "prisma")) {
  e <- read_csv(enriched_csv, show_col_types = FALSE)
  loc <- read_csv(local_csv, show_col_types = FALSE)
  api <- read_csv(api_csv, show_col_types = FALSE)
  miss <- e |> filter(is.na(abstract_final) | abstract_final == "")

  # ---- accepted: API (high) first, then local heading-based (medium)
  a_api <- api |>
    filter(verdict == "accept", !is.na(abstract)) |>
    arrange(desc(sim)) |>
    distinct(id, .keep_all = TRUE) |>
    transmute(id, key, abstract,
      abstract_source = route, match_confidence = "high",
      match_sim = sim, year_gap, author_ok, cand_doi
    )
  a_loc <- loc |>
    filter(source == "zotero_fulltext", !id %in% a_api$id) |>
    transmute(id, key, abstract,
      abstract_source = source, match_confidence = "medium",
      match_sim = NA_real_, year_gap = NA_real_, author_ok = NA, cand_doi = NA_character_
    )
  rec <- bind_rows(a_api, a_loc) |> filter(id %in% miss$id)
  write_csv(rec, file.path(out_dir, "abstracts_recovered.csv"))

  # ---- review queue
  q_api <- api |>
    filter(verdict == "review", !is.na(abstract), !id %in% rec$id) |>
    transmute(id, key,
      queue_reason = paste0("api_weak_match:", route), cand_title, cand_year, cand_authors,
      cand_doi, sim, year_gap, author_ok, abstract
    )
  q_loc <- loc |>
    filter(source == "zotero_fulltext_lead", !id %in% rec$id) |>
    transmute(id, key, queue_reason = "lead_text_no_abstract_heading", abstract)
  q <- bind_rows(q_api, q_loc) |>
    left_join(select(e, id, title, author, year, doi_final), by = "id") |>
    relocate(id, key, queue_reason, title, author, year, doi_final) |>
    mutate(decision = NA_character_) # human fills: accept / reject
  write_csv(q, file.path(out_dir, "abstracts_review_queue.csv"))

  # ---- v2 table
  ft <- if (file.exists(features_csv)) {
    read_csv(features_csv, show_col_types = FALSE, col_select = id)
  } else {
    tibble(id = integer())
  }
  v2 <- e |>
    left_join(
      select(rec,
        id,
        abstract_recovered = abstract, abstract_source_new = abstract_source,
        abstract_confidence_new = match_confidence, cand_doi
      ),
      by = "id"
    ) |>
    mutate(
      abstract_final_v2 = coalesce(abstract_final, abstract_recovered),
      abstract_source_v2 = ifelse(!is.na(abstract_final), abstract_source, abstract_source_new),
      abstract_confidence = case_when(
        !is.na(abstract_final) ~ "original_pipeline",
        !is.na(abstract_recovered) ~ abstract_confidence_new
      ),
      doi_final_v2 = coalesce(doi_final, ifelse(abstract_confidence_new %in% "high", cand_doi, NA_character_)),
      has_fulltext_features = id %in% ft$id,
      text_status = case_when(
        !is.na(abstract_final_v2) ~ "abstract",
        has_fulltext_features ~ "fulltext_only",
        id %in% q_loc$id ~ "lead_text_only_unreviewed",
        TRUE ~ "no_text"
      )
    ) |>
    select(-abstract_recovered, -abstract_source_new, -abstract_confidence_new, -cand_doi)
  write_csv(v2, file.path(out_dir, "records_enriched_v2.csv"))

  # ---- report
  by_route <- rec |> count(abstract_source, match_confidence)
  fmt <- \(d) paste(capture.output(print(as.data.frame(d), row.names = FALSE)), collapse = "\n")
  rep <- c(
    "# Abstract recovery report", "",
    sprintf("- Missing abstracts before: %d", nrow(miss)),
    sprintf("- Recovered (accepted): %d (high %d, medium %d)", nrow(rec), sum(rec$match_confidence == "high"), sum(rec$match_confidence == "medium")),
    sprintf("- Missing after: %d", nrow(miss) - nrow(rec)),
    sprintf("- In human review queue (not counted): %d", nrow(q)),
    sprintf(
      "- Of the remaining %d: with full-text features %d; lead-text only %d; no text at all %d",
      sum(v2$text_status != "abstract"), sum(v2$text_status == "fulltext_only"),
      sum(v2$text_status == "lead_text_only_unreviewed"), sum(v2$text_status == "no_text")
    ),
    sprintf("- Records with any text for coding (abstract or features): %d of %d", sum(v2$text_status %in% c("abstract", "fulltext_only")), nrow(v2)),
    "", "## Coverage by route", "```", fmt(by_route), "```",
    "", "## text_status", "```", fmt(count(v2, text_status)), "```"
  )
  writeLines(rep, file.path(out_dir, "abstract_recovery_report.md"))
  cat(rep, sep = "\n")
  invisible(list(recovered = rec, review_queue = q, v2 = v2))
}
