#' Add the enrichment / Crossref check stage to the PRISMA counts (runner)
#'
#' @description
#' Run after [prisma_pipeline()] and `enrich_records()`. Reads the screening counts,
#' the enriched records and (if present) the weak-match decisions, adds the
#' enrichment / Crossref check stage with [prisma_counts_full()] and writes
#' `prisma_counts_full.csv`. No record is removed here. This stage only reports
#' checks.
#'
#' @param counts_file Screening counts (identification -> included).
#' @param enriched_file The included records with Crossref flags, DOIs and abstracts.
#' @param decisions_file Weak-match decisions from `review_weak_matches()`; skipped if
#'   the file does not exist.
#' @param out_file Output path for the full counts.
#'
#' @return Invisibly, the full counts tibble (also written to `out_file`).
#' @family prisma
#' @export
prisma_counts_final <- function(counts_file = here::here("data", "prisma", "prisma_counts.csv"),
                                enriched_file = here::here("data", "prisma", "records_enriched.csv"),
                                decisions_file = here::here("data", "prisma", "doi_review_decisions.csv"),
                                out_file = here::here("data", "prisma", "prisma_counts_full.csv")) {
  base <- read_csv(counts_file, show_col_types = FALSE)
  enr <- read_csv(enriched_file, show_col_types = FALSE)
  dec <- if (file.exists(decisions_file)) read_csv(decisions_file, show_col_types = FALSE) else NULL

  full <- prisma_counts_full(base, enr, dec)
  write_csv(full, out_file)
  print(full |> select(stage, item, n), n = Inf)
  invisible(full)
}
