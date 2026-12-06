#' PRISMA counts with honest "included" logic and the full-text queue (runner)
#'
#' @description
#' Reads the counts up to removal, the records retained for screening, the optional
#' T/A screening results (absent = T/A screening not done) and optional full-text
#' decisions; computes the counts with [prisma_screening_counts()] and writes them
#' with the full-text queue. `prisma_counts_full.csv` is NOT changed. Its "included"
#' rows mean "retained".
#'
#' @param counts_file Counts up to removal (`prisma_counts.csv`).
#' @param records_file Records retained for screening (`records_for_screening.csv`).
#' @param llm_file Optional T/A screening results (`llm_screening_v2.csv`).
#' @param fulltext_file Optional full-text decisions (columns `id`, `decision`).
#' @param out_file Output path for the screening counts.
#' @param queue_file Output path for the full-text queue.
#'
#' @return Invisibly, the screening counts tibble (also written to `out_file`).
#' @family prisma
#' @export
prisma_counts_screening <- function(counts_file = here::here("data", "prisma", "prisma_counts.csv"),
                                    records_file = here::here("data", "screening", "records_for_screening.csv"),
                                    llm_file = here::here("data", "screening", "llm_screening_v2.csv"),
                                    fulltext_file = here::here("data", "screening", "fulltext_decisions.csv"),
                                    out_file = here::here("data", "prisma", "prisma_counts_screening.csv"),
                                    queue_file = here::here("data", "screening", "fulltext_queue.csv")) {
  base <- read_csv(counts_file, show_col_types = FALSE)
  recs <- read_csv(records_file, show_col_types = FALSE)
  llm <- if (file.exists(llm_file)) read_csv(llm_file, show_col_types = FALSE) else NULL
  ft <- if (file.exists(fulltext_file)) read_csv(fulltext_file, show_col_types = FALSE) else NULL

  res <- prisma_screening_counts(base, recs, llm, ft)
  write_csv(res$queue, queue_file)
  out <- res$counts
  write_csv(out, out_file)
  print(as.data.frame(select(out, stage, item, n)[out$stage %in% c("retained", "ta_screening", "fulltext", "included"), ]))
  invisible(out)
}
