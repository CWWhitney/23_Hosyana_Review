#' PRISMA counts with honest "included" logic and the full-text queue
#'
#' @description
#' Pure counting step behind [prisma_counts_screening()]. Combines the counts up to
#' removal with title/abstract screening and full-text decisions. "Included" is
#' reported only when T/A screening and full text are both complete; `NA` until then.
#' `prisma_counts_full.csv` is NOT changed: its "included" rows mean "retained".
#'
#' @param base Counts from [prisma_pipeline()] (identification -> dedup -> removal).
#' @param recs Records retained for screening (`records_for_screening.csv`), with
#'   columns `id`, `key`, `year`, `title`, `abstract`, `tag_read`.
#' @param llm T/A screening results with columns `id`, `decision`, `reason`. An empty
#'   tibble means T/A screening has not been done.
#' @param ft Full-text decisions with columns `id`, `decision` (include/exclude).
#'
#' @return A list with `counts` (tibble with `stage`, `item`, `n`, `source`) and
#'   `queue` (records sent to the full-text check and still undecided).
#' @family prisma
#' @export
prisma_screening_counts <- function(base, recs, llm = NULL, ft = NULL) {
  if (is.null(llm)) llm <- tibble(id = integer(), decision = character(), reason = character())
  if (is.null(ft)) ft <- tibble(id = integer(), decision = character())
  stopifnot(nrow(recs) == base$n[base$item == "TOTAL included"])

  d <- recs |>
    select(id, key, year, title, abstract, tag_read) |>
    left_join(select(llm, id, ta = decision, ta_reason = reason), by = "id") |>
    left_join(select(ft, id, ft = decision), by = "id")
  n_ta_done <- sum(!is.na(d$ta))
  screening_complete <- n_ta_done == nrow(d)

  queue <- filter(d, ta == "unsure", is.na(ft)) |>
    transmute(id, key, year, title, abstract, ta_reason, fulltext_decision = "", fulltext_notes = "")

  n_ft_pending <- nrow(queue)
  n_incl <- if (screening_complete && n_ft_pending == 0) sum(d$ta == "include" | d$ft == "include", na.rm = TRUE) else NA

  out <- bind_rows(
    base |> filter(stage != "included") |> select(stage, item, n, source),
    tribble(
      ~stage, ~item, ~n, ~source,
      "retained", "Retained after dedup and automatic rules (NOT included; not yet screened)", nrow(d), "records_for_screening.csv",
      "retained", "  of which read by hand before protocol ('read' tag)", sum(d$tag_read), "records_for_screening.csv",
      "ta_screening", "Screened on title/abstract (calibrated LLM v2)", n_ta_done, "llm_screening_v2.csv",
      "ta_screening", "Not yet screened", nrow(d) - n_ta_done, "llm_screening_v2.csv",
      "ta_screening", "T/A: include", sum(d$ta == "include", na.rm = TRUE), "llm_screening_v2.csv",
      "ta_screening", "T/A: exclude", sum(d$ta == "exclude", na.rm = TRUE), "llm_screening_v2.csv",
      "ta_screening", "T/A: unsure, sent to full-text check", sum(d$ta == "unsure", na.rm = TRUE), "llm_screening_v2.csv",
      "fulltext", "Full-text decided: include", sum(d$ft == "include", na.rm = TRUE), "fulltext_decisions.csv",
      "fulltext", "Full-text decided: exclude", sum(d$ft == "exclude", na.rm = TRUE), "fulltext_decisions.csv",
      "fulltext", "Full-text pending (data/screening/fulltext_queue.csv)", n_ft_pending, "fulltext_queue.csv",
      "included", "INCLUDED (reported only when T/A screening and full text are both complete; NA until then)", n_incl, "this script"
    )
  )
  list(counts = out, queue = queue)
}
