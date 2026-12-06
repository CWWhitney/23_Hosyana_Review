#' Calibration report: human coders vs each other and vs the LLM screener
#'
#' @description
#' Workflow: (1) `check_coding_agreement()` reads returned sheets and writes
#' `human_labels.csv`; (2) `screen_llm_v2()` on the sample writes
#' `llm_screening_v2.csv`; (3) this report. If the sheets are still blank it
#' says so and stops.
#'
#' Target (see docs/screening/protocol.md): Fleiss kappa among humans >= 0.70
#' AND LLM-vs-human-consensus kappa >= 0.70 AND recall of human 'include' >=
#' 0.95 when LLM 'unsure' counts as passed to full text.
#'
#' @param sheets_dir Directory with the coder xlsx sheets.
#' @param spot_check_dir Directory with the spot-check xlsx sheets.
#' @param human_labels CSV written by [check_coding_agreement()].
#' @param llm_file CSV with LLM v2 screening decisions.
#' @param key_file CSV mapping `sample_no` to record `id`.
#'
#' @return Invisibly, a list with the sheet fill status (`fill`), and when
#'   available `fleiss`, `cohen` and the joined table `x`.
#' @family agreement
#' @export
calibration_report <- function(sheets_dir = here::here("data", "screening", "coder_sheets"),
                               spot_check_dir = here::here("data", "screening", "spot_check"),
                               human_labels = here::here("data", "screening", "human_labels.csv"),
                               llm_file = here::here("data", "screening", "llm_screening_v2.csv"),
                               key_file = here::here("data", "screening", "validation_sample_key.csv")) {
  lv <- c("include", "exclude", "unsure")

  # 1. are the sheets filled in?
  files <- c(
    list.files(sheets_dir, "xlsx$", full.names = TRUE),
    list.files(spot_check_dir, "xlsx$", full.names = TRUE)
  )
  fill <- map_dfr(files, function(f) {
    d <- readxl::read_excel(f, sheet = 1)
    cols <- intersect(c("label", "C1 research", "C2 decision", "C3 uncertainty", "C4 method"), names(d))
    tibble(file = basename(f), rows = nrow(d), filled_cells = sum(!is.na(d[, cols])))
  })
  cat("Sheet fill status\n")
  print(as.data.frame(fill))
  res <- list(fill = fill)
  if (sum(fill$filled_cells[grepl("^coder_", fill$file)]) == 0) {
    cat(
      "\nNo human labels yet: no human kappa can be computed. Circulate the sheets",
      "(docs/screening/coder_instructions.md).\n"
    )
    return(invisible(res))
  }

  # 2. agreement
  h <- read_csv(human_labels, show_col_types = FALSE)
  coders <- setdiff(names(h), c("sample_no", "consensus"))
  res$fleiss <- fleiss_kappa(as.matrix(h[, coders]), lv)
  cat("\nFleiss kappa, humans:\n")
  print(res$fleiss)

  # 3. vs LLM
  if (!file.exists(llm_file)) {
    cat("\nNo LLM v2 results yet.\n")
    return(invisible(res))
  }
  key <- read_csv(key_file, show_col_types = FALSE) |> select(sample_no, id)
  x <- h |>
    left_join(key, by = "sample_no") |>
    left_join(read_csv(llm_file, show_col_types = FALSE), by = "id") |>
    filter(consensus %in% lv, decision %in% lv)
  cat("\nConfusion, human consensus (rows) x LLM v2 (cols):\n")
  print(table(x$consensus, x$decision))
  res$cohen <- cohen_kappa(x$consensus, x$decision, lv)[["kappa"]]
  cat("Cohen kappa LLM vs consensus:", res$cohen, "\n")
  inc <- filter(x, consensus == "include")
  cat(
    "Recall of human include, include only:", round(mean(inc$decision == "include"), 3),
    "| include+unsure:", round(mean(inc$decision != "exclude"), 3), "\n"
  )
  cat("LLM unsure share:", round(mean(x$decision == "unsure"), 3), "\n")
  cat("\nDisagreements to discuss (criteria ambiguity):\n")
  print(count(filter(x, consensus != decision), consensus, decision))
  res$x <- x
  invisible(res)
}
