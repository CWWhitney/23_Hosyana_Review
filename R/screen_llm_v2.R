#' LLM title/abstract screener v2 (criteria_v2.md)
#'
#' @description
#' DRY RUN BY DEFAULT: no API call. A paid run happens only when
#' `confirm_paid == "yes"` and an API key is set (defaults read the
#' `CONFIRM_PAID` and `ANTHROPIC_API_KEY` environment variables). Results are
#' cached per record id (re-runs are free). Run the 300 sample first
#' (`sample = TRUE`) and check it with [calibration_report()].
#'
#' @param sample Restrict to the validation sample (default: `SCREEN_SAMPLE == "1"`).
#' @param model Model name (default: `SCREEN_MODEL` or claude-haiku-4-5-20251001).
#' @param confirm_paid Must be `"yes"` to send paid requests.
#' @param api_key Anthropic API key.
#' @param criteria_file Screening criteria markdown.
#' @param records_file Records CSV.
#' @param sample_key_file Validation sample key CSV.
#' @param cache_file RDS cache of per-record results.
#' @param out_file Output CSV (id, decision, reason, flags c1..c4).
#'
#' @return Invisibly, the results tibble, or the cost estimate on a dry run.
#' @export
screen_llm_v2 <- function(sample = Sys.getenv("SCREEN_SAMPLE") == "1",
                          model = Sys.getenv("SCREEN_MODEL", "claude-haiku-4-5-20251001"),
                          confirm_paid = Sys.getenv("CONFIRM_PAID"),
                          api_key = Sys.getenv("ANTHROPIC_API_KEY"),
                          criteria_file = here::here("data", "screening", "criteria_v2.md"),
                          records_file = here::here("data", "screening", "records_for_screening.csv"),
                          sample_key_file = here::here("data", "screening", "validation_sample_key.csv"),
                          cache_file = here::here("data", "screening", "llm_cache_v2.rds"),
                          out_file = here::here("data", "screening", "llm_screening_v2.csv")) {
  price_in <- 1.00
  price_out <- 5.00 # USD per million tokens (check current price list)
  criteria <- read_file(criteria_file)
  recs <- read_csv(records_file, show_col_types = FALSE)
  if (sample) {
    sample_ids <- read_csv(sample_key_file, show_col_types = FALSE)$id
    recs <- filter(recs, id %in% sample_ids)
  }
  abs_txt <- \(a) ifelse(is.na(a) | !nzchar(a), "[none]", str_trunc(a, 2500))
  make_prompt <- function(title, abstract) {
    paste0(
      "You screen records for a literature review. Use ONLY these criteria:\n\n", criteria,
      "\n\nRecord:\nTitle: ", title, "\nAbstract: ", abs_txt(abstract),
      "\n\nAnswer with JSON only: {\"c1\":\"y|n|?\",\"c2\":\"y|n|?\",\"c3\":\"y|n|?\",\"c4\":\"y|n|?\",",
      "\"decision\":\"include|exclude|unsure\",\"reason\":\"max 20 words\"}"
    )
  }

  cache <- if (file.exists(cache_file)) readRDS(cache_file) else list()
  todo <- filter(recs, !as.character(id) %in% names(cache))

  # cost estimate: ~4 characters per token
  tok_in <- (nchar(criteria) + nchar(todo$title) + nchar(abs_txt(todo$abstract)) + 350) / 4
  est <- tibble(records = nrow(todo), input_Mtok = sum(tok_in) / 1e6, output_Mtok = nrow(todo) * 90 / 1e6) |>
    mutate(
      usd_standard = input_Mtok * price_in + output_Mtok * price_out,
      usd_batch_api = usd_standard / 2
    )
  message("Model: ", model, " | records already cached: ", length(cache))
  print(as.data.frame(est), digits = 3)

  if (confirm_paid != "yes" || !nzchar(api_key)) {
    message("\nDRY RUN. Nothing sent. Set CONFIRM_PAID=yes and ANTHROPIC_API_KEY to run (costs money).")
    return(invisible(est))
  }

  screen_one <- function(title, abstract) {
    resp <- httr2::request("https://api.anthropic.com/v1/messages") |>
      httr2::req_headers(`x-api-key` = api_key, `anthropic-version` = "2023-06-01") |>
      httr2::req_body_json(list(
        model = model, max_tokens = 200,
        messages = list(list(role = "user", content = make_prompt(title, abstract)))
      )) |>
      httr2::req_retry(max_tries = 4) |>
      httr2::req_error(is_error = \(r) FALSE) |>
      httr2::req_perform()
    if (httr2::resp_status(resp) != 200) {
      return(NULL)
    }
    out <- tryCatch(
      jsonlite::fromJSON(str_extract(httr2::resp_body_json(resp)$content[[1]]$text, "(?s)\\{.*\\}")),
      error = \(e) NULL
    )
    if (is.null(out$decision) || !out$decision %in% c("include", "exclude", "unsure")) {
      return(NULL)
    }
    out
  }
  for (k in seq_len(nrow(todo))) {
    a <- screen_one(todo$title[k], todo$abstract[k])
    if (!is.null(a)) cache[[as.character(todo$id[k])]] <- a
    if (k %% 100 == 0) {
      saveRDS(cache, cache_file)
      message("  ", k, " / ", nrow(todo))
    }
  }
  saveRDS(cache, cache_file)
  res <- imap_dfr(cache, ~ tibble(
    id = as.integer(.y), decision = .x$decision, reason = .x$reason %||% "",
    c1 = .x$c1 %||% NA, c2 = .x$c2 %||% NA, c3 = .x$c3 %||% NA, c4 = .x$c4 %||% NA
  ))
  write_csv(res, out_file)
  print(count(res, decision))
  invisible(res)
}
