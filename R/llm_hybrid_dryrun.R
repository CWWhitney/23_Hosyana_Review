#' Dry run of the hybrid-classifier LLM prompt
#'
#' @description
#' DRY RUN ONLY: builds the hybrid-classifier LLM prompt for the gold sample (or
#' the whole frame) and estimates tokens and cost. Makes NO API call and needs
#' no key. Prices are ASSUMED placeholders (USD per million tokens): check the
#' provider's current price list before relying on the estimate.
#'
#' @param n Number of records; `NULL` uses all records with an abstract.
#' @param frame Use the whole screening frame instead of the gold sample.
#' @param batch Records per API call.
#' @param frame_file Screening frame CSV.
#' @param sample_file Gold sample CSV.
#' @param codebook Codebook CSV.
#' @param prompt_file Prompt template (markdown).
#' @param out_file Where the example prompt is written.
#'
#' @return Invisibly, the cost-estimate tibble.
#' @export
llm_hybrid_dryrun <- function(n = NULL, frame = FALSE, batch = 20,
                              frame_file = here::here("data", "screening", "records_for_screening.csv"),
                              sample_file = here::here("data", "gold", "gold_sample.csv"),
                              codebook = here::here("data", "codebook", "keeney_codebook.csv"),
                              prompt_file = here::here("prompts", "llm_label_prompt.md"),
                              out_file = here::here("data", "gold", "llm_preds", "example_prompt_dryrun.txt")) {
  batch <- as.integer(batch)
  src <- if (frame) frame_file else sample_file
  d <- read_csv(src, show_col_types = FALSE) |> filter(!is.na(abstract))
  n <- if (frame || is.null(n)) nrow(d) else as.integer(n)
  d <- head(d, n)

  cb <- read_csv(codebook, show_col_types = FALSE)
  codebook_txt <- paste(sprintf("%s | %s | %s | include: %s | exclude: %s", cb$code_id, cb$label, cb$definition, cb$include_rule, cb$exclude_rule), collapse = "\n")
  tmpl <- paste(readLines(prompt_file), collapse = "\n")
  sys_prompt <- sub("\\{\\{CODEBOOK\\}\\}", gsub("\\\\", "\\\\\\\\", codebook_txt), sub("(?s)\n## User message.*$", "", tmpl, perl = TRUE))
  js <- function(x) vapply(x, jsonlite::toJSON, "", auto_unbox = TRUE)
  recs <- sprintf('{"id":%s,"year":%s,"title":%s,"abstract":%s}', d$id, d$year, js(d$title), js(d$abstract))
  est_tok <- function(chars) ceiling(chars / 4) # rough: 4 characters per token
  n_calls <- ceiling(n / batch)
  in_tok <- n_calls * est_tok(nchar(sys_prompt)) + est_tok(sum(nchar(recs)))
  out_tok <- n * 130 # ~130 output tokens per record (code lists + short quote)
  prices <- tibble::tribble(~model_tier, ~in_per_M, ~out_per_M, "small/fast (assumed)", 0.25, 1.25, "mid (assumed)", 3, 15, "large (assumed)", 15, 75)
  est <- prices |> mutate(
    records = n, calls = n_calls, input_tokens = in_tok, output_tokens = out_tok,
    usd = round(in_tok / 1e6 * in_per_M + out_tok / 1e6 * out_per_M, 2),
    usd_with_prompt_cache = round((est_tok(sum(nchar(recs))) + n_calls * est_tok(nchar(sys_prompt)) * 0.1) / 1e6 * in_per_M + out_tok / 1e6 * out_per_M, 2)
  )
  cat(sprintf("DRY RUN (no API call). Source: %s, %d records, batch %d -> %d calls\nSystem prompt: %d chars (~%d tokens)\n\n", src, n, batch, n_calls, nchar(sys_prompt), est_tok(nchar(sys_prompt))))
  print(est, width = 200)
  dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
  writeLines(c(sys_prompt, "\n--- first batch of records ---", head(strsplit(recs, "\n")[[1]], batch)), out_file)
  cat("\nExample prompt written to", out_file, "\n")
  invisible(est)
}
