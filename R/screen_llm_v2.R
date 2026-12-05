# ============================================================
# LLM title/abstract screener v2 (criteria_v2.md).  DRY RUN BY DEFAULT: no API call.
#   Rscript R/screen_llm_v2.R                          # dry run: counts + cost estimate
#   SCREEN_SAMPLE=1 CONFIRM_PAID=yes ANTHROPIC_API_KEY=... Rscript R/screen_llm_v2.R   # 300 sample
#   CONFIRM_PAID=yes ANTHROPIC_API_KEY=... Rscript R/screen_llm_v2.R                   # all records
# Cached per record id in data/screening/llm_cache_v2.rds (re-runs are free).
# Output: data/screening/llm_screening_v2.csv  (id, decision, reason, flags c1..c4)
# Run the 300 sample first and check it with R/calibration_report.R before the full run.
# ============================================================
suppressMessages({library(dplyr); library(readr); library(stringr); library(purrr); library(tibble)})

model    <- Sys.getenv("SCREEN_MODEL", "claude-haiku-4-5-20251001")
price_in <- 1.00; price_out <- 5.00          # USD per million tokens (check current price list)
criteria <- read_file("data/screening/criteria_v2.md")
recs     <- read_csv("data/screening/records_for_screening.csv", show_col_types = FALSE)
if (Sys.getenv("SCREEN_SAMPLE") == "1") {
  sample_ids <- read_csv("data/screening/validation_sample_key.csv", show_col_types = FALSE)$id
  recs <- filter(recs, id %in% sample_ids)
}
abs_txt <- \(a) ifelse(is.na(a) | !nzchar(a), "[none]", str_trunc(a, 2500))
make_prompt <- function(title, abstract) paste0(
  "You screen records for a literature review. Use ONLY these criteria:\n\n", criteria,
  "\n\nRecord:\nTitle: ", title, "\nAbstract: ", abs_txt(abstract),
  "\n\nAnswer with JSON only: {\"c1\":\"y|n|?\",\"c2\":\"y|n|?\",\"c3\":\"y|n|?\",\"c4\":\"y|n|?\",",
  "\"decision\":\"include|exclude|unsure\",\"reason\":\"max 20 words\"}")

cache_f <- "data/screening/llm_cache_v2.rds"
cache   <- if (file.exists(cache_f)) readRDS(cache_f) else list()
todo    <- filter(recs, !as.character(id) %in% names(cache))

# cost estimate: ~4 characters per token
tok_in  <- (nchar(criteria) + nchar(todo$title) + nchar(abs_txt(todo$abstract)) + 350) / 4
est     <- tibble(records = nrow(todo), input_Mtok = sum(tok_in) / 1e6, output_Mtok = nrow(todo) * 90 / 1e6) |>
  mutate(usd_standard = input_Mtok * price_in + output_Mtok * price_out,
         usd_batch_api = usd_standard / 2)
message("Model: ", model, " | records already cached: ", length(cache))
print(as.data.frame(est), digits = 3)

if (Sys.getenv("CONFIRM_PAID") != "yes" || !nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
  message("\nDRY RUN. Nothing sent. Set CONFIRM_PAID=yes and ANTHROPIC_API_KEY to run (costs money).")
  quit(save = "no")
}

library(httr2); library(jsonlite)
api_key <- Sys.getenv("ANTHROPIC_API_KEY")
screen_one <- function(title, abstract) {
  resp <- request("https://api.anthropic.com/v1/messages") |>
    req_headers(`x-api-key` = api_key, `anthropic-version` = "2023-06-01") |>
    req_body_json(list(model = model, max_tokens = 200,
                       messages = list(list(role = "user", content = make_prompt(title, abstract))))) |>
    req_retry(max_tries = 4) |> req_error(is_error = \(r) FALSE) |> req_perform()
  if (resp_status(resp) != 200) return(NULL)
  out <- tryCatch(fromJSON(str_extract(resp_body_json(resp)$content[[1]]$text, "(?s)\\{.*\\}")),
                  error = \(e) NULL)
  if (is.null(out$decision) || !out$decision %in% c("include", "exclude", "unsure")) return(NULL)
  out
}
for (k in seq_len(nrow(todo))) {
  a <- screen_one(todo$title[k], todo$abstract[k])
  if (!is.null(a)) cache[[as.character(todo$id[k])]] <- a
  if (k %% 100 == 0) { saveRDS(cache, cache_f); message("  ", k, " / ", nrow(todo)) }
}
saveRDS(cache, cache_f)
res <- imap_dfr(cache, ~ tibble(id = as.integer(.y), decision = .x$decision, reason = .x$reason %||% "",
                                c1 = .x$c1 %||% NA, c2 = .x$c2 %||% NA, c3 = .x$c3 %||% NA, c4 = .x$c4 %||% NA))
write_csv(res, "data/screening/llm_screening_v2.csv")
print(count(res, decision))
