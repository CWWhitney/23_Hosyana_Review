#!/usr/bin/env Rscript
# DRY RUN ONLY: builds the hybrid-classifier LLM prompt for the gold sample (or the
# whole frame) and estimates tokens and cost. Makes NO API call and needs no key.
# Usage: Rscript R/llm_hybrid_dryrun.R [--n 400] [--frame] [--batch 20]
# Prices below are ASSUMED placeholders (USD per million tokens): check the provider's
# current price list before relying on the estimate.
suppressPackageStartupMessages({library(dplyr); library(readr); library(jsonlite)})
args <- commandArgs(trailingOnly = TRUE)
getarg <- function(f, d) { i <- match(f, args); if (is.na(i)) d else args[i + 1] }
batch <- as.integer(getarg("--batch", 20))
src <- if ("--frame" %in% args) "data/screening/records_for_screening.csv" else "data/gold/gold_sample.csv"
d <- read_csv(src, show_col_types = FALSE) |> filter(!is.na(abstract))
n <- if ("--frame" %in% args) nrow(d) else as.integer(getarg("--n", nrow(d)))
d <- head(d, n)

cb <- read_csv("data/codebook/keeney_codebook.csv", show_col_types = FALSE)
codebook_txt <- paste(sprintf("%s | %s | %s | include: %s | exclude: %s", cb$code_id, cb$label, cb$definition, cb$include_rule, cb$exclude_rule), collapse = "\n")
tmpl <- paste(readLines("prompts/llm_label_prompt.md"), collapse = "\n")
sys_prompt <- sub("\\{\\{CODEBOOK\\}\\}", gsub("\\\\", "\\\\\\\\", codebook_txt), sub("(?s)\n## User message.*$", "", tmpl, perl = TRUE))
js <- function(x) vapply(x, toJSON, "", auto_unbox = TRUE)
recs <- sprintf('{"id":%s,"year":%s,"title":%s,"abstract":%s}', d$id, d$year, js(d$title), js(d$abstract))
est_tok <- function(chars) ceiling(chars / 4)            # rough: 4 characters per token
n_calls <- ceiling(n / batch)
in_tok <- n_calls * est_tok(nchar(sys_prompt)) + est_tok(sum(nchar(recs)))
out_tok <- n * 130                                        # ~130 output tokens per record (code lists + short quote)
prices <- tibble::tribble(~model_tier, ~in_per_M, ~out_per_M, "small/fast (assumed)", 0.25, 1.25, "mid (assumed)", 3, 15, "large (assumed)", 15, 75)
est <- prices |> mutate(records = n, calls = n_calls, input_tokens = in_tok, output_tokens = out_tok,
                        usd = round(in_tok / 1e6 * in_per_M + out_tok / 1e6 * out_per_M, 2),
                        usd_with_prompt_cache = round((est_tok(sum(nchar(recs))) + n_calls * est_tok(nchar(sys_prompt)) * 0.1) / 1e6 * in_per_M + out_tok / 1e6 * out_per_M, 2))
cat(sprintf("DRY RUN (no API call). Source: %s, %d records, batch %d -> %d calls\nSystem prompt: %d chars (~%d tokens)\n\n", src, n, batch, n_calls, nchar(sys_prompt), est_tok(nchar(sys_prompt))))
print(est, width = 200)
dir.create("data/gold/llm_preds", showWarnings = FALSE)
writeLines(c(sys_prompt, "\n--- first batch of records ---", head(strsplit(recs, "\n")[[1]], batch)), "data/gold/llm_preds/example_prompt_dryrun.txt")
cat("\nExample prompt written to data/gold/llm_preds/example_prompt_dryrun.txt\n")
