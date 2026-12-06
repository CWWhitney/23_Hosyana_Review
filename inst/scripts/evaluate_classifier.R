#!/usr/bin/env Rscript
# Usage (from the project root):
#   Rscript inst/scripts/evaluate_classifier.R --gold human [--llm-pred data/gold/llm_preds/llm_long.csv]
#   Rscript inst/scripts/evaluate_classifier.R --gold ai --synthetic-llm   # PIPELINE TEST ONLY
# Other flags: --boot 1000, --out <dir>
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
args <- commandArgs(trailingOnly = TRUE)
getarg <- function(f, d) {
  i <- match(f, args)
  if (is.na(i)) d else args[i + 1]
}
hosyanaReview::evaluate_classifier(
  gold = getarg("--gold", "ai"),
  boot = as.integer(getarg("--boot", 1000)),
  llm_pred = getarg("--llm-pred", NA),
  out = getarg("--out", NULL),
  synthetic_llm = "--synthetic-llm" %in% args
)
