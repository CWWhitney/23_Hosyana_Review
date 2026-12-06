#!/usr/bin/env Rscript
# DRY RUN ONLY: no API call, no key needed.
# Usage (from the project root): Rscript inst/scripts/llm_hybrid_dryrun.R [--n 400] [--frame] [--batch 20]
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
args <- commandArgs(trailingOnly = TRUE)
getarg <- function(f, d) {
  i <- match(f, args)
  if (is.na(i)) d else args[i + 1]
}
hosyanaReview::llm_hybrid_dryrun(
  n = if ("--n" %in% args) as.integer(getarg("--n", NULL)) else NULL,
  frame = "--frame" %in% args,
  batch = as.integer(getarg("--batch", 20))
)
