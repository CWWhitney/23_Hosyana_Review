#!/usr/bin/env Rscript
# Usage (from the project root):
#   Rscript inst/scripts/make_gold_sample.R [--seed 20261205] [--n 400] [--frame-ids path/to/ids.csv]
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
args <- commandArgs(trailingOnly = TRUE)
getarg <- function(f, d) {
  i <- match(f, args)
  if (is.na(i)) d else args[i + 1]
}
hosyanaReview::make_gold_sample(
  seed = as.integer(getarg("--seed", 20261205)),
  n_target = as.integer(getarg("--n", 400)),
  frame_ids = getarg("--frame-ids", NA)
)
