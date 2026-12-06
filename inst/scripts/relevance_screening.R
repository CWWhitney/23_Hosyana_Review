#!/usr/bin/env Rscript
# Relevance screening on title + abstract. Run after enrich_records.R.
# Usage (project root):
#   Rscript inst/scripts/relevance_screening.R                               # parts 1-2 only
#   ANTHROPIC_API_KEY=<key> SCREEN_SAMPLE=1 Rscript inst/scripts/relevance_screening.R   # 300 sample only
#   ANTHROPIC_API_KEY=<key> Rscript inst/scripts/relevance_screening.R       # all records
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::relevance_screening()
