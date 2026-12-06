#!/usr/bin/env Rscript
# DRY RUN BY DEFAULT: no API call. From the project root:
#   Rscript inst/scripts/screen_llm_v2.R                          # dry run: counts + cost estimate
#   SCREEN_SAMPLE=1 CONFIRM_PAID=yes ANTHROPIC_API_KEY=... Rscript inst/scripts/screen_llm_v2.R   # 300 sample
#   CONFIRM_PAID=yes ANTHROPIC_API_KEY=... Rscript inst/scripts/screen_llm_v2.R                   # all records
# Env vars SCREEN_MODEL, SCREEN_SAMPLE, CONFIRM_PAID, ANTHROPIC_API_KEY are the argument defaults.
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::screen_llm_v2()
