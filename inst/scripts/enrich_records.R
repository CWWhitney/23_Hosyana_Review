#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/enrich_records.R
# Thin wrapper around hosyanaReview::enrich_records(); see ?hosyanaReview::enrich_records.
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::enrich_records()
