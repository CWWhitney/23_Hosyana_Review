#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/enrich_records.R
# Thin wrapper around hosyanaR::enrich_records(); see ?hosyanaR::enrich_records.
if (!requireNamespace("hosyanaR", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaR::enrich_records()
