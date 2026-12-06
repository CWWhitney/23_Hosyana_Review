#!/usr/bin/env Rscript
# Unified analysis table: records + abstract (v2) + full-text features + flags.
# Run after recover_abstracts_merge.R.
# Usage (project root): Rscript inst/scripts/build_analysis_table.R
# Output: data/analysis/analysis_table.csv
if (!requireNamespace("hosyanaR", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaR::build_analysis_table()
