#!/usr/bin/env Rscript
# Re-run the PRISMA pipeline on the re-synced Zotero data (records_master_v2.csv).
# Writes data/prisma/v2/, data/analysis/v2/, figures/v2/, data/gold/gold_sample_v2.csv; no paid calls.
# Usage (project root): Rscript inst/scripts/build_resync_v2.R && Rscript inst/scripts/build_prisma_sankey.R
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::build_resync_v2()
