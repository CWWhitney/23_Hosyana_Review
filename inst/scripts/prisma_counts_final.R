#!/usr/bin/env Rscript
# Add the enrichment / Crossref check stage to the PRISMA counts.
# Run after prisma_pipeline.R and enrich_records.R.
# Usage (project root): Rscript inst/scripts/prisma_counts_final.R
# Output: data/prisma/prisma_counts_full.csv
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::prisma_counts_final()
