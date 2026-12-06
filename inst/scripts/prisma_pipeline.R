#!/usr/bin/env Rscript
# PRISMA pipeline: raw Zotero .bib -> one reconciled count.
# Usage (project root): Rscript inst/scripts/prisma_pipeline.R
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::prisma_pipeline()
