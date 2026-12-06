#!/usr/bin/env Rscript
# PRISMA-style process flow for the whole review.
# Usage (project root): Rscript inst/scripts/make_prisma_flow.R
# Optional env vars: PRISMA_VERSION=v1 (original snapshot files; default v2), ZOTERO_SNAPSHOT_DATE=YYYY-MM-DD
# Output: figures/prisma_flow.png and figures/prisma_flow.pdf
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::make_prisma_flow()
