#!/usr/bin/env Rscript
# PRISMA flow as a Sankey diagram for the whole review.
# Usage (project root): Rscript inst/scripts/build_prisma_sankey.R
# Optional env vars: PRISMA_VERSION=v1 (original snapshot files; default v2), ZOTERO_SNAPSHOT_DATE=YYYY-MM-DD
# Output: figures/prisma_flow.png and figures/prisma_flow.pdf
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::build_prisma_sankey()
