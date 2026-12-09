#!/usr/bin/env Rscript
# Final Zotero re-sync (snapshot v3): diff vs v2, text for new attachments only, counts and tables.
# Reads a copy of ~/Zotero/zotero.sqlite (never writes Zotero); writes data/*/v3, figures/v3 only; no paid calls.
# Usage (project root): Rscript inst/scripts/build_resync_v3.R && PRISMA_VERSION=v3 Rscript inst/scripts/build_prisma_sankey.R
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::build_resync_v3()
