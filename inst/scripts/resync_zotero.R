#!/usr/bin/env Rscript
# Compare the records snapshot with the live Zotero library (read-only).
# Usage (project root): Rscript inst/scripts/resync_zotero.R
# Optional env var: ZOTERO_SQLITE (default ~/Zotero/zotero.sqlite)
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::resync_zotero()
