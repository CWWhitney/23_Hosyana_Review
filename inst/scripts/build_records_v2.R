#!/usr/bin/env Rscript
# Build records_master_v2.csv from the snapshot + Zotero re-sync + retraction check.
# Run after resync_zotero.R and check_retractions.R.
# Usage (project root): Rscript inst/scripts/build_records_v2.R
# Optional env vars: ZOTERO_SQLITE, CROSSREF_MAILTO
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::build_records_v2()
