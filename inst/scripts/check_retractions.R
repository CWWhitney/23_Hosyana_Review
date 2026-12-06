#!/usr/bin/env Rscript
# Retraction check for included snapshot records and live Zotero items.
# Needs resync_zotero.R to have been run. Output: data/prisma/retractions_flagged.csv
# Usage (project root): Rscript inst/scripts/check_retractions.R   (CROSSREF_MAILTO env var optional)
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::check_retractions()
