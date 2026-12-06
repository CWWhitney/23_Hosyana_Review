#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/fulltext_features.R
# Thin wrapper around hosyanaReview::fulltext_features(); see ?hosyanaReview::fulltext_features.
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::fulltext_features()
