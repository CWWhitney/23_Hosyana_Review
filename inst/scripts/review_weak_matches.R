#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/review_weak_matches.R
# Thin wrapper around hosyanaReview::review_weak_matches(); see ?hosyanaReview::review_weak_matches.
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::review_weak_matches()
