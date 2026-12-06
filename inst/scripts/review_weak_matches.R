#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/review_weak_matches.R
# Thin wrapper around hosyanaR::review_weak_matches(); see ?hosyanaR::review_weak_matches.
if (!requireNamespace("hosyanaR", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaR::review_weak_matches()
