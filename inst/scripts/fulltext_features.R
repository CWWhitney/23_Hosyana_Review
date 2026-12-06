#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/fulltext_features.R
# Thin wrapper around hosyanaR::fulltext_features(); see ?hosyanaR::fulltext_features.
if (!requireNamespace("hosyanaR", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaR::fulltext_features()
