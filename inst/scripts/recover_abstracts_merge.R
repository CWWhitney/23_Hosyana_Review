#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/recover_abstracts_merge.R
# Thin wrapper around hosyanaReview::recover_abstracts_merge(); see ?hosyanaReview::recover_abstracts_merge.
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::recover_abstracts_merge()
