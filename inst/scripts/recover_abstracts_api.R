#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/recover_abstracts_api.R
# Thin wrapper around hosyanaReview::recover_abstracts_api(); see ?hosyanaReview::recover_abstracts_api.
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::recover_abstracts_api()
