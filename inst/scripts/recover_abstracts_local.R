#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/recover_abstracts_local.R
# Thin wrapper around hosyanaReview::recover_abstracts_local(); see ?hosyanaReview::recover_abstracts_local.
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::recover_abstracts_local()
