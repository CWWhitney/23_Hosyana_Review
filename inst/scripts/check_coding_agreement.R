#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/check_coding_agreement.R
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::check_coding_agreement()
