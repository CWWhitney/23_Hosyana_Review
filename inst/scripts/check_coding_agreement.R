#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/check_coding_agreement.R
if (!requireNamespace("hosyanaR", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaR::check_coding_agreement()
