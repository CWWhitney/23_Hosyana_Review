#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/human_agreement.R
if (!requireNamespace("hosyanaR", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaR::human_agreement()
