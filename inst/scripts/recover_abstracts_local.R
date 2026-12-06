#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/recover_abstracts_local.R
# Thin wrapper around hosyanaR::recover_abstracts_local(); see ?hosyanaR::recover_abstracts_local.
if (!requireNamespace("hosyanaR", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaR::recover_abstracts_local()
