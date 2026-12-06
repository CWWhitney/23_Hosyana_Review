#!/usr/bin/env Rscript
# Usage (from the project root): Rscript inst/scripts/calibration_report.R
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::calibration_report()
