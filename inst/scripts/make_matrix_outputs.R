#!/usr/bin/env Rscript
# Builds the method x stage x domain matrix figures and tables (labels: gold > keyword).
# Usage (project root): Rscript inst/scripts/make_matrix_outputs.R
# Outputs: figures/matrix_*.{pdf,png,html}, data/analysis/matrix_*.csv
# (all PROVISIONAL unless every label is gold)
# Uses the installed hosyanaReview package, or loads it from the working tree.
if (!requireNamespace("hosyanaReview", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaReview::make_matrix_outputs()
