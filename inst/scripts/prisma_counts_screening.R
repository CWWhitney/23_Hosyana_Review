#!/usr/bin/env Rscript
# PRISMA counts with honest "included" logic + full-text queue.
# Usage (project root): Rscript inst/scripts/prisma_counts_screening.R
# Writes: data/prisma/prisma_counts_screening.csv, data/screening/fulltext_queue.csv
if (!requireNamespace("hosyanaR", quietly = TRUE)) pkgload::load_all(here::here(), quiet = TRUE)
hosyanaR::prisma_counts_screening()
