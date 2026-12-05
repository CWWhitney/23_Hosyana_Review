#!/usr/bin/env Rscript
# ============================================================
# Stratified gold sample for Keeney-codebook coding
#
# Usage:  Rscript R/make_gold_sample.R [--seed 20261205] [--n 400]
#                                      [--frame-ids path/to/ids.csv]
# Re-draw after screening: pass --frame-ids with a CSV that has an `id`
# column (records that PASSED the final screening). The frame is then
# intersected with "has abstract". Existing pipeline files are only read.
#
# Frame (default): retained records WITH an abstract
#   data/screening/records_for_screening.csv  (11,151 retained; has_abstract)
# Strata: cell = keyword family (rarest-first) x relevance stratum.
#   Decade is balanced inside each cell by systematic sampling after
#   sorting on year (so decade is proportional, not a cell dimension).
# Weights: w = N_cell / n_cell (design weight, sums to frame size).
#
# Outputs (data/gold/):
#   gold_sample.csv            sample + strata + weights (NO keyword hits)
#   keyword_hits.csv           keyword family hits per sampled record (private;
#                              never show to coders: used only as classifier input)
#   strata_allocation.csv      N, n, weight per cell
#   sample_size_table.csv      CI half-widths for precision/recall
#   frame_summary.txt          frame counts and seed
# ============================================================
suppressPackageStartupMessages({library(dplyr); library(stringr); library(readr); library(tidyr)})

args <- commandArgs(trailingOnly = TRUE)
getarg <- function(flag, default) { i <- match(flag, args); if (is.na(i)) default else args[i + 1] }
SEED <- as.integer(getarg("--seed", 20261205)); N_TARGET <- as.integer(getarg("--n", 400))
FRAME_IDS <- getarg("--frame-ids", NA)
FLOOR_PER_FAMILY <- 26      # minimum sampled records per keyword stratum
REL_SHARE <- c(A_high_med = 0.45, B_low = 0.35, C_none = 0.20)  # target split inside a family stratum
dir.create("data/gold", showWarnings = FALSE, recursive = TRUE)

# --- 13 keyword families, read straight from index.Rmd (single source of truth)
source("R/gold_utils.R")
kw <- load_keyword_families()

# --- frame
rec <- read_csv("data/screening/records_for_screening.csv", show_col_types = FALSE)
n_retained <- nrow(rec)
if (!is.na(FRAME_IDS)) rec <- semi_join(rec, read_csv(FRAME_IDS, show_col_types = FALSE), by = "id")
n_in_scope <- nrow(rec)
n_no_abs <- sum(!rec$has_abstract)
frame <- rec |> filter(has_abstract) |>
  mutate(decade = case_when(year < 2000 ~ "<=1999", year < 2010 ~ "2000s", year < 2020 ~ "2010s", TRUE ~ "2020s"),
         relevance = case_when(triage %in% c("high", "medium") ~ "A_high_med", triage == "low" ~ "B_low", TRUE ~ "C_none"))

# --- keyword detection on title + abstract
hits <- detect_families(paste(frame$title, frame$abstract), kw)
frame <- bind_cols(frame, as_tibble(hits))
fam_cols <- colnames(hits)
prev <- colSums(hits)                                   # frame prevalence per family
frame$n_families <- rowSums(hits)
# rarest-first stratum: the detected family with the lowest frame prevalence
frame$family_stratum <- apply(hits, 1, function(r) if (!any(r)) "none" else names(which.min(ifelse(r, prev[fam_cols], Inf))))
frame$cell <- paste(frame$family_stratum, frame$relevance, sep = "|")

# --- allocation
set.seed(SEED)
fam_N <- frame |> count(family_stratum, name = "N_f")
floors <- pmin(fam_N$N_f, ifelse(fam_N$family_stratum == "none", 40, FLOOR_PER_FAMILY))
extra <- N_TARGET - sum(floors)
alloc_f <- floors + floor(extra * (fam_N$N_f - floors) / sum(fam_N$N_f - floors))
alloc_f <- pmin(alloc_f, fam_N$N_f)
while (sum(alloc_f) < N_TARGET) { i <- which(alloc_f < fam_N$N_f); i <- i[which.max((fam_N$N_f - alloc_f)[i])]; alloc_f[i] <- alloc_f[i] + 1 }
fam_N$n_f <- alloc_f

cell_N <- frame |> count(family_stratum, relevance, name = "N_c")
cell_N <- left_join(cell_N, fam_N, by = "family_stratum") |>
  group_by(family_stratum) |>
  mutate(share = REL_SHARE[relevance], share = share / sum(share[N_c > 0]),
         n_c = pmin(N_c, pmax(1, round(n_f * share)))) |>
  ungroup()
# trim / top up to hit the target within each family stratum, keeping >= 1 per cell
cell_N <- cell_N |> group_by(family_stratum) |> group_modify(~ {
  d <- .x; tgt <- d$n_f[1]
  while (sum(d$n_c) > tgt && any(d$n_c > 1)) { i <- which(d$n_c > 1); i <- i[which.max(d$n_c[i])]; d$n_c[i] <- d$n_c[i] - 1 }
  while (sum(d$n_c) < tgt && any(d$n_c < d$N_c)) { i <- which(d$n_c < d$N_c); i <- i[which.max((d$N_c - d$n_c)[i])]; d$n_c[i] <- d$n_c[i] + 1 }
  d }) |> ungroup() |> mutate(weight = N_c / n_c)

# --- systematic draw inside each cell, sorted by year (balances decade)
draw <- function(d, n) {
  d <- d |> arrange(year, id); N <- nrow(d); step <- N / n; start <- runif(1, 0, step)
  d[unique(pmin(N, floor(start + (0:(n - 1)) * step) + 1)), ]
}
samp <- frame |> group_by(cell) |> group_split() |>
  lapply(function(d) { n <- cell_N$n_c[cell_N$family_stratum == d$family_stratum[1] & cell_N$relevance == d$relevance[1]]; draw(d, n) }) |> bind_rows()
samp <- samp |> left_join(select(cell_N, family_stratum, relevance, weight, N_c, n_c), by = c("family_stratum", "relevance"))
stopifnot(!anyDuplicated(samp$id))
samp <- samp |> arrange(id) |> mutate(gold_no = row_number())

write_csv(samp |> select(gold_no, id, key, year, decade, title, journal, abstract, family_stratum, relevance, triage, tag_bin, tag_read, cell, N_c, n_c, weight, n_families),
          "data/gold/gold_sample.csv")
write_csv(samp |> select(gold_no, id, key, all_of(fam_cols)), "data/gold/keyword_hits.csv")
write_csv(cell_N |> select(family_stratum, relevance, N_c, n_c, weight), "data/gold/strata_allocation.csv")

# --- sample-size justification: Wilson 95% half-width
wilson_hw <- function(p, n, z = 1.96) { z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n) }
ss <- expand_grid(p = c(0.5, 0.7, 0.8, 0.9), n_items = c(15, 20, 30, 40, 60, 100)) |>
  mutate(ci_half_width = round(wilson_hw(p, n_items), 3))
write_csv(ss, "data/gold/sample_size_table.csv")

samp_hits <- samp |> select(all_of(fam_cols)) |> summarise(across(everything(), sum)) |> unlist()
cat(sprintf(paste0("Gold sample frame summary (seed %d)\nRetained records: %d; in scope: %d; without abstract (excluded from frame): %d\n",
                   "Frame (retained with abstract): %d\nSample size: %d (target %d)\nSum of weights: %.0f\n\n",
                   "Frame prevalence of keyword hits vs hits in sample (items available for precision):\n%s\n"),
            SEED, n_retained, n_in_scope, n_no_abs, nrow(frame), nrow(samp), N_TARGET, sum(samp$weight),
            paste(sprintf("  %-12s frame %5d  sample %3d  half-width@p=.8 ~ %.2f", fam_cols, prev[fam_cols], samp_hits[fam_cols],
                          wilson_hw(0.8, pmax(samp_hits[fam_cols], 1))), collapse = "\n")),
    file = "data/gold/frame_summary.txt")
cat(readLines("data/gold/frame_summary.txt"), sep = "\n")
print(count(samp, decade)); print(count(samp, relevance)); print(count(samp, family_stratum))
