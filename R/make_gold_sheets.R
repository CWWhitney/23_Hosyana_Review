#!/usr/bin/env Rscript
# Build blank human coding sheets from the gold sample.
# Usage: Rscript R/make_gold_sheets.R [--coders Cory,Dorcas,Prajna] [--overlap 0.22]
# Output: data/gold/human_sheets/gold_coder_<name>.xlsx  (sheets: README, papers, coding, codebook)
#         data/gold/coder_assignment.csv                 (who codes what; overlap flag)
# Sheets are BLANK: no keyword hints, no AI labels, no strata. `coding` follows
# data/codebook/coding_template.csv (one row per paper x code) with id, key,
# coder_id, coder_type = human and dimension/code_id prefilled.
suppressPackageStartupMessages({library(dplyr); library(readr); library(writexl)})
args <- commandArgs(trailingOnly = TRUE)
getarg <- function(f, d) { i <- match(f, args); if (is.na(i)) d else args[i + 1] }
coders <- strsplit(getarg("--coders", "Cory,Dorcas,Prajna"), ",")[[1]]
overlap <- as.numeric(getarg("--overlap", 0.22)); SEED <- 20261206
set.seed(SEED)
smp <- read_csv("data/gold/gold_sample.csv", show_col_types = FALSE)
tmpl <- read_csv("data/codebook/coding_template.csv", show_col_types = FALSE, col_types = cols(.default = "c"))
cb <- read_csv("data/codebook/keeney_codebook.csv", show_col_types = FALSE)
k <- length(coders)

# overlap subset: stratified over family stratum so every family gets double coding
smp <- smp |> group_by(family_stratum) |> mutate(r = rank(runif(n()))) |> ungroup()
n_over <- round(overlap * nrow(smp))
smp$double <- smp$gold_no %in% (smp |> arrange(r / ave(r, family_stratum, FUN = max)) |> slice_head(n = n_over) |> pull(gold_no))

pairs <- combn(coders, 2, simplify = FALSE)
asg <- list(); pi <- 0; si <- 0
for (i in seq_len(nrow(smp))) {
  if (smp$double[i]) { pi <- pi %% length(pairs) + 1; who <- pairs[[pi]] } else { si <- si %% k + 1; who <- coders[si] }
  asg[[i]] <- tibble(gold_no = smp$gold_no[i], id = smp$id[i], key = smp$key[i], coder = who, double_coded = smp$double[i])
}
asg <- bind_rows(asg)
write_csv(asg, "data/gold/coder_assignment.csv")

dir.create("data/gold/human_sheets", showWarnings = FALSE, recursive = TRUE)
readme <- data.frame(Instructions = c(
  "BLANK HUMAN CODING SHEET. Code from title + abstract (sheet 'papers'); see docs/codebook_keeney.md for rules.",
  "Sheet 'coding': fill value (1 / 0 / unclear), confidence (1-3), evidence_quote (needed for every 1 on S, L, P, U codes), notes.",
  "Single-label dimensions (STUDY, EVIDENCE): exactly one 1. P0 excludes P1-P3; U5 excludes U1-U4.",
  "Code independently. Do not look at other coders' sheets, keyword hits or AI labels.",
  "Return the file with the same name in data/gold/human_sheets_returned/.",
  "Some papers are also coded by a second coder (not marked, by design)."))
for (cd in coders) {
  mine <- asg |> filter(coder == cd) |> arrange(gold_no)
  papers <- smp |> filter(gold_no %in% mine$gold_no) |> transmute(gold_no, id, key, year, title, journal, abstract) |> arrange(gold_no)
  coding <- bind_rows(lapply(seq_len(nrow(mine)), function(i) {
    d <- tmpl; d$id <- as.character(mine$id[i]); d$key <- mine$key[i]; d$coder_id <- cd; d$coder_type <- "human"; d }))
  write_xlsx(list(README = readme, papers = papers, coding = coding, codebook = cb),
             sprintf("data/gold/human_sheets/gold_coder_%s.xlsx", cd))
  cat(cd, ":", nrow(papers), "papers,", nrow(coding), "rows\n")
}
cat("double-coded records:", sum(smp$double), "of", nrow(smp), "\n")
