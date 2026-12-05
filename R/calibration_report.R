# ============================================================
# Calibration report: human coders vs each other and vs the LLM screener.
#   1. Rscript R/check_coding_agreement.R     (reads returned sheets -> data/screening/human_labels.csv)
#   2. Rscript R/screen_llm_v2.R (sample)     (-> data/screening/llm_screening_v2.csv)
#   3. Rscript R/calibration_report.R
# If the sheets are still blank, it says so and stops.
# Target (see docs/screening/protocol.md): Fleiss kappa among humans >= 0.70 AND
#   LLM-vs-human-consensus kappa >= 0.70 AND recall of human 'include' >= 0.95
#   when LLM 'unsure' counts as passed to full text.
# ============================================================
suppressMessages({library(dplyr); library(readr); library(readxl); library(purrr); library(tidyr)})
lv <- c("include", "exclude", "unsure")

# 1. are the sheets filled in?
files <- c(list.files("data/screening/coder_sheets", "xlsx$", full.names = TRUE),
           list.files("data/screening/spot_check", "xlsx$", full.names = TRUE))
fill <- map_dfr(files, function(f) {
  d <- read_excel(f, sheet = 1)
  cols <- intersect(c("label", "C1 research", "C2 decision", "C3 uncertainty", "C4 method"), names(d))
  tibble(file = basename(f), rows = nrow(d), filled_cells = sum(!is.na(d[, cols])))
})
cat("Sheet fill status\n"); print(as.data.frame(fill))
if (sum(fill$filled_cells[grepl("^coder_", fill$file)]) == 0) {
  cat("\nNo human labels yet: no human kappa can be computed. Circulate the sheets",
      "(docs/screening/coder_instructions.md).\n"); quit(save = "no")
}

# 2. agreement
fleiss <- function(m) {                       # m: records x coders matrix of labels, complete rows only
  m <- m[complete.cases(m), , drop = FALSE]; n <- ncol(m)
  cnt <- t(apply(m, 1, \(r) table(factor(r, lv))))
  Pi <- (rowSums(cnt^2) - n) / (n * (n - 1)); pj <- colSums(cnt) / (nrow(m) * n)
  c(n_records = nrow(m), kappa = round((mean(Pi) - sum(pj^2)) / (1 - sum(pj^2)), 3))
}
cohen <- function(a, b) {
  tab <- table(factor(a, lv), factor(b, lv)); po <- sum(diag(tab)) / sum(tab)
  pe <- sum(rowSums(tab) * colSums(tab)) / sum(tab)^2; round((po - pe) / (1 - pe), 3)
}
h <- read_csv("data/screening/human_labels.csv", show_col_types = FALSE)
coders <- setdiff(names(h), c("sample_no", "consensus"))
cat("\nFleiss kappa, humans:\n"); print(fleiss(as.matrix(h[, coders])))

# 3. vs LLM
llm_f <- "data/screening/llm_screening_v2.csv"
if (!file.exists(llm_f)) { cat("\nNo LLM v2 results yet.\n"); quit(save = "no") }
key <- read_csv("data/screening/validation_sample_key.csv", show_col_types = FALSE) |> select(sample_no, id)
x <- h |> left_join(key, by = "sample_no") |> left_join(read_csv(llm_f, show_col_types = FALSE), by = "id") |>
  filter(consensus %in% lv, decision %in% lv)
cat("\nConfusion, human consensus (rows) x LLM v2 (cols):\n"); print(table(x$consensus, x$decision))
cat("Cohen kappa LLM vs consensus:", cohen(x$consensus, x$decision), "\n")
inc <- filter(x, consensus == "include")
cat("Recall of human include, include only:", round(mean(inc$decision == "include"), 3),
    "| include+unsure:", round(mean(inc$decision != "exclude"), 3), "\n")
cat("LLM unsure share:", round(mean(x$decision == "unsure"), 3), "\n")
cat("\nDisagreements to discuss (criteria ambiguity):\n")
print(count(filter(x, consensus != decision), consensus, decision))
