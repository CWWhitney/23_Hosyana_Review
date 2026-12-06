# Label sources for the method x DA-stage x domain outputs.
# Long labels table (the ONLY interface the plots use):
#   id, dimension (METHOD|STAGE|DOMAIN), code_id, source (keyword|ai_precode|gold), confidence
# confidence: keyword = number of distinct rule hits (capped at 3); ai_precode = AI self-rating (1-3);
#             gold = NA. Swap sources by changing resolve_labels(); plots are unchanged.
suppressPackageStartupMessages({library(dplyr); library(stringr); library(readr); library(tidyr)})
source("R/gold_utils.R")

empty_labels <- function() tibble(id = character(), dimension = character(), code_id = character(),
                                  source = character(), confidence = numeric())

# text used for keyword labelling: title + abstract + extracted full-text methods excerpt
label_text <- function(at) {
  x <- paste(at$title, ifelse(is.na(at$abstract), "", at$abstract), ifelse(is.na(at$ft_methods_excerpt), "", at$ft_methods_excerpt))
  stringi::stri_replace_all_regex(x, "[\\p{C}]", " ")
}

# PROVISIONAL keyword-rule labeller. Records without text are not labelled.
label_keyword <- function(at, rules = "data/codebook/keyword_rules_provisional.csv", rmd = "index.Rmd") {
  at <- at[at$text_available_for_coding, ]
  t <- tolower(label_text(at))
  kw <- load_keyword_families(rmd)
  m <- detect_families(t, kw)
  out <- list(tibble(id = rep(at$id, ncol(m)), code_id = rep(colnames(m), each = nrow(m)),
                     value = as.vector(m), n = as.vector(m)) |> filter(value) |>
                mutate(dimension = "METHOD", confidence = 1))
  r <- read_csv(rules, show_col_types = FALSE)
  for (i in seq_len(nrow(r))) {
    hit <- str_detect(t, regex(r$pattern[i]))
    if (any(hit)) out[[length(out) + 1]] <- tibble(id = at$id[hit], dimension = r$dimension[i],
                                                   code_id = r$code_id[i], confidence = 1)
  }
  bind_rows(out) |> mutate(id = as.character(id), source = "keyword") |>
    select(id, dimension, code_id, source, confidence)
}

# AI pre-codes (blind subagents, 400-record gold sample). Not human labels; not used in the headline.
read_ai_labels <- function(dir = "data/gold/ai_precoded") {
  if (!length(list.files(dir, "^raw_batch_.*json$"))) return(empty_labels())
  ai_json_to_long(dir) |> filter(value == "1", dimension %in% c("METHOD", "STAGE", "DOMAIN")) |>
    transmute(id, dimension, code_id, source = "ai_precode", confidence = suppressWarnings(as.numeric(confidence)))
}

# Validated gold labels. Contract: data/gold/gold_labels.csv in coding_template format
# (id, dimension, code_id, value in {0,1}) after adjudication. Empty until the gold sample is coded.
read_gold_labels <- function(path = "data/gold/gold_labels.csv") {
  if (!file.exists(path)) return(empty_labels())
  read_csv(path, show_col_types = FALSE, col_types = cols(.default = "c")) |>
    filter(value == "1", dimension %in% c("METHOD", "STAGE", "DOMAIN")) |>
    transmute(id, dimension, code_id, source = "gold", confidence = NA_real_)
}

# For each id x dimension keep the labels of the highest-priority source that has any. ai_precode is
# excluded by default (400 stratified records would mix provenance into a corpus-wide figure).
resolve_labels <- function(labels, priority = c("gold", "keyword")) {
  labels <- filter(labels, source %in% priority)
  best <- labels |> distinct(id, dimension, source) |>
    mutate(rk = match(source, priority)) |> group_by(id, dimension) |> slice_min(rk, n = 1, with_ties = FALSE) |> ungroup()
  semi_join(labels, best, by = c("id", "dimension", "source"))
}

is_provisional <- function(labels) !nrow(labels) || any(labels$source != "gold")
