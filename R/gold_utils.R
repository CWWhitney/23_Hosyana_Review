# Shared helpers for the gold-sample scripts (read-only use of index.Rmd)
suppressPackageStartupMessages({library(stringr)})

# Map index.Rmd family names (in file order) to codebook METHOD codes M01-M13
FAMILY_CODES <- c("M01_DA", "M02_PROBABILISTIC", "M03_BAYESIAN", "M04_MCDA", "M05_TREES", "M06_OPTIMIZATION",
                  "M07_GAME", "M08_FUZZY", "M09_RDM", "M10_AI", "M11_REAL_OPTIONS", "M12_EXPERT", "M13_BEHAVIORAL")

# Evaluate the `method_categories` chunk of index.Rmd without knitting it
load_keyword_families <- function(rmd = "index.Rmd") {
  x <- readLines(rmd)
  s <- grep("^```\\{r method_categories", x); e <- which(grepl("^```$", x) & seq_along(x) > s)[1]
  env <- new.env(); eval(parse(text = x[(s + 1):(e - 1)]), env)
  mc <- env$method_categories
  stopifnot(length(mc) == 13)
  names(mc) <- FAMILY_CODES
  lapply(mc, function(m) unlist(m[c("main_methods", "subcategory_1", "subcategory_2", "subcategory_3")]))
}

# Same rule as detect_methods_hierarchical(): lower-case, word-boundary match of any keyword.
# Returns a logical matrix (rows = texts, cols = family codes).
detect_families <- function(text, kw) {
  t <- tolower(ifelse(is.na(text), "", text))
  out <- sapply(kw, function(k) { pat <- paste0("\\b(", paste(str_escape(k), collapse = "|"), ")\\b"); str_detect(t, pat) })
  if (is.null(dim(out))) out <- matrix(out, nrow = 1, dimnames = list(NULL, names(kw)))
  out
}

# ---- label readers (long format = coding_template.csv columns) ----------
# Human sheets: every data/gold/human_sheets_returned/*.xlsx, sheet "coding"
read_human_sheets <- function(dir = "data/gold/human_sheets_returned") {
  f <- list.files(dir, pattern = "\\.xlsx$", full.names = TRUE)
  if (!length(f)) stop("No returned human sheets in ", dir, " (sheets are still blank).")
  dplyr::bind_rows(lapply(f, function(x) readxl::read_excel(x, sheet = "coding", col_types = "text")))
}

# AI pre-codes: raw_batch_*.json (present / unclear lists) -> long format.
# Everything not listed is 0. coder_type = "llm"; NEVER merge with human labels.
ai_json_to_long <- function(dir = "data/gold/ai_precoded", codebook = "data/codebook/keeney_codebook.csv", coder_id = "AI_subagent") {
  cb <- readr::read_csv(codebook, show_col_types = FALSE)
  f <- list.files(dir, pattern = "^raw_batch_.*\\.json$", full.names = TRUE)
  recs <- unlist(lapply(f, jsonlite::fromJSON, simplifyVector = FALSE), recursive = FALSE)
  dplyr::bind_rows(lapply(recs, function(r) {
    p <- unlist(r$present); u <- unlist(r$unclear)
    data.frame(id = as.character(r$id), key = NA_character_, coder_id = coder_id, coder_type = "llm",
               dimension = cb$dimension, code_id = cb$code_id,
               value = ifelse(cb$code_id %in% u, "unclear", ifelse(cb$code_id %in% p, "1", "0")),
               confidence = as.character(r$confidence %||% NA), evidence_quote = NA_character_, notes = "AI pre-code (blind subagent), not a human label")
  }))
}
`%||%` <- function(a, b) if (is.null(a)) b else a
