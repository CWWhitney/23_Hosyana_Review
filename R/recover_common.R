# ============================================================
# Shared helpers for the abstract-recovery scripts (recover_*.R, diagnose_*.R)
# source("R/recover_common.R")
# Does NOT touch records_enriched.csv or api_cache.rds.
# ============================================================
suppressMessages({
  library(dplyr); library(stringr); library(readr); library(purrr)
  library(tibble); library(httr2); library(stringdist)
})

min_sim <- 0.95   # same as enrich_records.R: accept a title match
ver_sim <- 0.90   # same as enrich_records.R: below this = drop, between = review queue
ua      <- "hosyana-review-recovery (R httr2)"
cache_v2_f <- "data/prisma/api_cache_v2.rds"

# ---- text helpers (copied from enrich_records.R so that scripts can be sourced without running it)
norm <- function(x) x |>
  str_replace_all("&amp;", "&") |> str_replace_all("&lt;", "<") |> str_replace_all("&gt;", ">") |>
  str_remove_all("<[^>]+>") |> str_remove_all("&[a-z]+;") |>
  str_remove_all("\\\\(textsc|textit|textbf|textrm|texttt|text|emph|mathrm|mathit)") |>
  tolower() |> str_replace_all("[^a-z0-9]+", " ") |> str_squish()

first_surname <- function(a) a |> str_split(" and ") |> map_chr(1) |> str_remove(",.*$") |> norm()

title_sim <- function(a, b) {
  a <- norm(a); b <- norm(b)
  if (is.na(a) || is.na(b) || a == "" || b == "") return(0)
  if (min(nchar(a), nchar(b)) >= 7 && (startsWith(a, b) || startsWith(b, a))) return(1)
  stringsim(a, b, "jw")
}

clean_abstract <- function(ab) {
  if (is.null(ab) || is.na(ab)) return(NA_character_)
  ab <- ab |> str_remove_all("<[^>]+>") |> str_remove("^\\s*Abstract[:.]?\\s*") |> str_squish()
  if (nchar(ab) < 50) NA_character_ else ab
}

# ---- the records that still lack an abstract in v1 (records_enriched.csv), with bib fields
load_missing <- function() {
  e <- read_csv("data/prisma/records_enriched.csv", show_col_types = FALSE)
  r <- readRDS("data/prisma/records_full.rds") |>
    select(id, file, note, journal_bib = journal, publisher, doi_bib = doi)
  e |>
    filter(is.na(abstract_final) | abstract_final == "") |>
    left_join(r, by = "id") |>
    mutate(title_n = norm(title), surname = first_surname(coalesce(author, "")))
}

# ---- generic cache (named list on disk, own file)
cache <- if (file.exists(cache_v2_f)) readRDS(cache_v2_f) else list()
.n_new <- 0
cache_put <- function(key, value) {
  cache[[key]] <<- if (is.null(value)) "none" else value
  .n_new <<- .n_new + 1
  if (.n_new %% 100 == 0) saveRDS(cache, cache_v2_f)
}
cache_save <- function() saveRDS(cache, cache_v2_f)

# ---- polite GET: throttled, retries 5xx/429 with backoff. code 0 = network error (not cached)
api_get <- function(url, query = list(), rate = 3, headers = list()) {
  tryCatch({
    req <- request(url) |> req_url_query(!!!query) |> req_user_agent(ua) |>
      req_throttle(rate = rate) |>
      req_retry(max_tries = 4, backoff = ~ 5, is_transient = \(r) resp_status(r) %in% c(429, 500, 502, 503, 504)) |>
      req_error(is_error = \(r) FALSE)
    if (length(headers)) req <- req_headers(req, !!!headers)
    resp <- req_perform(req)
    list(code = resp_status(resp),
         body = if (resp_status(resp) == 200) resp_body_json(resp, simplifyVector = FALSE) else NULL)
  }, error = function(e) list(code = 0, body = NULL))
}

# ---- accept / reject: same rule as enrich_records.R (title sim >= .95, year gap <= 1, first-author surname found)
#      "accept": all three. "review": sim >= .90 but a rule fails, OR identical title with no author info.
#      "reject": different authors with a decent title match is still reviewed only if sim>=.95 and year ok
#      (an author mismatch is the usual sign of a different work, so it is queued, never accepted)
judge_match <- function(cand_title, cand_year, cand_authors, r) {
  sim  <- title_sim(cand_title %||% "", r$title_n)
  ygap <- if (is.na(r$year) || is.na(cand_year %||% NA)) NA_real_ else abs(r$year - as.numeric(cand_year))
  has_auth <- !is.null(cand_authors) && !is.na(cand_authors) && nzchar(cand_authors)
  auth <- r$surname == "" || (has_auth && str_detect(norm(cand_authors), fixed(r$surname)))
  year_ok <- is.na(ygap) || ygap <= 1
  verdict <- if (sim >= min_sim && year_ok && auth) "accept"
             else if (sim >= ver_sim && year_ok) "review"
             else "reject"
  list(sim = sim, ygap = ygap, author_ok = auth, has_cand_authors = has_auth, verdict = verdict)
}

# ============================================================
# Abstracts from Zotero's own extracted full text (local, free, no API)
# (moved unchanged from R/fulltext_abstract.R, tag archive/abstract-recovery-v0)
# Zotero keeps text in ~/Zotero/storage/<KEY>/.zotero-ft-cache (or .zotero-ft-unprocessed);
# the record's `file` field lists the attachment paths.
#   ft_abstract_for_record(file_field, title) -> list(abstract, source)
#     source "zotero_fulltext"       text found after an "Abstract" heading
#     source "zotero_fulltext_lead"  no heading found: first ~1800 characters (lower quality)
# ============================================================
library(jsonlite)

# --- 1. find the extracted text file for a record
# `file` field: attachment paths separated by ";"
ft_file_for_record <- function(file_field) {
  if (is.na(file_field) || file_field == "") return(NA_character_)
  dirs <- unique(dirname(str_squish(str_split(file_field, ";")[[1]])))
  cand <- unlist(map(dirs, ~ file.path(.x, c(".zotero-ft-cache", ".zotero-ft-unprocessed"))))
  cand <- cand[file.exists(cand)]
  if (length(cand) == 0) NA_character_ else cand[1]
}

# --- 2. read the text out of the Zotero JSON ({"text": "..."}); "" if broken
# control characters and Unicode non-characters (e.g. in HAL files) break tolower(): turn them into spaces
read_ft_text <- function(f) {
  txt <- tryCatch(fromJSON(f)$text %||% "", error = function(e) "")
  stringi::stri_replace_all_regex(txt, "[\\p{C}&&[^\\n]]", " ")
}

# --- 3a. is this text really about THIS record? (attachments are sometimes the wrong file)
# share of the title's words (4+ letters) that appear in the first 6000 characters
title_in_text <- function(title, txt) {
  words <- unique(str_extract_all(tolower(title), "[a-z]{4,}")[[1]])
  if (length(words) < 2) return(FALSE)          # title too short to check
  head <- tolower(substr(txt, 1, 6000))
  mean(map_lgl(words, ~ str_detect(head, fixed(.x)))) >= 0.6
}

# --- 3b. abstract out of one text
abstract_from_text <- function(txt, title = NA_character_) {
  none <- list(abstract = NA_character_, source = NA_character_)
  if (is.na(txt) || nchar(txt) < 300) return(none)
  # wrong attachment: the text does not mention the record's title words
  if (!is.na(title) && !title_in_text(title, txt)) return(none)

  # glue words split by a hyphen at a line end, then flatten whitespace
  x <- txt |> str_replace_all("-\\s*\\n\\s*", "") |> str_replace_all("\\s+", " ") |> str_squish()
  head <- substr(x, 1, 9000)

  # the heading "Abstract" / "Summary" (whole word), first one in the front matter
  m <- str_locate(head, regex("\\b(abstract|summary)\\b\\s*[:.\\u2014\\u2013-]?\\s*", ignore_case = TRUE))
  if (!is.na(m[1, 1])) {
    body <- substr(head, m[1, 2] + 1, nchar(head))
    # where the abstract stops: keywords / JEL / introduction / copyright
    stop_at <- str_locate(substr(body, 200, nchar(body)),
                          regex("\\b(key\\s?-?words?|index terms|JEL (classification|codes?)|1\\.?\\s+introduction|introduction\\b|I\\.\\s+INTRODUCTION|\\u00a9|copyright)", ignore_case = TRUE))[1, 1]
    end <- if (is.na(stop_at)) min(2500, nchar(body)) else min(2500, 199 + stop_at - 1)
    ab <- str_squish(substr(body, 1, end))
    # a table of contents ("I. Introduction II. ...") is not an abstract
    is_toc <- str_detect(ab, regex("^(I\\.|1\\.?)\\s+introduction", ignore_case = TRUE)) ||
      str_count(ab, "\\b\\d+(\\.\\d+)+\\s+[A-Z]") >= 4      # many "3.2.1 Heading" = a contents list
    if (nchar(ab) >= 150 && !is_toc) return(list(abstract = ab, source = "zotero_fulltext"))
  }
  # no usable heading: front matter as a stand-in (title, authors, first lines)
  list(abstract = substr(x, 1, 1800), source = "zotero_fulltext_lead")
}

# --- 4. one call per record
ft_abstract_for_record <- function(file_field, title = NA_character_) {
  f <- ft_file_for_record(file_field)
  if (is.na(f)) return(list(abstract = NA_character_, source = NA_character_))
  abstract_from_text(read_ft_text(f), title)
}
