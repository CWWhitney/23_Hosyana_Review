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
