#' Routes 2-3: free public APIs for records still without an abstract
#'
#' * S2-DOI: Semantic Scholar batch by DOI
#' * EPMC-DOI: Europe PMC by DOI (20 per request)
#' * EPMC-T: Europe PMC title search
#' * S2-T: Semantic Scholar title match
#'
#' (OpenAlex/Crossref by DOI and title were exhausted by [enrich_records()];
#' CORE needs a key: skipped.) Resumable: answers are cached in
#' `api_cache_v2.rds`. Test with `limit = 60`. An optional free `s2_key`
#' raises Semantic Scholar rate limits.
#'
#' Output: `abstracts_api_candidates.csv`, one row per (record, route)
#' candidate with verdict accept/review/reject from [judge_match()] (title sim
#' >= .95 + year gap <= 1 + first-author surname).
#'
#' @param enriched_csv Path to `records_enriched.csv`.
#' @param records_rds Path to `records_full.rds`.
#' @param local_csv Path to the local-route candidates (optional input).
#' @param cache_file Path to the API answer cache (`.rds`).
#' @param out_csv Output path of the candidates file.
#' @param limit Random sample size for testing (default env `LIMIT`).
#' @param s2_key Semantic Scholar API key (default env `S2_API_KEY`).
#' @param title_books Also run the title routes for books (default env
#'   `TITLE_BOOKS == "1"`).
#' @param title_max Cap on title searches per run (default env `TITLE_MAX`,
#'   else 1200).
#'
#' @return Invisibly, the candidates tibble.
#' @family abstract recovery
#' @export
recover_abstracts_api <- function(enriched_csv = here::here("data", "prisma", "records_enriched.csv"),
                                  records_rds = here::here("data", "prisma", "records_full.rds"),
                                  local_csv = here::here("data", "prisma", "abstracts_local_candidates.csv"),
                                  cache_file = here::here("data", "prisma", "api_cache_v2.rds"),
                                  out_csv = here::here("data", "prisma", "abstracts_api_candidates.csv"),
                                  limit = suppressWarnings(as.integer(Sys.getenv("LIMIT", NA))),
                                  s2_key = Sys.getenv("S2_API_KEY"),
                                  title_books = Sys.getenv("TITLE_BOOKS") == "1",
                                  title_max = as.integer(Sys.getenv("TITLE_MAX", "1200"))) {
  s2_hdr <- if (nzchar(s2_key)) list(`x-api-key` = s2_key) else list()
  s2_rate <- if (nzchar(s2_key)) 1 else 0.5 # requests per second
  s2_f <- "title,year,authors.name,abstract,externalIds"
  cache <- new_cache(cache_file)

  m <- load_missing(enriched_csv, records_rds)
  # records for which the local route already gave a medium-confidence abstract do not need the APIs
  if (file.exists(local_csv)) {
    loc <- read_csv(local_csv, show_col_types = FALSE) |> filter(confidence == "medium")
    m <- m |> filter(!id %in% loc$id)
  }
  m <- m |> filter(nchar(title_n) >= 15, title_n != "no title found")
  if (!is.na(limit)) {
    set.seed(1)
    m <- slice_sample(m, n = limit)
  }
  message(nrow(m), " records to try")

  rows <- list()
  add <- function(i, route, cand_doi, title, year, authors, abstract) {
    r <- m[m$id == i, ]
    j <- judge_match(title, year, authors, r)
    rows[[length(rows) + 1]] <<- tibble(
      id = i, key = r$key, route = route, cand_doi = cand_doi %||% NA_character_,
      cand_title = title %||% NA_character_, cand_year = suppressWarnings(as.integer(year %||% NA)),
      cand_authors = authors %||% NA_character_,
      abstract = clean_abstract(abstract), sim = j$sim, year_gap = j$ygap,
      author_ok = j$author_ok, has_cand_authors = j$has_cand_authors, verdict = j$verdict
    )
  }

  # ---------- S2 by DOI (POST batch, 100 ids)
  d <- m |> filter(!is.na(doi_final))
  todo <- unique(d$doi_final)
  todo <- todo[!paste0("S2D:", todo) %in% names(cache$data())]
  message("S2-DOI: ", length(todo), " DOIs")
  for (b in split(todo, ceiling(seq_along(todo) / 100))) {
    res <- s2_post(paste0("DOI:", b), s2_f, s2_hdr, s2_rate)
    if (is.null(res) || length(res) != length(b)) next # retried next run
    for (k in seq_along(b)) cache$put(paste0("S2D:", b[k]), if (is.null(res[[k]])) "none" else s2_row(res[[k]]))
  }
  for (k in seq_len(nrow(d))) {
    h <- cache$get(paste0("S2D:", d$doi_final[k]))
    if (is.list(h)) add(d$id[k], "semanticscholar_doi", d$doi_final[k], h$title, h$year, h$authors, h$abstract)
  }

  # ---------- Europe PMC
  todo <- unique(d$doi_final)
  todo <- todo[!paste0("EPD:", todo) %in% names(cache$data())]
  message("EPMC-DOI: ", length(todo))
  for (b in split(todo, ceiling(seq_along(todo) / 15))) {
    a <- epmc(paste0("DOI:\"", b, "\"", collapse = " OR "))
    if (a$code != 200) next
    found <- map(a$body$resultList$result, epmc_row)
    names(found) <- map_chr(found, ~ .x$doi %||% NA_character_)
    for (x in b) cache$put(paste0("EPD:", x), found[[tolower(x)]] %||% "none")
  }
  for (k in seq_len(nrow(d))) {
    h <- cache$get(paste0("EPD:", d$doi_final[k]))
    if (is.list(h)) add(d$id[k], "europepmc_doi", d$doi_final[k], h$title, h$year, h$authors, h$abstract)
  }

  # ---------- title routes (all records; many have a DOI that S2/EPMC does not know)
  have_ok <- \(i) any(map_lgl(rows, ~ .x$id == i && .x$verdict == "accept" && !is.na(.x$abstract)))
  todo_ids <- m$id[!map_lgl(m$id, have_ok)]
  # books are almost never in Europe PMC / Semantic Scholar with an abstract: skip them (unless title_books)
  if (!title_books) todo_ids <- todo_ids[m$type[match(todo_ids, m$id)] != "book"]
  todo_ids <- todo_ids[order(match(m$type[match(todo_ids, m$id)], c("article", "incollection", "techreport", "misc", "book")))]
  # polite-but-slow public APIs: cap the title searches per run (cached answers are free, so re-running continues)
  todo_ids <- head(todo_ids, title_max)
  message("title routes: ", length(todo_ids), " records still without an accepted abstract")

  for (n in seq_along(todo_ids)) {
    i <- todo_ids[n]
    r <- m[m$id == i, ]
    ck <- paste0("EPT:", i)
    if (!cache$has(ck)) {
      a <- epmc(paste0("TITLE:\"", str_replace_all(r$title, "[\"\\\\]", " "), "\""))
      if (a$code == 200) cache$put(ck, map(a$body$resultList$result, epmc_row))
    }
    h <- cache$get(ck)
    if (is.list(h) && length(h) > 0 && !identical(h, "none")) {
      sc <- map_dbl(h, ~ judge_match(.x$title, .x$year, .x$authors, r)$sim)
      b <- h[[which.max(sc)]]
      add(i, "europepmc_title", b$doi, b$title, b$year, b$authors, b$abstract)
    }
    if (n %% 200 == 0) message("  EPMC-T ", n, "/", length(todo_ids))
  }
  cache$save()

  todo_ids <- todo_ids[!map_lgl(todo_ids, have_ok)]
  message("S2-T: ", length(todo_ids), " records")
  for (n in seq_along(todo_ids)) {
    i <- todo_ids[n]
    r <- m[m$id == i, ]
    ck <- paste0("S2T:", i)
    if (!cache$has(ck)) {
      a <- api_get("https://api.semanticscholar.org/graph/v1/paper/search/match",
        list(query = r$title, fields = s2_f),
        rate = s2_rate, headers = s2_hdr
      )
      if (a$code == 200 && length(a$body$data) > 0) {
        cache$put(ck, s2_row(a$body$data[[1]]))
      } else if (a$code == 404 || (a$code == 200)) {
        cache$put(ck, "none")
      } # 404 = no match
    }
    h <- cache$get(ck)
    if (is.list(h)) add(i, "semanticscholar_title", h$doi, h$title, h$year, h$authors, h$abstract)
    if (n %% 100 == 0) {
      message("  S2-T ", n, "/", length(todo_ids))
      cache$save()
    }
  }
  cache$save()

  out <- bind_rows(rows)
  write_csv(out, out_csv)
  cat("\nCandidates by route / verdict (with abstract text):\n")
  print(out |> filter(!is.na(abstract)) |> count(route, verdict))
  cat("Records with an accepted abstract:", n_distinct(out$id[out$verdict == "accept" & !is.na(out$abstract)]), "\n")
  invisible(out)
}

#' Semantic Scholar batch POST by ids
#' @noRd
s2_post <- function(ids, s2_f, s2_hdr, s2_rate, ua = "hosyana-review-recovery (R httr2)") {
  tryCatch(
    {
      req <- httr2::request("https://api.semanticscholar.org/graph/v1/paper/batch") |>
        httr2::req_url_query(fields = s2_f) |>
        httr2::req_user_agent(ua) |>
        httr2::req_throttle(rate = s2_rate) |>
        httr2::req_body_json(list(ids = as.list(ids))) |>
        httr2::req_retry(
          max_tries = 5, backoff = ~10,
          is_transient = \(r) httr2::resp_status(r) %in% c(429, 500, 502, 503, 504)
        ) |>
        httr2::req_error(is_error = \(r) FALSE)
      if (length(s2_hdr)) req <- httr2::req_headers(req, !!!s2_hdr)
      resp <- httr2::req_perform(req)
      if (httr2::resp_status(resp) == 200) httr2::resp_body_json(resp, simplifyVector = FALSE) else NULL
    },
    error = function(e) NULL
  )
}

#' Semantic Scholar paper -> flat list
#' @noRd
s2_row <- function(p) {
  list(
    doi = p$externalIds$DOI %||% NA_character_, title = p$title %||% NA_character_,
    year = p$year %||% NA, abstract = p$abstract %||% NA_character_,
    authors = paste(map_chr(p$authors, ~ .x$name %||% ""), collapse = "; ")
  )
}

#' Europe PMC result -> flat list
#' @noRd
epmc_row <- function(x) {
  list(
    doi = tolower(x$doi %||% NA_character_), title = x$title %||% NA_character_,
    year = x$pubYear %||% NA, authors = x$authorString %||% NA_character_,
    abstract = x$abstractText %||% NA_character_
  )
}

#' Europe PMC search
#' @noRd
epmc <- function(q) {
  api_get("https://www.ebi.ac.uk/europepmc/webservices/rest/search",
    list(query = q, format = "json", resultType = "core", pageSize = 25),
    rate = 3
  )
}
