#' Contact e-mail for the Unpaywall API
#'
#' Unpaywall needs only a contact e-mail, no key. Read from the environment
#' variable `UNPAYWALL_EMAIL`; if that is empty, `git config user.email` is used
#' (the source is returned as the attribute `source`).
#'
#' @return The e-mail address, or `""` if none is available.
#' @family recovery
#' @export
oa_email <- function() {
  e <- trimws(Sys.getenv("UNPAYWALL_EMAIL", ""))
  src <- "env"
  if (e == "") {
    e <- tryCatch(trimws(system2("git", c("config", "user.email"), stdout = TRUE, stderr = FALSE))[1], error = function(x) "", warning = function(x) "")
    if (is.na(e)) e <- ""
    src <- if (e == "") "none" else "git_config"
  }
  structure(e, source = src)
}

#' Title similarity in 0..1 (normalised edit distance on normalised titles)
#' @noRd
oa_title_sim <- function(a, b) {
  a <- norm_title(a)
  b <- norm_title(b)
  if (is.na(a) || is.na(b) || a == "" || b == "") {
    return(0)
  }
  1 - stringdist::stringdist(a, b, method = "osa") / max(nchar(a), nchar(b))
}

#' Query Unpaywall by DOI or by title
#'
#' @param doi DOI (give this or `title`).
#' @param title Title, used with Unpaywall's search endpoint when no DOI is known.
#' @param email Contact e-mail (see [oa_email()]).
#' @param getter Function with the signature of the internal `api_get()`; replaced
#'   by a mock in tests.
#' @param min_sim Minimum title similarity to accept a title-search hit.
#' @return A list with `found`, `is_oa`, `oa_status`, `license`, `url_pdf`, `url`,
#'   `doi`, `title`, `score`; `found = FALSE` when nothing usable came back.
#' @family recovery
#' @export
oa_query_unpaywall <- function(doi = NA, title = NA, email, getter = api_get, min_sim = 0.9) {
  none <- list(found = FALSE, is_oa = FALSE, oa_status = NA_character_, license = NA_character_, url_pdf = NA_character_, url = NA_character_, doi = NA_character_, title = NA_character_, score = NA_real_)
  parse <- function(x) {
    loc <- x$best_oa_location
    list(
      found = TRUE, is_oa = isTRUE(x$is_oa), oa_status = x$oa_status %||% NA_character_,
      license = loc$license %||% NA_character_, url_pdf = loc$url_for_pdf %||% NA_character_,
      url = loc$url %||% NA_character_, doi = x$doi %||% NA_character_, title = x$title %||% NA_character_, score = NA_real_
    )
  }
  doi <- norm_doi(doi)
  if (!is.na(doi)) {
    r <- getter(paste0("https://api.unpaywall.org/v2/", utils::URLencode(doi)), query = list(email = email), rate = 2)
    return(if (r$code == 200 && !is.null(r$body)) parse(r$body) else none)
  }
  if (is.na(title) || title == "") {
    return(none)
  }
  r <- getter("https://api.unpaywall.org/v2/search", query = list(query = title, is_oa = "true", email = email), rate = 1)
  if (r$code != 200 || length(r$body$results) == 0) {
    return(none)
  }
  sims <- vapply(r$body$results, function(h) oa_title_sim(title, h$response$title %||% ""), numeric(1))
  i <- which.max(sims)
  if (sims[i] < min_sim) {
    return(none)
  }
  out <- parse(r$body$results[[i]]$response)
  out$score <- sims[i]
  out
}

#' Query CORE (v3 API) by DOI or by title
#'
#' @param doi,title DOI or title (DOI is used when given).
#' @param key CORE API key (environment variable `CORE_API_KEY`).
#' @param getter,min_sim See [oa_query_unpaywall()].
#' @return A list with `found`, `abstract`, `license`, `url` (download or CORE page),
#'   `doi`, `title`, `score`.
#' @family recovery
#' @export
oa_query_core <- function(doi = NA, title = NA, key, getter = api_get, min_sim = 0.9) {
  none <- list(found = FALSE, abstract = NA_character_, license = NA_character_, url = NA_character_, doi = NA_character_, title = NA_character_, score = NA_real_)
  doi <- norm_doi(doi)
  q <- if (!is.na(doi)) paste0("doi:\"", doi, "\"") else if (!is.na(title) && title != "") paste0("title:(\"", gsub("[\"\\\\]", " ", title), "\")") else return(none)
  r <- getter("https://api.core.ac.uk/v3/search/works",
    query = list(q = q, limit = 5), rate = 1,
    headers = list(Authorization = paste("Bearer", key))
  )
  if (r$code != 200 || length(r$body$results) == 0) {
    return(none)
  }
  res <- r$body$results
  sims <- vapply(res, function(h) oa_title_sim(title, h$title %||% ""), numeric(1))
  if (!is.na(doi)) {
    hit <- which(vapply(res, function(h) identical(norm_doi(h$doi %||% NA), doi), logical(1)))
    i <- if (length(hit)) hit[1] else NA_integer_
    if (is.na(i)) {
      return(none)
    }
  } else {
    i <- which.max(sims)
    if (sims[i] < min_sim) {
      return(none)
    }
  }
  h <- res[[i]]
  lic <- h$license %||% h$publisher %||% NA_character_
  list(
    found = TRUE, abstract = h$abstract %||% NA_character_, license = if (is.list(lic)) NA_character_ else lic,
    url = h$downloadUrl %||% h$sourceFulltextUrls[[1]] %||% NA_character_, doi = h$doi %||% NA_character_,
    title = h$title %||% NA_character_, score = if (is.na(sims[i])) NA_real_ else sims[i]
  )
}

#' Download an open-access PDF to a temporary file
#' @return Path, or `NULL` when it is not a PDF, too large, or the request fails.
#' @noRd
oa_download_pdf <- function(url, max_mb = 30) {
  tryCatch(
    {
      f <- tempfile(fileext = ".pdf")
      resp <- httr2::request(url) |>
        httr2::req_user_agent("hosyana-review-recovery (R httr2)") |>
        httr2::req_timeout(60) |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform(path = f)
      ok <- httr2::resp_status(resp) == 200 && file.exists(f) && file.size(f) > 1000 && file.size(f) < max_mb * 1e6 &&
        identical(readBin(f, "raw", 4), charToRaw("%PDF"))
      if (ok) f else NULL
    },
    error = function(e) NULL
  )
}

#' Lead text of a PDF, with a check that it belongs to the record
#'
#' @param path PDF path.
#' @param title Record title; at least 60 % of its words must occur in the lead text.
#' @param n_chars Characters kept.
#' @return `list(status, text)`; status is `ok`, `no_text_layer_needs_ocr`,
#'   `title_not_in_text_wrong_pdf` or `pdf_unreadable`.
#' @noRd
oa_pdf_lead_text <- function(path, title, n_chars = 3000) {
  if (!requireNamespace("pdftools", quietly = TRUE)) {
    stop("Package 'pdftools' is needed to read PDFs.", call. = FALSE)
  }
  p <- tryCatch(pdftools::pdf_text(path), error = function(e) NULL)
  if (is.null(p)) {
    return(list(status = "pdf_unreadable", text = NA_character_))
  }
  txt <- stringr::str_squish(paste(utils::head(p, 3), collapse = " "))
  if (nchar(txt) < 300) {
    return(list(status = "no_text_layer_needs_ocr", text = NA_character_))
  }
  w <- unique(strsplit(norm_title(title), " ")[[1]])
  w <- w[nchar(w) > 2]
  if (length(w) >= 2 && mean(w %in% strsplit(norm_title(txt), " ")[[1]]) < 0.6) {
    return(list(status = "title_not_in_text_wrong_pdf", text = NA_character_))
  }
  list(status = "ok", text = substr(txt, 1, n_chars))
}

#' Records that open-access recovery should try
#'
#' The records without usable text (`text_available_for_coding` is `FALSE`), those
#' with a DOI first, then the rest (title search). Records already in the cache
#' directory are left out, so a run can be resumed.
#'
#' @param analysis_csv Path to `analysis_table.csv` (v2).
#' @param cache_dir Directory of per-record cache files.
#' @param types Record types to include; `NULL` = all.
#' @return A tibble with `id`, `key`, `type`, `year`, `title`, `doi`.
#' @family recovery
#' @export
oa_targets <- function(analysis_csv = here::here("data", "analysis", "v2", "analysis_table.csv"),
                       cache_dir = here::here("data", "fulltext", "v2", "oa_recovery"),
                       types = NULL) {
  at <- read_csv(analysis_csv, show_col_types = FALSE) |>
    mutate(id = as.character(id), doi = norm_doi(doi_final_v2)) |>
    filter(!text_available_for_coding)
  if (!is.null(types)) at <- filter(at, type %in% types)
  done <- sub("\\.json$", "", list.files(cache_dir, pattern = "\\.json$"))
  at |>
    filter(!id %in% done) |>
    arrange(is.na(doi), id) |>
    select(id, key, type, year, title, doi)
}

#' Open-access recovery of text for records without an abstract (Unpaywall and CORE)
#'
#' @description
#' For each record without usable text, asks Unpaywall (free; contact e-mail only)
#' and CORE (free API key) by DOI and, when there is no DOI or no hit, by title.
#' Only legally open-access material is used: a CORE abstract, or the first pages
#' of an open-access PDF that Unpaywall/CORE point to (checked against the title).
#' PDFs are not stored; only the lead text (3,000 characters) and the answers.
#'
#' * Cache: one JSON file per record in `cache_dir`; existing files are never
#'   overwritten, so a stopped run resumes where it ended.
#' * Results: one row per record is appended to `results_csv`; existing rows are
#'   never changed or removed.
#' * Rate limit: `rate` requests per second (default 1) plus the limits in the
#'   query functions.
#' * `dry_run = TRUE` makes no request and writes nothing; it returns the plan.
#' * `n_max` limits the number of records, for a pilot (e.g. `n_max = 25`).
#'
#' `status` is one of `recovered_abstract` (CORE abstract of at least 200
#' characters, title matched), `recovered_lead_text` (open-access PDF lead text;
#' needs the same human check as other lead-text extracts), `oa_found_no_text`
#' (open access, but no abstract or readable PDF), `not_found`, or
#' `skipped_no_credentials` (no e-mail and no key: nothing could be asked; such
#' records are not cached).
#'
#' @param analysis_csv Path to `analysis_table.csv` (v2).
#' @param cache_dir Per-record cache directory.
#' @param results_csv Output table, appended to.
#' @param n_max Maximum number of records in this run.
#' @param dry_run Plan only, no network and no writes.
#' @param email,core_key Credentials; default [oa_email()] and `CORE_API_KEY`.
#' @param use_title Also search by title when there is no DOI or no DOI hit.
#' @param fetch_pdf Read the lead text of open-access PDFs.
#' @param rate Maximum requests per second (applies to calls made via `getter`).
#' @param types Record types to include; `NULL` = all.
#' @param getter,downloader Replaceable HTTP functions (used by the tests).
#' @param today Retrieval date.
#' @return Invisibly, the new rows (or the plan when `dry_run`).
#' @family recovery
#' @export
recover_oa <- function(analysis_csv = here::here("data", "analysis", "v2", "analysis_table.csv"),
                       cache_dir = here::here("data", "fulltext", "v2", "oa_recovery"),
                       results_csv = here::here("data", "prisma", "v2", "oa_recovery_results.csv"),
                       n_max = Inf, dry_run = FALSE, email = as.character(oa_email()),
                       core_key = Sys.getenv("CORE_API_KEY", ""), use_title = TRUE, fetch_pdf = TRUE,
                       rate = 1, types = NULL, getter = api_get, downloader = oa_download_pdf,
                       today = Sys.Date()) {
  have_email <- !is.na(email) && email != ""
  have_core <- !is.na(core_key) && core_key != ""
  tg <- oa_targets(analysis_csv, cache_dir, types)
  prev <- if (file.exists(results_csv)) read_csv(results_csv, show_col_types = FALSE, col_types = cols(.default = "c")) else NULL
  if (!is.null(prev)) tg <- filter(tg, !id %in% prev$id)
  tg <- utils::head(tg, n_max)
  tg$planned_unpaywall <- have_email & (!is.na(tg$doi) | use_title)
  tg$planned_core <- have_core
  tg$planned_by <- ifelse(is.na(tg$doi), "title", "doi")
  if (dry_run) {
    message(sprintf(
      "Dry run: %d records (%d with DOI); Unpaywall %s, CORE %s; no requests made.",
      nrow(tg), sum(!is.na(tg$doi)), if (have_email) "ready" else "NOT available (set UNPAYWALL_EMAIL)",
      if (have_core) "ready" else "NOT available (set CORE_API_KEY)"
    ))
    return(invisible(tg))
  }
  if (!have_email && !have_core) {
    message("Neither UNPAYWALL_EMAIL nor CORE_API_KEY is set; nothing asked. See docs/recovery_howto.md.")
    return(invisible(tg[0, ]))
  }
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  rows <- vector("list", nrow(tg))
  for (i in seq_len(nrow(tg))) {
    r <- tg[i, ]
    uw <- core <- NULL
    if (have_email && (!is.na(r$doi) || use_title)) {
      uw <- oa_query_unpaywall(r$doi, r$title, email, getter)
      if (!uw$found && !is.na(r$doi) && use_title) uw <- oa_query_unpaywall(NA, r$title, email, getter)
    }
    if (have_core) {
      core <- if (!is.na(r$doi)) oa_query_core(r$doi, r$title, core_key, getter) else list(found = FALSE)
      if (!isTRUE(core$found) && use_title) core <- oa_query_core(NA, r$title, core_key, getter)
    }
    row <- oa_pick(r, uw, core, fetch_pdf, downloader, today)
    cf <- file.path(cache_dir, paste0(r$id, ".json"))
    if (!file.exists(cf)) {
      jsonlite::write_json(list(id = r$id, retrieved = as.character(today), unpaywall = uw, core = core, row = as.list(row)), cf, auto_unbox = TRUE, null = "null", na = "null")
    }
    rows[[i]] <- row
  }
  new <- bind_rows(rows)
  if (nrow(new)) {
    all <- bind_rows(if (!is.null(prev)) mutate(prev, text_chars = as.numeric(text_chars), match_score = as.numeric(match_score)), new)
    dir.create(dirname(results_csv), showWarnings = FALSE, recursive = TRUE)
    write_csv(all, results_csv)
  }
  message(sprintf(
    "OA recovery: %d records asked; %d abstracts, %d lead texts, %d open access without text, %d not found.",
    nrow(new), sum(new$status == "recovered_abstract"), sum(new$status == "recovered_lead_text"),
    sum(new$status == "oa_found_no_text"), sum(new$status == "not_found")
  ))
  invisible(new)
}

#' Choose the best answer for one record and build its result row
#' @noRd
oa_pick <- function(r, uw, core, fetch_pdf, downloader, today) {
  base <- tibble(
    id = r$id, key = r$key, doi = r$doi, title = r$title, source = NA_character_, query = r$planned_by,
    oa_status = NA_character_, license = NA_character_, url = NA_character_, text_kind = NA_character_,
    text = NA_character_, text_chars = NA_real_, match_score = NA_real_, status = "not_found",
    retrieved = as.character(today)
  )
  title_ok <- function(x) !is.null(x) && isTRUE(x$found) && (is.na(r$doi) || is.na(x$doi) || identical(norm_doi(x$doi), r$doi)) &&
    oa_title_sim(r$title, x$title %||% "") >= 0.8
  ab <- if (!is.null(core) && isTRUE(core$found) && title_ok(core)) core$abstract else NA_character_
  if (!is.na(ab) && nchar(trimws(ab)) >= 200) {
    base$source <- "core"
    base$oa_status <- if (!is.null(uw) && isTRUE(uw$found)) uw$oa_status else NA_character_
    base$license <- core$license
    base$url <- core$url
    base$text_kind <- "abstract"
    base$text <- stringr::str_squish(ab)
    base$match_score <- core$score
    base$status <- "recovered_abstract"
  } else {
    cands <- list(
      list(src = "unpaywall", url = if (!is.null(uw) && isTRUE(uw$is_oa)) uw$url_pdf else NA_character_, x = uw),
      list(src = "core", url = if (!is.null(core) && isTRUE(core$found) && title_ok(core)) core$url else NA_character_, x = core)
    )
    for (cd in cands) {
      if (is.null(cd$x) || !isTRUE(cd$x$found) || (cd$src == "unpaywall" && !isTRUE(cd$x$is_oa))) next
      if (is.na(base$source)) {
        base$source <- cd$src
        base$oa_status <- if (cd$src == "unpaywall") cd$x$oa_status else if (!is.null(uw) && isTRUE(uw$found)) uw$oa_status else NA_character_
        base$license <- cd$x$license
        base$url <- if (!is.na(cd$url)) cd$url else cd$x$url
        base$match_score <- cd$x$score
        base$status <- "oa_found_no_text"
      }
      if (fetch_pdf && !is.na(cd$url) && grepl("\\.pdf($|\\?)|pdf", cd$url, ignore.case = TRUE)) {
        f <- downloader(cd$url)
        if (!is.null(f)) {
          lt <- oa_pdf_lead_text(f, r$title)
          unlink(f)
          if (lt$status == "ok") {
            base$source <- cd$src
            base$url <- cd$url
            base$license <- cd$x$license
            base$text_kind <- "pdf_lead_text"
            base$text <- lt$text
            base$status <- "recovered_lead_text"
            break
          }
        }
      }
    }
  }
  base$text_chars <- nchar(base$text)
  base
}

#' Recovered open-access abstracts in the format of `abstracts_recovered.csv`
#'
#' Only `recovered_abstract` rows (CORE abstract, title and DOI matched). Lead texts
#' are excluded: they need a human check first. This function only reads; adding
#' the rows to the analysis table is a separate, reviewed step.
#'
#' @param results_csv Output of [recover_oa()].
#' @return A tibble with `id`, `abstract`, `abstract_source`, `url`, `license`.
#' @family recovery
#' @export
oa_recovered_abstracts <- function(results_csv = here::here("data", "prisma", "v2", "oa_recovery_results.csv")) {
  if (!file.exists(results_csv)) {
    return(tibble(id = character(), abstract = character(), abstract_source = character(), url = character(), license = character()))
  }
  read_csv(results_csv, show_col_types = FALSE, col_types = cols(.default = "c")) |>
    filter(status == "recovered_abstract") |>
    transmute(id, abstract = text, abstract_source = paste0("oa_recovery_", source), url, license)
}
