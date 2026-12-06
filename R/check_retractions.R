#' Retraction check for the snapshot records and live Zotero items
#'
#' @description
#' Retraction check for all included snapshot records and live-Zotero items in the
#' export collections. Sources: (a) Zotero retraction flag / title-extra-tag text
#' (`zotero_live_items.csv`), (b) Crossref `updated-by` / `update-to` (incl.
#' Retraction Watch data), batched DOI lookups, polite pool, cached. Needs
#' [resync_zotero()] to have been run. Makes network requests to Crossref.
#'
#' @param prisma_dir Directory with `records_enriched_v2.csv`,
#'   `zotero_resync_matches.csv` and `zotero_live_items.csv`; the output
#'   `retractions_flagged.csv` and the Crossref cache are written here too.
#' @param mailto E-mail address for the Crossref polite pool. Defaults to env
#'   `CROSSREF_MAILTO`.
#'
#' @return Invisibly, the flagged-rows data frame (also written to
#'   `retractions_flagged.csv`).
#' @export
check_retractions <- function(prisma_dir = here::here("data", "prisma"),
                              mailto = Sys.getenv("CROSSREF_MAILTO", "cory.whitney@uni-bonn.de")) {
  cache_f <- file.path(prisma_dir, "crossref_retraction_cache.rds")
  cache <- if (file.exists(cache_f)) readRDS(cache_f) else list()

  enr <- read.csv(file.path(prisma_dir, "records_enriched_v2.csv"), stringsAsFactors = FALSE)
  mm <- read.csv(file.path(prisma_dir, "zotero_resync_matches.csv"), stringsAsFactors = FALSE)
  live <- read.csv(file.path(prisma_dir, "zotero_live_items.csv"), stringsAsFactors = FALSE)
  inc <- data.frame(id = enr$id, key = enr$key, title = enr$title, doi = norm_doi(enr$doi_final_v2), src = "snapshot_included")
  lv <- data.frame(id = NA, key = live$key, title = live$title, doi = norm_doi(live$doi), src = "live_zotero")
  dois <- unique(na.omit(c(inc$doi, lv$doi)))
  todo <- setdiff(dois, names(cache))
  message(length(dois), " DOIs, ", length(todo), " not cached")

  batches <- split(todo, ceiling(seq_along(todo) / 30))
  ua <- paste0("23_Hosyana_Review retraction check (mailto:", mailto, ")")
  # one GET; NULL on connection errors, any HTTP status is returned as a response
  http_get <- function(url, query) {
    tryCatch(
      do.call(httr2::req_url_query, c(list(httr2::request(url)), query)) |>
        httr2::req_timeout(60) |> httr2::req_user_agent(ua) |>
        httr2::req_error(is_error = \(r) FALSE) |> httr2::req_perform(),
      error = function(e) NULL
    )
  }
  for (b in seq_along(batches)) {
    d <- batches[[b]]
    f <- paste0("doi:", d, collapse = ",")
    r <- if (any(grepl("[,|]", d))) {
      NULL
    } else {
      http_get("https://api.crossref.org/works", list(
        filter = f, rows = 100, mailto = mailto,
        select = "DOI,updated-by,update-to,title"
      ))
    }
    got <- list()
    if (!is.null(r) && httr2::resp_status(r) == 200) {
      for (it in httr2::resp_body_json(r, simplifyVector = FALSE)$message$items) got[[tolower(it$DOI)]] <- it
    } else { # odd DOIs (commas etc.) or a failed batch: one request each
      for (x in d) {
        r1 <- http_get(
          paste0("https://api.crossref.org/works/", utils::URLencode(x, reserved = TRUE)),
          list(mailto = mailto, select = "DOI,updated-by,update-to,title")
        )
        if (!is.null(r1) && httr2::resp_status(r1) == 200) {
          got[[x]] <- httr2::resp_body_json(r1, simplifyVector = FALSE)$message
        } else if (is.null(r1) || httr2::resp_status(r1) != 404) {
          message("lookup failed for ", x)
          next
        }
        Sys.sleep(0.3)
      }
    }
    for (x in d) if (!is.null(got[[x]])) cache[[x]] <- got[[x]] else if (!(x %in% names(cache))) cache[[x]] <- list(not_found = TRUE)
    if (b %% 10 == 0) {
      saveRDS(cache, cache_f)
      message("batch ", b, "/", length(batches))
    }
    Sys.sleep(1)
  }
  saveRDS(cache, cache_f)

  bad <- c("retraction", "withdrawal", "removal")
  eoc <- c("expression_of_concern")
  info <- function(doi) {
    it <- cache[[doi]]
    if (is.null(it) || isTRUE(it$not_found)) {
      return(NULL)
    }
    ub <- it[["updated-by"]]
    ut <- it[["update-to"]]
    types_ub <- vapply(ub, function(u) u$type %||% "", "")
    types_ut <- vapply(ut, function(u) u$type %||% "", "")
    ttl <- paste(unlist(it$title), collapse = " ")
    notice_title <- grepl("^(retraction|retracted|withdrawn|notice of retraction|withdrawal)", ttl, ignore.case = TRUE)
    hit <- any(types_ub %in% bad) || any(types_ut %in% bad) || notice_title
    concern <- any(types_ub %in% eoc) || any(types_ut %in% eoc)
    if (!hit && !concern) {
      return(NULL)
    }
    data.frame(
      doi = doi, crossref_retracted = hit, crossref_concern_only = !hit && concern,
      relation = if (any(types_ut %in% bad) || notice_title) "retraction_notice_or_marked_retracted" else "work_has_retraction_update",
      update_types = paste(unique(c(types_ub, types_ut)), collapse = "; "),
      update_dois = paste(unique(c(vapply(ub, function(u) u$DOI %||% "", ""), vapply(ut, function(u) u$DOI %||% "", ""))), collapse = "; "),
      update_sources = paste(unique(c(vapply(ub, function(u) u$source %||% "", ""), vapply(ut, function(u) u$source %||% "", ""))), collapse = "; "),
      crossref_title = ttl, stringsAsFactors = FALSE
    )
  }
  cr <- do.call(rbind, lapply(names(cache), info))
  cr <- if (is.null(cr)) data.frame(doi = character(), crossref_retracted = logical()) else cr

  # Zotero-side flags
  zf <- live[live$zotero_retracted_flag | live$retract_text, ]
  zf <- data.frame(doi = norm_doi(zf$doi), zotero_key = as.character(zf$key), zotero_title = as.character(zf$title), zotero_flag = rep(TRUE, nrow(zf)))

  out <- list()
  # a flagged DOI can be the retracted work (relation=work_has...), or the notice (then the retracted work is in update_dois)
  for (i in seq_len(nrow(cr))) {
    c1 <- cr[i, ]
    targets <- if (c1$relation == "retraction_notice_or_marked_retracted") unique(c(c1$doi, tolower(strsplit(c1$update_dois, "; ")[[1]]))) else c1$doi
    for (t in targets) {
      ri <- match(t, inc$doi)
      li <- match(t, lv$doi)
      if (is.na(ri) && is.na(li)) next
      out[[length(out) + 1]] <- data.frame(
        doi = t, snapshot_id = if (is.na(ri)) NA else inc$id[ri], snapshot_key = if (is.na(ri)) NA else inc$key[ri],
        title = if (!is.na(ri)) inc$title[ri] else lv$title[li], in_snapshot_included = !is.na(ri), in_live_zotero = !is.na(li),
        concern_only = c1$crossref_concern_only, relation_via = c1$doi, relation = c1$relation, update_types = c1$update_types,
        update_sources = c1$update_sources, crossref_title = c1$crossref_title, zotero_flag = FALSE, stringsAsFactors = FALSE
      )
    }
  }
  res <- if (length(out)) do.call(rbind, out) else NULL
  for (i in seq_len(nrow(zf))) {
    k <- if (!is.na(zf$doi[i]) && !is.null(res)) match(zf$doi[i], res$doi) else NA
    if (!is.na(k)) {
      res$zotero_flag[k] <- TRUE
      next
    }
    ri <- match(zf$doi[i], inc$doi)
    res <- rbind(res, data.frame(
      doi = zf$doi[i], snapshot_id = if (is.na(ri)) NA else inc$id[ri], snapshot_key = if (is.na(ri)) NA else inc$key[ri],
      title = zf$zotero_title[i], in_snapshot_included = !is.na(ri), in_live_zotero = TRUE, concern_only = FALSE, relation_via = NA,
      relation = "zotero_flag_only", update_types = NA, update_sources = NA, crossref_title = NA, zotero_flag = TRUE, stringsAsFactors = FALSE
    ))
  }
  res <- res[!duplicated(res[, c("doi", "snapshot_id", "title")]), ]
  write.csv(res, file.path(prisma_dir, "retractions_flagged.csv"), row.names = FALSE, na = "")
  message("DOIs checked in Crossref: ", sum(!vapply(cache[dois], function(x) isTRUE(x$not_found) || is.null(x), TRUE)), " found of ", length(dois))
  if (is.null(res)) res <- data.frame(doi = character(), concern_only = logical(), in_snapshot_included = logical(), in_live_zotero = logical())
  message(
    "flagged rows: ", nrow(res), "; retracted (not concern-only) in snapshot included: ",
    sum(res$in_snapshot_included & !res$concern_only), "; in live Zotero: ", sum(res$in_live_zotero & !res$concern_only)
  )
  invisible(res)
}
