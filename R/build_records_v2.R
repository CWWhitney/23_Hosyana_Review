#' Build records_master_v2.csv from the snapshot, re-sync and retraction check
#'
#' @description
#' Builds `records_master_v2.csv` (a NEW file; `records_master.csv` and coded sheets
#' are not modified) from the snapshot + Zotero re-sync + retraction check, and
#' reports the impact on the gold sample and coder sheets. Run after
#' [resync_zotero()] and [check_retractions()]. Uses free, cached lookups only
#' (Zotero abstract field, then OpenAlex / Crossref by DOI or exact-ish title), so it
#' makes network requests for new items without a Zotero abstract.
#'
#' @param prisma_dir Directory with `records_master.csv`, `zotero_resync_matches.csv`,
#'   `zotero_live_items.csv` and `retractions_flagged.csv`; outputs are written here.
#' @param gold_dir Directory with `gold_sample.csv` and `human_sheets/*.xlsx`.
#' @param coder_sheets_dir Directory with the screening coder sheets (`*.xlsx`).
#' @param zotero_sqlite Path to `zotero.sqlite` (read-only copy). Defaults to env
#'   `ZOTERO_SQLITE`, else `~/Zotero/zotero.sqlite`.
#' @param mailto E-mail address for the OpenAlex / Crossref polite pool. Defaults to
#'   env `CROSSREF_MAILTO`.
#'
#' @return Invisibly, a list with `records` (the v2 table), `impact_summary` and
#'   `counts` (the re-sync counts for the PRISMA flow).
#' @export
build_records_v2 <- function(prisma_dir = here::here("data", "prisma"),
                             gold_dir = here::here("data", "gold"),
                             coder_sheets_dir = here::here("data", "screening", "coder_sheets"),
                             zotero_sqlite = Sys.getenv("ZOTERO_SQLITE", path.expand("~/Zotero/zotero.sqlite")),
                             mailto = Sys.getenv("CROSSREF_MAILTO", "cory.whitney@uni-bonn.de")) {
  snap <- read.csv(file.path(prisma_dir, "records_master.csv"), stringsAsFactors = FALSE, check.names = FALSE)
  mt <- read.csv(file.path(prisma_dir, "zotero_resync_matches.csv"), stringsAsFactors = FALSE)
  live <- read.csv(file.path(prisma_dir, "zotero_live_items.csv"), stringsAsFactors = FALSE)
  ret <- read.csv(file.path(prisma_dir, "retractions_flagged.csv"), stringsAsFactors = FALSE)
  stopifnot(identical(snap$id, mt$id))

  # ---- status columns on snapshot records
  snap$zotero_status <- ifelse(mt$zotero_status == "unchanged", "unchanged",
    ifelse(mt$zotero_status == "edited_in_zotero", "edited_in_zotero",
      ifelse(mt$gone_where == "in_other_collection_only", "moved_out_of_export_collections", "removed_from_zotero")
    )
  )
  snap$live_key <- mt$live_key
  snap$live_title <- mt$live_title
  snap$live_doi <- mt$live_doi
  snap$gone_where <- mt$gone_where
  snap$retracted <- FALSE
  snap$retraction_source <- NA_character_
  rk <- ret[!ret$concern_only, ]
  hit <- which(snap$id %in% rk$snapshot_id)
  snap$retracted[hit] <- TRUE
  snap$retraction_source[hit] <- vapply(snap$id[hit], function(i) {
    r <- rk[rk$snapshot_id == i, ][1, ]
    paste0(if (r$zotero_flag) "zotero+" else "", "crossref:", r$update_sources)
  }, "")
  # live items flagged by Zotero that map to a snapshot record
  zr <- which(mt$live_retracted & !snap$retracted)
  snap$retracted[zr] <- TRUE
  snap$retraction_source[zr] <- "zotero"
  snap$status_v2 <- snap$status
  snap$status_v2[snap$status == "included" & snap$retracted] <- "included_RETRACTED_review"
  snap$status_v2[snap$status == "included" & snap$zotero_status == "removed_from_zotero"] <- "included_REMOVED_FROM_ZOTERO_review"
  snap$status_v2[snap$status == "included" & snap$zotero_status %in% c("edited_in_zotero", "moved_out_of_export_collections")] <-
    paste0("included_", snap$zotero_status[snap$status == "included" & snap$zotero_status %in% c("edited_in_zotero", "moved_out_of_export_collections")], "_check")
  snap$retracted_and_removed <- snap$retracted & snap$zotero_status == "removed_from_zotero"
  snap$abstract_new <- NA_character_
  snap$abstract_new_source <- NA_character_

  # ---- new live items
  new <- live[!live$itemID %in% mt$live_id, ]
  full <- read.csv(file.path(prisma_dir, "zotero_live_items.csv"), stringsAsFactors = FALSE)
  tmp <- tempfile(fileext = ".sqlite")
  file.copy(zotero_sqlite, tmp)
  con <- DBI::dbConnect(RSQLite::SQLite(), tmp, flags = RSQLite::SQLITE_RO)
  ab <- DBI::dbGetQuery(con, "SELECT d.itemID, v.value FROM itemData d JOIN fields f USING(fieldID) JOIN itemDataValues v USING(valueID) WHERE f.fieldName='abstractNote'")
  au <- DBI::dbGetQuery(con, "SELECT ic.itemID, c.lastName, c.firstName FROM itemCreators ic JOIN creators c USING(creatorID) WHERE ic.creatorTypeID IN (SELECT creatorTypeID FROM creatorTypes WHERE creatorType IN ('author','editor')) ORDER BY ic.itemID, ic.orderIndex")
  DBI::dbDisconnect(con)
  unlink(tmp)
  au$nm <- ifelse(is.na(au$firstName) | au$firstName == "", au$lastName, paste0(au$lastName, ", ", au$firstName))
  auth <- tapply(au$nm, au$itemID, paste, collapse = " and ")
  tmap <- c(
    journalArticle = "article", book = "book", bookSection = "incollection", report = "techreport", webpage = "online",
    thesis = "phdthesis", document = "misc", conferencePaper = "inproceedings"
  )
  nid <- max(snap$id) + seq_len(nrow(new))
  nr <- data.frame(
    id = nid, key = paste0("zotero:", new$key), type = ifelse(is.na(tmap[new$type]), "misc", tmap[new$type]),
    source_file = paste0(sub(",.*$", "", new$collections), ".bib"), year = new$year, title = new$title,
    author = unname(auth[as.character(new$itemID)]), journal = new$journal, doi = new$doi, status = "new_unscreened",
    reason = paste0("new_in_zotero_added_", substr(new$dateAdded, 1, 10)), stringsAsFactors = FALSE
  )
  add <- setdiff(names(snap), names(nr))
  for (a in add) nr[[a]] <- NA
  nr$zotero_status <- "new"
  nr$live_key <- new$key
  nr$live_title <- new$title
  nr$live_doi <- new$doi
  nr$retracted <- new$zotero_retracted_flag | new$retract_text
  nr$status_v2 <- "new_unscreened"
  nr$retracted_and_removed <- FALSE
  nr$gone_where <- NA
  nr$retracted <- nr$retracted | (!is.na(nr$doi) & nr$doi %in% rk$doi)
  nr$retraction_source[nr$retracted] <- "zotero_or_crossref"

  # ---- cheap abstracts for the new items (Zotero field, OpenAlex, Crossref; cached)
  cache_f <- file.path(prisma_dir, "resync_abstract_cache.rds")
  cache <- if (file.exists(cache_f)) readRDS(cache_f) else list()
  zab <- setNames(ab$value, ab$itemID)[as.character(new$itemID)]
  nr$abstract_new <- unname(zab)
  nr$abstract_new_source <- ifelse(!is.na(zab) & nchar(zab) >= 50, "zotero", NA)
  nr$abstract_new[is.na(nr$abstract_new_source)] <- NA
  oa_abs <- function(ii) {
    if (is.null(ii)) {
      return(NA_character_)
    }
    w <- character()
    for (k in names(ii)) for (p in unlist(ii[[k]])) w[p + 1] <- k
    paste(w[!is.na(w)], collapse = " ")
  }
  ua <- paste0("23_Hosyana_Review resync (mailto:", mailto, ")")
  get_json <- function(url, q) {
    r <- tryCatch(
      do.call(httr2::req_url_query, c(list(httr2::request(url)), q)) |>
        httr2::req_timeout(30) |> httr2::req_user_agent(ua) |> httr2::req_error(is_error = \(r) FALSE) |> httr2::req_perform(),
      error = function(e) NULL
    )
    if (is.null(r) || httr2::resp_status(r) != 200) {
      return(NULL)
    }
    httr2::resp_body_json(r, simplifyVector = FALSE)
  }
  for (i in which(is.na(nr$abstract_new_source))) {
    ck <- nr$key[i]
    if (!is.null(cache[[ck]])) {
      res <- cache[[ck]]
    } else {
      res <- list(abs = NA_character_, src = NA_character_, doi = NA_character_)
      d <- nr$doi[i]
      if (!is.na(d)) {
        j <- get_json(paste0("https://api.openalex.org/works/https://doi.org/", d), list(mailto = mailto))
        if (!is.null(j) && !is.null(j$abstract_inverted_index)) res <- list(abs = oa_abs(j$abstract_inverted_index), src = "openalex_doi", doi = d)
        if (is.na(res$abs)) {
          j <- get_json(paste0("https://api.crossref.org/works/", utils::URLencode(d, reserved = TRUE)), list(mailto = mailto))
          a <- j$message$abstract
          if (!is.null(a)) res <- list(abs = gsub("<[^>]+>", " ", a), src = "crossref_doi", doi = d)
        }
      } else if (!is.na(nr$title[i])) {
        j <- get_json("https://api.openalex.org/works", list(search = nr$title[i], `per-page` = 3, mailto = mailto))
        for (w in j$results) {
          if (stringdist::stringsim(norm_title(w$title), norm_title(nr$title[i]), "jw") >= 0.95 && !is.null(w$abstract_inverted_index)) {
            res <- list(abs = oa_abs(w$abstract_inverted_index), src = "openalex_title", doi = sub("^https://doi.org/", "", w$doi %||% ""))
            break
          }
        }
      }
      cache[[ck]] <- res
      Sys.sleep(0.2)
    }
    if (!is.na(res$abs) && nchar(res$abs) >= 50) {
      nr$abstract_new[i] <- trimws(gsub("\\s+", " ", res$abs))
      nr$abstract_new_source[i] <- res$src
      if (is.na(nr$doi[i]) && nzchar(res$doi %||% "")) nr$doi[i] <- res$doi
    }
  }
  saveRDS(cache, cache_f)

  v2 <- rbind(snap[, names(nr)], nr)
  write.csv(v2, file.path(prisma_dir, "records_master_v2.csv"), row.names = FALSE, na = "")

  # ---- impact on gold sample and coder sheets (matched by id, or by normalised title for xlsx sheets)
  aff <- v2[v2$zotero_status %in% c("removed_from_zotero", "moved_out_of_export_collections", "edited_in_zotero") | v2$retracted, ]
  aff <- aff[aff$zotero_status != "new", ]
  nt_all <- norm_title(v2$title)
  imp <- list()
  stats <- list()
  chk <- function(label, ids, total) {
    a <- aff[aff$id %in% ids, ]
    stats[[label]] <<- data.frame(
      set = label, records = total, removed_from_zotero = sum(a$zotero_status == "removed_from_zotero"),
      moved_out = sum(a$zotero_status == "moved_out_of_export_collections"), edited = sum(a$zotero_status == "edited_in_zotero"),
      retracted = sum(a$retracted), stringsAsFactors = FALSE
    )
    if (nrow(a)) {
      imp[[label]] <<- data.frame(
        set = label, id = a$id, key = a$key, title = a$title, zotero_status = a$zotero_status, retracted = a$retracted,
        live_title = a$live_title, stringsAsFactors = FALSE
      )
    }
  }
  g <- read.csv(file.path(gold_dir, "gold_sample.csv"), stringsAsFactors = FALSE)
  chk("gold_sample.csv", g$id, nrow(g))
  by_title <- function(f, sheet) {
    d <- as.data.frame(readxl::read_excel(f, sheet = sheet))
    m <- match(norm_title(d$title), nt_all)
    list(ids = v2$id[na.omit(m)], n = nrow(d), unmatched = sum(is.na(m)))
  }
  for (f in list.files(file.path(gold_dir, "human_sheets"), full.names = TRUE, pattern = "xlsx$")) {
    sh <- readxl::excel_sheets(f)[1]
    r <- by_title(f, sh)
    chk(paste0("gold_human_sheet:", basename(f)), r$ids, r$n)
  }
  for (f in list.files(coder_sheets_dir, full.names = TRUE, pattern = "xlsx$")) {
    sh <- readxl::excel_sheets(f)[1]
    r <- by_title(f, sh)
    chk(paste0("coder_sheet:", basename(f)), r$ids, r$n)
  }
  write.csv(do.call(rbind, imp), file.path(prisma_dir, "zotero_resync_impact.csv"), row.names = FALSE, na = "")
  st <- do.call(rbind, stats)
  write.csv(st, file.path(prisma_dir, "zotero_resync_impact_summary.csv"), row.names = FALSE)
  print(st)

  # ---- counts for the PRISMA flow
  inc <- snap$status == "included"
  cn <- data.frame(
    item = c(
      "Live Zotero items in export collections", "New in Zotero since snapshot", "  of new: abstract found (Zotero/OpenAlex/Crossref)",
      "Snapshot records removed from Zotero (included)", "Snapshot records moved out of export collections (included)",
      "Snapshot records edited in Zotero, matched by fuzzy title (included)", "Retracted (Zotero or Crossref), included records",
      "Retracted and removed from Zotero (included)", "Gold sample records affected (removed or retracted)"
    ),
    n = c(
      nrow(live), nrow(new), sum(!is.na(nr$abstract_new)),
      sum(inc & snap$zotero_status == "removed_from_zotero"), sum(inc & snap$zotero_status == "moved_out_of_export_collections"),
      sum(inc & snap$zotero_status == "edited_in_zotero"), sum(inc & snap$retracted), sum(inc & snap$retracted_and_removed),
      st$removed_from_zotero[st$set == "gold_sample.csv"] + st$retracted[st$set == "gold_sample.csv"]
    )
  )
  write.csv(cn, file.path(prisma_dir, "zotero_resync_counts.csv"), row.names = FALSE)
  print(cn)
  cat("\nnew items still without abstract:", sum(is.na(nr$abstract_new)), "\n")
  write.csv(nr[is.na(nr$abstract_new), c("id", "key", "type", "year", "title", "doi")], file.path(prisma_dir, "zotero_resync_new_missing_abstract.csv"), row.names = FALSE)
  invisible(list(records = v2, impact_summary = st, counts = cn))
}
