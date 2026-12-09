#' Attachments of the live Zotero items (read-only)
#'
#' @description
#' Pure reader behind [build_resync_v3()]. Lists the stored file attachments of non-deleted
#' Zotero items with the key of their parent item, the storage path and the path of
#' Zotero's extracted-text cache. The database is opened read-only.
#'
#' @param con A read-only DBI connection to a copy of `zotero.sqlite`.
#' @param storage Zotero `storage` directory.
#' @return A data frame: `parent_key`, `att_key`, `content_type`, `link_mode`, `added`,
#'   `file` (path of the stored file) and `ft_file` (extracted-text cache, `NA` if absent).
#' @family prisma
#' @export
zotero_attachments <- function(con, storage = path.expand("~/Zotero/storage")) {
  a <- DBI::dbGetQuery(con, "
    SELECT p.key AS parent_key, i.key AS att_key, a.contentType AS content_type, a.linkMode AS link_mode,
           a.path AS path, i.dateAdded AS added
    FROM itemAttachments a JOIN items i ON i.itemID = a.itemID JOIN items p ON p.itemID = a.parentItemID
    WHERE a.itemID NOT IN (SELECT itemID FROM deletedItems) AND a.linkMode IN (0, 1)")
  nm <- sub("^storage:", "", a$path)
  a$file <- ifelse(is.na(nm), NA_character_, file.path(storage, a$att_key, nm))
  ft <- file.path(storage, a$att_key, ".zotero-ft-cache")
  a$ft_file <- ifelse(file.exists(ft), ft, NA_character_)
  a$path <- NULL
  a
}

#' Attachment keys already present in the v2 snapshot
#'
#' @param file_fields The bib `file` field of the snapshot records (paths separated by ";").
#' @return A character vector of Zotero storage keys.
#' @family prisma
#' @export
known_attachment_keys <- function(file_fields) {
  x <- unlist(regmatches(file_fields, gregexpr("storage/[A-Z0-9]{8}/", file_fields)))
  unique(sub("^storage/([A-Z0-9]{8})/$", "\\1", x))
}

#' Attachments that are new since the v2 snapshot
#'
#' @param att Output of [zotero_attachments()].
#' @param known Output of [known_attachment_keys()].
#' @return The PDF attachments whose key was not in the snapshot.
#' @family prisma
#' @export
new_attachments <- function(att, known) {
  att[!att$att_key %in% known & att$content_type %in% "application/pdf", , drop = FALSE]
}

#' Classify the outcome of the full-text search for one record
#'
#' @description
#' Pure helper behind [build_resync_v3()]. A record counts as recovered when a new PDF gives
#' either an abstract after a heading or usable full-text features.
#'
#' @param has_new_pdf Logical, the record has a new PDF attachment.
#' @param has_features Logical, usable full-text features were extracted from it.
#' @param local_source Source label of the local abstract candidate (`"zotero_fulltext"`,
#'   `"zotero_fulltext_lead"` or `NA`).
#' @param local_note Note of the local candidate (`"text_too_short"`, ...) or `NA`.
#' @return One of `"no_new_pdf"`, `"recovered_abstract"`, `"recovered_fulltext_features"`,
#'   `"lead_text_only"`, `"pdf_unusable_too_short"`, `"pdf_unusable_wrong_attachment"`.
#' @family prisma
#' @export
find_fulltext_outcome <- function(has_new_pdf, has_features, local_source, local_note) {
  dplyr::case_when(
    !has_new_pdf ~ "no_new_pdf",
    local_source %in% "zotero_fulltext" ~ "recovered_abstract",
    has_features ~ "recovered_fulltext_features",
    local_source %in% "zotero_fulltext_lead" ~ "lead_text_only",
    local_note %in% "title_not_in_text_wrong_attachment" ~ "pdf_unusable_wrong_attachment",
    TRUE ~ "pdf_unusable_too_short"
  )
}

#' Diff of the live Zotero library against the v2 snapshot
#'
#' @description
#' Pure helper behind [build_resync_v3()].
#'
#' @param live_v2,live_v3 Live-item tables (`zotero_live_items.csv` layout: `key`, `collections`,
#'   `zotero_retracted_flag`, `retract_text`, `title`).
#' @return A data frame with one row per finding: `category` (`added`, `removed`,
#'   `collections_changed`, `retraction_flag_changed`), `key`, `title`, `detail`.
#' @family prisma
#' @export
diff_live_items <- function(live_v2, live_v3) {
  out <- function(cat, d, detail) {
    if (!nrow(d)) {
      return(NULL)
    }
    data.frame(category = cat, key = d$key, title = d$title, detail = detail, stringsAsFactors = FALSE)
  }
  both <- merge(live_v2, live_v3, by = "key", suffixes = c("_v2", "_v3"))
  rt <- function(x) x$zotero_retracted_flag | x$retract_text
  rflag <- both[rt(setNames(both[c("zotero_retracted_flag_v2", "retract_text_v2")], c("zotero_retracted_flag", "retract_text"))) !=
    rt(setNames(both[c("zotero_retracted_flag_v3", "retract_text_v3")], c("zotero_retracted_flag", "retract_text"))), ]
  cchg <- both[both$collections_v2 != both$collections_v3, ]
  added <- live_v3[!live_v3$key %in% live_v2$key, ]
  removed <- live_v2[!live_v2$key %in% live_v3$key, ]
  res <- rbind(
    out("added", added, paste(added$type, added$collections)),
    out("removed", removed, paste(removed$type, removed$collections)),
    if (nrow(cchg)) out("collections_changed", data.frame(key = cchg$key, title = cchg$title_v3), paste(cchg$collections_v2, "->", cchg$collections_v3)),
    if (nrow(rflag)) out("retraction_flag_changed", data.frame(key = rflag$key, title = rflag$title_v3), "retraction flag differs")
  )
  if (is.null(res)) data.frame(category = character(), key = character(), title = character(), detail = character()) else res
}

#' First usable text of a record among several attachments
#'
#' @param files Stored attachment paths (the folder of each holds the text cache).
#' @param fun Function of one path returning a result, or `NULL` when unusable.
#' @return The first non-`NULL` result, or `NULL`.
#' @noRd
first_usable <- function(files, fun) {
  for (f in files) {
    r <- fun(f)
    if (!is.null(r)) {
      return(r)
    }
  }
  NULL
}

#' Final Zotero re-sync: snapshot v3
#'
#' @description
#' Re-syncs the project against the final Zotero library as a NEW versioned snapshot. Nothing
#' of v1/v2 is overwritten; all outputs go to `data/prisma/v3/`, `data/fulltext/v3/`,
#' `data/analysis/v3/`, `figures/v3/` and `data/gold/gold_sample_v3_check.csv`.
#'
#' 1. **Diff vs v2.** The live library (read-only copy of `zotero.sqlite`) is matched with
#'    [resync_zotero()] and compared with the v2 snapshot: added, removed, moved, retracted
#'    records, the records moved out of the export collections, and new attachments. The
#'    statuses in `records_master_v2.csv` must not change (the function stops if records were
#'    added or removed since v2: those need a decision first). The citation-chasing route tag is
#'    kept.
#' 2. **Text for new attachments only.** For records with a PDF attachment that was not in the
#'    v2 snapshot, the local text cache is read (no network, no LLM). Full-text features are added
#'    for records without features; records without an abstract are re-checked for an abstract after
#'    a heading (`local_ft_candidate()`).
#' 3. **Counts and tables.** Re-merge ([recover_abstracts_merge()]), PRISMA counts, analysis
#'    table, matrix outputs and [characterise_missing_text()] are re-run on the v3 inputs.
#'
#' `zotero_find_fulltext_results.csv` lists every v2 record without text that sat in the Zotero
#' collection `find_collection` (where "Find Available PDFs" was run) or that gained a PDF with its outcome; this is the
#' "attempted" set of the recovery protocol, because Zotero does not log which items were tried.
#'
#' @param root Project root.
#' @param zotero_sqlite Path to `zotero.sqlite` (it is copied, never written). Defaults to env
#'   `ZOTERO_SQLITE`, else `~/Zotero/zotero.sqlite`.
#' @param zotero_storage Zotero `storage` directory (attachments and text caches).
#' @param find_collection Zotero collection in which "Find Available PDFs" was run.
#' @param run_matrix Run [make_matrix_outputs()].
#' @return Invisibly, a list with `diff`, `new_attachments`, `find_results`, `analysis` and `missing`.
#' @family prisma
#' @export
build_resync_v3 <- function(root = here::here(),
                            zotero_sqlite = Sys.getenv("ZOTERO_SQLITE", path.expand("~/Zotero/zotero.sqlite")),
                            find_collection = "temp_find", zotero_storage = path.expand("~/Zotero/storage"),
                            run_matrix = TRUE) {
  p1 <- file.path(root, "data", "prisma")
  p2 <- file.path(p1, "v2")
  p3 <- file.path(p1, "v3")
  f2 <- file.path(root, "data", "fulltext", "v2")
  f3 <- file.path(root, "data", "fulltext", "v3")
  a3 <- file.path(root, "data", "analysis", "v3")
  fig3 <- file.path(root, "figures", "v3")
  for (d in c(p3, f3, a3, fig3)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  rd <- function(f) readr::read_csv(f, show_col_types = FALSE, progress = FALSE)
  rdc <- function(f) utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE)

  # ---- 1. live library vs v2 (read-only copy)
  tmp <- tempfile(fileext = ".sqlite")
  stopifnot(file.copy(zotero_sqlite, tmp))
  tdir <- tempfile()
  dir.create(tdir)
  file.copy(file.path(p1, "records_master.csv"), file.path(tdir, "records_master.csv"))
  utils::capture.output(resync_zotero(prisma_dir = tdir, zotero_sqlite = tmp))
  for (f in c("zotero_live_items.csv", "zotero_resync_matches.csv", "zotero_resync_report.csv", "zotero_resync_report.md")) {
    file.copy(file.path(tdir, f), file.path(p3, f), overwrite = TRUE)
  }
  master <- rdc(file.path(p2, "records_master_v2.csv"))
  mt3 <- rdc(file.path(p3, "zotero_resync_matches.csv"))
  live2 <- rdc(file.path(p1, "zotero_live_items.csv"))
  live3 <- rdc(file.path(p3, "zotero_live_items.csv"))
  d <- diff_live_items(live2, live3)
  v1 <- master[master$identification_route == "zotero_import", ]
  st3 <- ifelse(mt3$zotero_status == "unchanged", "unchanged",
    ifelse(mt3$zotero_status == "edited_in_zotero", "edited_in_zotero",
      ifelse(mt3$gone_where == "in_other_collection_only", "moved_out_of_export_collections", "removed_from_zotero")
    )
  )
  status_changed <- v1$zotero_status != st3[match(v1$id, mt3$id)]
  if (nrow(d[d$category %in% c("added", "removed"), ]) || any(status_changed)) {
    stop(
      "Records were added, removed or moved since v2 (", sum(d$category %in% c("added", "removed")), " live items, ",
      sum(status_changed), " status changes); decide how to handle them before building v3. See `data/prisma/v3/zotero_v2_to_v3_diff.csv`."
    )
  }
  moved <- master[master$zotero_status == "moved_out_of_export_collections", c("id", "key", "title", "status", "gone_where")]
  moved$status_v3 <- st3[match(moved$id, mt3$id)]
  moved$still_in_other_collection <- moved$status_v3 == "moved_out_of_export_collections"
  readr::write_csv(moved, file.path(p3, "moved_out_status_v3.csv"))

  # ---- new attachments
  con <- DBI::dbConnect(RSQLite::SQLite(), tmp, flags = RSQLite::SQLITE_RO)
  att <- zotero_attachments(con, zotero_storage)
  retr_n <- DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM retractedItems")$n
  collmem <- DBI::dbGetQuery(con, "SELECT i.key FROM collectionItems ci JOIN collections c USING(collectionID) JOIN items i USING(itemID) WHERE c.collectionName = ?", params = list(find_collection))$key
  DBI::dbDisconnect(con)
  unlink(tmp)
  rec_all <- readRDS(file.path(p1, "records_full.rds"))
  known <- known_attachment_keys(rec_all$file)
  na <- new_attachments(att, known)
  na$id <- master$id[match(na$parent_key, master$live_key)]
  na$id[is.na(na$id)] <- master$id[match(paste0("zotero:", na$parent_key[is.na(na$id)]), master$key)]
  na$in_export <- !is.na(na$id)
  na$v2_status <- master$status[match(na$id, master$id)]
  na$route <- master$identification_route[match(na$id, master$id)]
  at2 <- rd(file.path(root, "data", "analysis", "v2", "analysis_table.csv"))
  na$v2_text_status <- at2$text_status[match(na$id, at2$id)]
  readr::write_csv(na[, c("id", "parent_key", "att_key", "added", "v2_status", "route", "v2_text_status", "in_export", "ft_file")], file.path(p3, "new_attachments.csv"))
  readr::write_csv(d, file.path(p3, "zotero_v2_to_v3_diff.csv"))

  # ---- 2. inputs copied from v2 (v1/v2 untouched), then text for new attachments
  cls <- resync_class(master)
  keep_ids <- master$id[cls %in% c("retained", "moved_out_flagged")]
  for (f in c(
    "records_enriched.csv", "records_for_screening.csv", "doi_review_decisions.csv", "abstracts_api_candidates.csv",
    "prisma_counts.csv", "citation_chasing_records.csv", "resync_exclusions.csv", "resync_moved_out_flagged.csv",
    "oa_recovery_results.csv", "ill_tracking.csv", "ill_request_list.csv", "zotero_move_back_14.csv"
  )) if (file.exists(file.path(p2, f))) file.copy(file.path(p2, f), file.path(p3, f), overwrite = TRUE)
  readr::write_csv(master, file.path(p3, "records_master_v3.csv"), na = "")

  enr <- rd(file.path(p3, "records_enriched.csv"))
  ft <- rd(file.path(f2, "fulltext_features.csv"))
  loc <- rd(file.path(p2, "abstracts_local_candidates.csv"))
  rec <- rec_all[match(keep_ids, rec_all$id), ]
  rec$title <- enr$title[match(rec$id, enr$id)]
  nr <- na[na$id %in% keep_ids & !is.na(na$file), ]
  groups <- ft_method_groups()
  todo <- unique(nr$id)
  miss <- enr$id[is.na(enr$abstract_final) | enr$abstract_final == ""]
  new_ft <- list()
  new_loc <- list()
  message("New PDFs for ", length(todo), " retained records")
  for (i in todo) {
    files <- nr$file[nr$id == i]
    ttl <- enr$title[match(i, enr$id)]
    if (!i %in% ft$id) {
      r <- first_usable(files, function(f) ft_record_features(f, ttl, groups$groups, groups$uncertain, groups$decision))
      if (!is.null(r)) {
        new_ft[[as.character(i)]] <- c(list(id = i, key = enr$key[match(i, enr$id)]), r)
      }
    }
    if (i %in% miss) {
      cands <- lapply(files, function(f) {
        ftf <- ft_file_for_record(f)
        if (is.na(ftf)) NULL else local_ft_candidate(ftf, ttl)
      })
      cands <- cands[!vapply(cands, is.null, logical(1))]
      if (length(cands)) {
        rank <- vapply(cands, function(x) match(x$source, c("zotero_fulltext", "zotero_fulltext_lead"), nomatch = 3L), 1L)
        b <- cands[[which.min(rank)]]
        new_loc[[as.character(i)]] <- dplyr::bind_cols(tibble::tibble(id = i, key = enr$key[match(i, enr$id)]), b,
          confidence = ifelse(b$source %in% "zotero_fulltext", "medium", ifelse(b$source %in% "zotero_fulltext_lead", "low", NA_character_))
        )
      }
    }
  }
  if (length(new_ft)) {
    nf <- dplyr::bind_rows(lapply(new_ft, tibble::as_tibble)) |> dplyr::mutate(dplyr::across(-c(id, key, methods_excerpt), as.numeric))
    ft <- dplyr::bind_rows(ft, nf[, names(ft)])
  }
  if (length(new_loc)) {
    nl <- dplyr::bind_rows(new_loc)
    # an abstract already recovered from an older attachment is never replaced by a weaker result
    had <- loc$id[loc$source %in% "zotero_fulltext"]
    nl <- nl[!(nl$id %in% had & !nl$source %in% "zotero_fulltext"), ]
    loc <- dplyr::bind_rows(loc[!loc$id %in% nl$id, ], nl[, names(loc)])
  }
  readr::write_csv(ft, file.path(f3, "fulltext_features.csv"))
  readr::write_csv(loc, file.path(p3, "abstracts_local_candidates.csv"))

  # ---- Zotero Find Full Text outcomes for the v2 records without text
  miss2 <- at2$id[!at2$text_available_for_coding]
  fr <- tibble::tibble(id = miss2, key = at2$key[match(miss2, at2$id)], type = at2$type[match(miss2, at2$id)])
  fr$in_find_collection <- master$live_key[match(fr$id, master$id)] %in% collmem
  fr$has_new_pdf <- fr$id %in% nr$id
  fr <- fr[fr$in_find_collection | fr$has_new_pdf, ]
  fr$has_features <- fr$id %in% as.numeric(names(new_ft))
  lc <- loc[match(fr$id, loc$id), ]
  fr$outcome <- find_fulltext_outcome(fr$has_new_pdf, fr$has_features, lc$source, lc$note)
  readr::write_csv(fr, file.path(p3, "zotero_find_fulltext_results.csv"))

  # ---- 3. merge, counts, analysis, missing-text characterisation
  recover_abstracts_merge(
    file.path(p3, "records_enriched.csv"), file.path(p3, "abstracts_local_candidates.csv"),
    file.path(p3, "abstracts_api_candidates.csv"), file.path(f3, "fulltext_features.csv"), p3
  )
  base <- rd(file.path(p3, "prisma_counts.csv"))
  stopifnot(base$n[base$item == "TOTAL included"] == length(keep_ids))
  prisma_counts_screening(
    counts_file = file.path(p3, "prisma_counts.csv"), records_file = file.path(p3, "records_for_screening.csv"),
    out_file = file.path(p3, "prisma_counts_screening.csv"), queue_file = file.path(p3, "fulltext_queue.csv")
  )
  prisma_counts_final(
    counts_file = file.path(p3, "prisma_counts.csv"), enriched_file = file.path(p3, "records_enriched.csv"),
    decisions_file = file.path(p3, "doi_review_decisions.csv"), out_file = file.path(p3, "prisma_counts_full.csv")
  )
  tab <- build_analysis_table(
    enriched_v2_file = file.path(p3, "records_enriched_v2.csv"), features_file = file.path(f3, "fulltext_features.csv"),
    review_queue_file = file.path(p3, "abstracts_review_queue.csv"), out_file = file.path(a3, "analysis_table.csv")
  )
  if (run_matrix) make_matrix_outputs(analysis_table = file.path(a3, "analysis_table.csv"), fig_dir = fig3, out_dir = a3)
  mis <- characterise_missing_text(
    analysis_csv = file.path(a3, "analysis_table.csv"), api_csv = file.path(p3, "abstracts_api_candidates.csv"),
    local_csv = file.path(p3, "abstracts_local_candidates.csv"), out_dir = p3,
    find_csv = file.path(p3, "zotero_find_fulltext_results.csv")
  )

  # ---- gold and calibration samples: flag affected records, never change the sample
  gold <- rdc(file.path(root, "data", "gold", "gold_sample.csv"))
  gcls <- cls[match(gold$id, master$id)]
  gchk <- data.frame(
    gold_no = gold$gold_no, id = gold$id, key = gold$key, in_gold_sample_v2 = gold$id %in% rdc(file.path(root, "data", "gold", "gold_sample_v2.csv"))$id,
    class_v3 = gcls, zotero_status_v3 = master$zotero_status[match(gold$id, master$id)],
    retracted = master$retracted[match(gold$id, master$id)], stringsAsFactors = FALSE
  )
  gchk <- gchk[gchk$class_v3 != "retained" | !gchk$in_gold_sample_v2, ]
  gchk$changed_since_v2 <- FALSE
  utils::write.csv(gchk, file.path(root, "data", "gold", "gold_sample_v3_check.csv"), row.names = FALSE)

  # ---- report
  tt <- table(fr$outcome)
  rep <- c(
    "# Zotero final re-sync (v3) report", "",
    paste0("Read-only copy of zotero.sqlite compared with the v2 snapshot on ", format(Sys.Date()), "."), "",
    "## Library diff vs v2",
    paste0("- Live items in the export collections: v2 ", nrow(live2), ", v3 ", nrow(live3)),
    paste0(
      "- Added ", sum(d$category == "added"), ", removed ", sum(d$category == "removed"),
      ", collections changed ", sum(d$category == "collections_changed"), ", retraction flag changed ", sum(d$category == "retraction_flag_changed")
    ),
    paste0("- Record status changes vs v2: ", sum(status_changed), "; Zotero retraction flags in the library: ", retr_n),
    paste0(
      "- The ", nrow(moved), " records moved out of the export collections (", sum(moved$status == "included"), " included): still in other collection only: ",
      sum(moved$still_in_other_collection), " (not moved back)"
    ),
    paste0("- Citation-chasing records (route kept): ", sum(master$identification_route == "citation_chasing")), "",
    "## New attachments",
    paste0("- New PDF attachments on export items: ", nrow(na[na$in_export, ]), " (", length(unique(na$id[na$in_export])), " records)"),
    paste0("- Of these, retained records: ", length(todo), "; citation-chasing: ", length(unique(na$id[na$route %in% "citation_chasing"])), "; removed/other: ", length(unique(na$id[na$in_export])) - length(todo) - length(unique(na$id[na$route %in% "citation_chasing"]))),
    paste0("- Full-text features added: ", length(new_ft), "; abstract candidates re-checked: ", length(new_loc)), "",
    paste0("## Zotero Find Full Text (records without text in v2 inside collection `", find_collection, "`)"),
    paste0("- Attempted: ", nrow(fr)),
    paste0("- ", names(tt), ": ", as.integer(tt))
  )
  writeLines(rep, file.path(p3, "zotero_v2_to_v3_report.md"))
  cat(rep, sep = "\n")
  invisible(list(diff = d, new_attachments = na, find_results = fr, analysis = tab, missing = mis))
}
