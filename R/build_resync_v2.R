#' Classify snapshot-included records after the Zotero re-sync
#'
#' @description
#' Pure helper behind [build_resync_v2()]. Of the records the snapshot pipeline
#' included, those that are now removed from Zotero or retracted are excluded;
#' records only moved to another Zotero collection stay in (flagged). A record that
#' is both retracted and removed is counted once, as removed.
#'
#' @param master Data frame read from `records_master_v2.csv` (needs `status`,
#'   `zotero_status`, `retracted`).
#' @return A character vector, one element per row: `"removed_from_zotero"`,
#'   `"retracted"`, `"moved_out_flagged"`, `"retained"` (snapshot-included, no
#'   re-sync problem), `"new_unscreened"` or `"not_included"`.
#' @family prisma
#' @export
resync_class <- function(master) {
  inc <- master$status == "included"
  ret <- as.logical(master$retracted) %in% TRUE
  dplyr::case_when(
    master$status == "new_unscreened" ~ "new_unscreened",
    !inc ~ "not_included",
    master$zotero_status == "removed_from_zotero" ~ "removed_from_zotero",
    ret ~ "retracted",
    master$zotero_status == "moved_out_of_export_collections" ~ "moved_out_flagged",
    TRUE ~ "retained"
  )
}

#' Identification route of each record
#'
#' @description
#' Pure helper behind [build_resync_v2()]. Records added to Zotero after the snapshot
#' were found in the reference lists of already-included sources (citation chasing,
#' PRISMA 2020 "other methods"); every other record came from the database/Zotero
#' import.
#'
#' @param master Data frame with a `status` column (as for [resync_class()]).
#' @return A character vector: `"citation_chasing"` or `"zotero_import"`.
#' @family prisma
#' @export
identification_route <- function(master) {
  ifelse(resync_class(master) == "new_unscreened", "citation_chasing", "zotero_import")
}

#' Drop gold-sample records that were removed from Zotero or retracted
#'
#' @description
#' Pure helper behind [build_resync_v2()]. Records are only dropped, never
#' replaced: the final gold draw comes later. Records moved to another Zotero
#' collection are kept and flagged.
#'
#' @param gold Gold sample with an `id` column.
#' @param master Data frame read from `records_master_v2.csv`.
#' @return A list: `kept` (gold rows kept, plus `zotero_flag`), `dropped` (gold rows
#'   dropped, plus `drop_reason`).
#' @family prisma
#' @export
drop_gold_affected <- function(gold, master) {
  cls <- resync_class(master)
  m <- master[match(gold$id, master$id), ]
  gc <- cls[match(gold$id, master$id)]
  reason <- ifelse(gc == "removed_from_zotero", "removed from Zotero (no longer in library)",
    ifelse(gc == "retracted", paste0("retracted (", m$retraction_source, ")"), NA_character_)
  )
  drop <- !is.na(reason)
  kept <- gold[!drop, , drop = FALSE]
  kept$zotero_flag <- ifelse(gc[!drop] == "moved_out_flagged", "moved_out_of_export_collections_kept", "")
  dropped <- gold[drop, , drop = FALSE]
  dropped$drop_reason <- reason[drop]
  list(kept = kept, dropped = dropped)
}

#' Re-run the PRISMA pipeline on the re-synced Zotero data (v2)
#'
#' @description
#' Applies [resync_class()] to `records_master_v2.csv` and re-runs the existing
#' pipeline steps on the retained records. Nothing existing is overwritten: all
#' outputs go to `data/prisma/v2/`, `data/analysis/v2/`, `figures/v2/` and
#' `data/gold/gold_sample_v2.csv`.
#'
#' Steps: screening counts ([prisma_counts_screening()]), abstract recovery from
#' local text and cached or free APIs ([recover_abstracts_local()],
#' [recover_abstracts_api()], [recover_abstracts_merge()]), full PRISMA counts
#' ([prisma_counts_final()]), analysis table ([build_analysis_table()]) and matrix
#' outputs ([make_matrix_outputs()]). It never calls the paid LLM screening
#' ([screen_llm_v2()]). The 73 new Zotero items are tagged `identification_route = "citation_chasing"`
#' (found in reference lists of included sources, PRISMA 2020 "other methods"). They are a
#' separate inflow, not yet screened, not counted in TOTAL included and not in the analysis table. Full-text features are not recomputed (the
#' input files are unchanged); the v1 table is filtered to the retained records.
#'
#' @param root Project root.
#' @param run_recovery If `TRUE`, re-run the lookups (local text and free APIs, Europe PMC
#'   rate-limits uncached title searches). If `FALSE` (default), re-merge the snapshot
#'   candidates of the retained records, which gives the same result.
#' @param run_matrix Run [make_matrix_outputs()].
#' @return Invisibly, a list with the retained ids, exclusions and the gold split.
#' @family prisma
#' @export
build_resync_v2 <- function(root = here::here(), run_recovery = FALSE, run_matrix = TRUE) {
  p1 <- file.path(root, "data", "prisma")
  pv <- file.path(p1, "v2")
  av <- file.path(root, "data", "analysis", "v2")
  fv <- file.path(root, "figures", "v2")
  gd <- file.path(root, "data", "gold")
  for (d in c(pv, av, fv, file.path(root, "data", "fulltext", "v2"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  rd <- function(f) readr::read_csv(f, show_col_types = FALSE, progress = FALSE)

  master <- utils::read.csv(file.path(p1, "records_master_v2.csv"), stringsAsFactors = FALSE, check.names = FALSE)
  cls <- resync_class(master)
  master$identification_route <- identification_route(master)
  keep_ids <- master$id[cls %in% c("retained", "moved_out_flagged")]
  excl <- master[cls %in% c("removed_from_zotero", "retracted"), ]
  excl$resync_reason <- ifelse(cls[cls %in% c("removed_from_zotero", "retracted")] == "removed_from_zotero",
    "removed from Zotero (no longer in library)", paste0("retracted (", excl$retraction_source, ")")
  )
  readr::write_csv(master, file.path(pv, "records_master_v2.csv"), na = "")
  readr::write_csv(
    master[master$identification_route == "citation_chasing", c("id", "key", "title", "year", "doi", "identification_route", "abstract_new")],
    file.path(pv, "citation_chasing_records.csv")
  )
  readr::write_csv(excl[, c("id", "key", "title", "doi", "zotero_status", "retraction_source", "resync_reason")], file.path(pv, "resync_exclusions.csv"))
  readr::write_csv(
    master[cls == "moved_out_flagged", c("id", "key", "title", "doi", "zotero_status", "gone_where", "retracted")],
    file.path(pv, "resync_moved_out_flagged.csv")
  )

  # ---- filtered copies of the snapshot inputs (originals untouched)
  enr <- rd(file.path(p1, "records_enriched.csv"))
  enr <- enr[enr$id %in% keep_ids, ]
  stopifnot(nrow(enr) == length(keep_ids))
  readr::write_csv(enr, file.path(pv, "records_enriched.csv"))
  rs <- rd(file.path(root, "data", "screening", "records_for_screening.csv"))
  readr::write_csv(rs[rs$id %in% keep_ids, ], file.path(pv, "records_for_screening.csv"))
  dec <- rd(file.path(p1, "doi_review_decisions.csv"))
  readr::write_csv(dec[dec$id %in% keep_ids, ], file.path(pv, "doi_review_decisions.csv"))
  ft <- rd(file.path(root, "data", "fulltext", "fulltext_features.csv"))
  readr::write_csv(ft[ft$id %in% keep_ids, ], file.path(root, "data", "fulltext", "v2", "fulltext_features.csv"))
  file.copy(file.path(p1, "api_cache_v2.rds"), file.path(pv, "api_cache_v2.rds"), overwrite = TRUE)
  for (f in c("zotero_resync_counts.csv", "zotero_resync_report.md")) file.copy(file.path(p1, f), file.path(pv, f), overwrite = TRUE)

  # ---- base counts: snapshot rows, then the re-sync stage, then TOTAL included after re-sync
  base <- rd(file.path(p1, "prisma_counts.csv"))
  snap_total <- base$n[base$item == "TOTAL included"]
  stopifnot(snap_total == sum(master$status == "included"))
  nrs <- sum(cls == "removed_from_zotero")
  nrt <- sum(cls == "retracted")
  nmv <- sum(cls == "moved_out_flagged")
  nnew <- sum(cls == "new_unscreened")
  new <- master[cls == "new_unscreened", ]
  n_new_abs <- sum(!is.na(new$abstract_new) & nzchar(new$abstract_new))
  rows <- function(stage, item, n, source) data.frame(stage = stage, item = item, n = n, source = source)
  base$item[base$item == "TOTAL included"] <- "Included, snapshot total (before Zotero re-sync)"
  v2c <- rbind(
    base,
    rows("resync", "Zotero re-sync: removed from Zotero (were included)", nrs, "records_master_v2.csv"),
    rows("resync", "Zotero re-sync: retracted per Crossref/Zotero (were included)", nrt, "records_master_v2.csv"),
    rows("resync", "Zotero re-sync: moved to other collection, kept and flagged (were included)", nmv, "records_master_v2.csv"),
    rows("other_methods", "Other methods: added from reference lists of included sources (citation chasing), not yet screened", nnew, "records_master_v2.csv"),
    rows("other_methods", "Other methods: citation chasing, with abstract", n_new_abs, "records_master_v2.csv"),
    rows("other_methods", "Other methods: citation chasing, without abstract", nnew - n_new_abs, "records_master_v2.csv"),
    rows("included", "TOTAL included", snap_total - nrs - nrt, "this script")
  )
  stopifnot(v2c$n[v2c$item == "TOTAL included"] == length(keep_ids))
  readr::write_csv(v2c, file.path(pv, "prisma_counts.csv"))

  # ---- existing pipeline steps on the retained records
  prisma_counts_screening(
    counts_file = file.path(pv, "prisma_counts.csv"), records_file = file.path(pv, "records_for_screening.csv"),
    out_file = file.path(pv, "prisma_counts_screening.csv"), queue_file = file.path(pv, "fulltext_queue.csv")
  )
  if (run_recovery) {
    recover_abstracts_local(file.path(pv, "records_enriched.csv"), out_csv = file.path(pv, "abstracts_local_candidates.csv"))
    recover_abstracts_api(
      file.path(pv, "records_enriched.csv"),
      local_csv = file.path(pv, "abstracts_local_candidates.csv"), cache_file = file.path(pv, "api_cache_v2.rds"),
      out_csv = file.path(pv, "abstracts_api_candidates.csv")
    )
    recover_abstracts_merge(
      file.path(pv, "records_enriched.csv"), file.path(pv, "abstracts_local_candidates.csv"),
      file.path(pv, "abstracts_api_candidates.csv"), file.path(root, "data", "fulltext", "v2", "fulltext_features.csv"), pv
    )
  } else {
    # the retained records' inputs are unchanged, so re-merging the snapshot candidates for them gives the same recovery
    for (f in c("abstracts_local_candidates.csv", "abstracts_api_candidates.csv")) {
      cand <- rd(file.path(p1, f))
      readr::write_csv(cand[cand$id %in% keep_ids, ], file.path(pv, f))
    }
    recover_abstracts_merge(
      file.path(pv, "records_enriched.csv"), file.path(pv, "abstracts_local_candidates.csv"),
      file.path(pv, "abstracts_api_candidates.csv"), file.path(root, "data", "fulltext", "v2", "fulltext_features.csv"), pv
    )
  }
  prisma_counts_final(
    counts_file = file.path(pv, "prisma_counts.csv"), enriched_file = file.path(pv, "records_enriched.csv"),
    decisions_file = file.path(pv, "doi_review_decisions.csv"), out_file = file.path(pv, "prisma_counts_full.csv")
  )
  build_analysis_table(
    enriched_v2_file = file.path(pv, "records_enriched_v2.csv"),
    features_file = file.path(root, "data", "fulltext", "v2", "fulltext_features.csv"),
    review_queue_file = file.path(pv, "abstracts_review_queue.csv"), out_file = file.path(av, "analysis_table.csv")
  )
  if (run_matrix) make_matrix_outputs(analysis_table = file.path(av, "analysis_table.csv"), fig_dir = fv, out_dir = av)

  # ---- gold sample v2: drop removed/retracted records, never redraw
  gold <- utils::read.csv(file.path(gd, "gold_sample.csv"), stringsAsFactors = FALSE, check.names = FALSE)
  g <- drop_gold_affected(gold, master)
  dr <- g$dropped
  dr$zotero_status <- master$zotero_status[match(dr$id, master$id)]
  utils::write.csv(g$kept, file.path(gd, "gold_sample_v2.csv"), row.names = FALSE, na = "NA")
  utils::write.csv(dr[, c("gold_no", "id", "key", "title", "family_stratum", "triage", "cell", "zotero_status", "drop_reason")],
    file.path(gd, "gold_sample_v2_dropped.csv"),
    row.names = FALSE
  )
  message("gold sample: ", nrow(gold), " -> ", nrow(g$kept), "; dropped strata:")
  print(table(dr$family_stratum))

  invisible(list(keep_ids = keep_ids, exclusions = excl, gold = g))
}
