#' First four letters of the first author's last name
#'
#' Input is a BibTeX author string ("Last, First and ...") or "Last".
#' @noRd
first_author <- function(x) {
  a <- sub(" and .*$", "", as.character(x))
  a <- sub(",.*$", "", a)
  substr(gsub("[^a-z]", "", norm_title(a)), 1, 4)
}

#' Compare the records snapshot with the live Zotero library
#'
#' @description
#' Compares the records snapshot (`records_master.csv`) with the live Zotero library.
#' Read-only: the Zotero SQLite file is copied to a temp file first.
#'
#' Writes to `prisma_dir`:
#' * `zotero_live_items.csv`: live items in the export collections
#' * `zotero_resync_matches.csv`: one row per snapshot record + live match
#' * `zotero_resync_report.csv` / `.md`: new / gone / edited / metadata changes
#'
#' @param prisma_dir Directory with `records_master.csv`; outputs are written here too.
#' @param bib_dir Directory with the raw `.bib` exports; their file names are the
#'   names of the Zotero export collections.
#' @param zotero_sqlite Path to `zotero.sqlite`. Defaults to env `ZOTERO_SQLITE`, else
#'   `~/Zotero/zotero.sqlite`.
#'
#' @return Invisibly, the report lines (markdown) that were also written to
#'   `zotero_resync_report.md`.
#' @export
resync_zotero <- function(prisma_dir = here::here("data", "prisma"),
                          bib_dir = here::here("bib", "bib_raw"),
                          zotero_sqlite = Sys.getenv("ZOTERO_SQLITE", path.expand("~/Zotero/zotero.sqlite"))) {
  zsrc <- zotero_sqlite
  tmp <- tempfile(fileext = ".sqlite")
  stopifnot(file.copy(zsrc, tmp))
  con <- DBI::dbConnect(RSQLite::SQLite(), tmp, flags = RSQLite::SQLITE_RO)
  on.exit({
    DBI::dbDisconnect(con)
    unlink(tmp)
  })

  snap <- read.csv(file.path(prisma_dir, "records_master.csv"), stringsAsFactors = FALSE, check.names = FALSE)
  export_cols <- sub("\\.bib$", "", list.files(bib_dir, pattern = "\\.bib$"))

  # ---------------- live Zotero ----------------
  q <- function(s) DBI::dbGetQuery(con, s)
  cols <- q(sprintf(
    "SELECT collectionID, collectionName FROM collections WHERE collectionName IN (%s)",
    paste0("'", export_cols, "'", collapse = ",")
  ))
  items <- q(sprintf("
  SELECT i.itemID, i.key, it.typeName AS type, i.dateAdded, i.dateModified,
         GROUP_CONCAT(DISTINCT c.collectionName) AS collections
  FROM items i JOIN itemTypes it USING(itemTypeID)
  JOIN collectionItems ci USING(itemID) JOIN collections c USING(collectionID)
  WHERE ci.collectionID IN (%s) AND it.typeName NOT IN ('attachment','note','annotation')
    AND i.itemID NOT IN (SELECT itemID FROM deletedItems)
  GROUP BY i.itemID", paste(cols$collectionID, collapse = ",")))
  fv <- q("SELECT d.itemID, f.fieldName, v.value FROM itemData d JOIN fields f USING(fieldID)
         JOIN itemDataValues v USING(valueID)
         WHERE f.fieldName IN ('title','date','DOI','publicationTitle','extra','abstractNote','url')")
  fv <- fv[fv$itemID %in% items$itemID, ]
  wide <- function(f) {
    s <- fv[fv$fieldName == f, ]
    setNames(s$value, s$itemID)[as.character(items$itemID)]
  }
  items$title <- unname(wide("title"))
  items$journal <- unname(wide("publicationTitle"))
  items$doi <- norm_doi(unname(wide("DOI")))
  items$extra <- unname(wide("extra"))
  items$abstract <- unname(wide("abstractNote"))
  items$url <- unname(wide("url"))
  items$year <- suppressWarnings(as.integer(sub("^.*?((1[5-9]|20)[0-9]{2}).*$", "\\1", unname(wide("date")), perl = TRUE)))
  cr <- q("SELECT ic.itemID, c.lastName, c.firstName, ic.orderIndex FROM itemCreators ic
         JOIN creators c USING(creatorID) JOIN creatorTypes ct USING(creatorTypeID)
         WHERE ct.creatorType IN ('author','editor') ORDER BY ic.itemID, ic.orderIndex")
  fa <- cr[!duplicated(cr$itemID), ]
  items$first_author <- substr(gsub("[^a-z]", "", norm_title(fa$lastName[match(items$itemID, fa$itemID)])), 1, 4)
  tags <- q("SELECT it.itemID, t.name FROM itemTags it JOIN tags t USING(tagID)")
  tg <- tapply(tags$name, tags$itemID, paste, collapse = "; ")
  items$tags <- unname(tg[as.character(items$itemID)])
  ret <- q("SELECT itemID FROM retractedItems")$itemID
  items$zotero_retracted_flag <- items$itemID %in% ret
  items$retract_text <- grepl("retract|withdrawn|expression of concern", paste(items$title, items$extra, items$tags), ignore.case = TRUE)
  items$nt <- norm_title(items$title)
  live <- items[order(items$itemID), ]
  write.csv(
    live[, c(
      "itemID", "key", "type", "dateAdded", "dateModified", "collections", "title", "journal", "doi", "year",
      "first_author", "tags", "zotero_retracted_flag", "retract_text"
    )],
    file.path(prisma_dir, "zotero_live_items.csv"),
    row.names = FALSE, na = ""
  )

  # ---------------- matching ----------------
  snap$ndoi <- norm_doi(snap$doi)
  snap$nt <- norm_title(snap$title)
  snap$fa <- first_author(snap$author)
  snap$live_id <- NA_integer_
  snap$match <- NA_character_
  snap$dist <- NA_real_
  i <- match(snap$ndoi, live$doi)
  i[is.na(snap$ndoi)] <- NA
  snap$live_id[!is.na(i)] <- live$itemID[i[!is.na(i)]]
  snap$match[!is.na(i)] <- "doi"
  need <- is.na(snap$live_id) & nzchar(snap$nt)
  i <- match(snap$nt, live$nt)
  ok <- need & !is.na(i)
  snap$live_id[ok] <- live$itemID[i[ok]]
  snap$match[ok] <- "title"

  # fuzzy: remaining snapshot records vs live items nobody has claimed yet
  unclaimed <- live[!live$itemID %in% snap$live_id, ]
  rest <- which(is.na(snap$live_id))
  fuzzy_rows <- list()
  if (length(rest) && nrow(unclaimed)) {
    D <- stringdist::stringdistmatrix(snap$nt[rest], unclaimed$nt, method = "jw", p = 0.1)
    for (k in seq_along(rest)) {
      r <- rest[k]
      j <- which.min(D[k, ])
      d <- D[k, j]
      yr_ok <- !is.na(snap$year[r]) && !is.na(unclaimed$year[j]) && abs(snap$year[r] - unclaimed$year[j]) <= 1
      au_ok <- nzchar(snap$fa[r]) && identical(snap$fa[r], unclaimed$first_author[j])
      if (d <= 0.08 && (yr_ok || au_ok) || d <= 0.15 && yr_ok && au_ok) {
        snap$live_id[r] <- unclaimed$itemID[j]
        snap$match[r] <- "fuzzy"
        snap$dist[r] <- round(d, 3)
      }
    }
  }
  snap$zotero_status <- ifelse(is.na(snap$live_id), "not_in_live_zotero",
    ifelse(snap$match == "fuzzy", "edited_in_zotero", "unchanged")
  )
  lv <- live[match(snap$live_id, live$itemID), ]

  # where did the unmatched records go? whole library (outside export collections) or trash
  allv <- q("SELECT d.itemID, f.fieldName AS f, v.value FROM itemData d JOIN fields f USING(fieldID) JOIN itemDataValues v USING(valueID)
           WHERE f.fieldName IN ('title','DOI')")
  trash <- q("SELECT itemID FROM deletedItems")$itemID
  at <- allv[allv$f == "title", ]
  at$nt <- norm_title(at$value)
  ad <- allv[allv$f == "DOI", ]
  ad$nd <- norm_doi(ad$value)
  where_gone <- function(r) {
    h <- c(ad$itemID[!is.na(snap$ndoi[r]) & ad$nd %in% snap$ndoi[r]], at$itemID[at$nt == snap$nt[r]])
    h <- setdiff(unique(h), items$itemID)
    if (!length(h)) {
      return("absent_from_library")
    }
    if (all(h %in% trash)) "in_zotero_trash" else "in_other_collection_only"
  }
  snap$gone_where <- NA_character_
  g <- which(snap$zotero_status == "not_in_live_zotero")
  snap$gone_where[g] <- vapply(g, where_gone, "")

  # metadata changes on matched records
  chg <- function(a, b) !is.na(snap$live_id) & !is.na(a) & !is.na(b) & a != b
  snap$chg_title <- chg(snap$nt, lv$nt)
  snap$chg_year <- chg(snap$year, lv$year)
  snap$chg_doi <- chg(snap$ndoi, lv$doi)
  snap$chg_doi_added_live <- !is.na(snap$live_id) & is.na(snap$ndoi) & !is.na(lv$doi)
  snap$chg_first_author <- chg(snap$fa, lv$first_author)
  snap$chg_collection <- !is.na(snap$live_id) & !is.na(snap$source_file) &
    !mapply(function(sf, cl) sub("\\.bib$", "", sf) %in% strsplit(cl, ",")[[1]], snap$source_file, lv$collections)
  snap$live_title <- lv$title
  snap$live_doi <- lv$doi
  snap$live_year <- lv$year
  snap$live_key <- lv$key
  snap$live_collections <- lv$collections
  snap$live_retracted <- lv$zotero_retracted_flag | lv$retract_text
  snap$live_retracted[is.na(snap$live_retracted)] <- FALSE
  write.csv(
    snap[, c(
      "id", "key", "status", "reason", "source_file", "year", "title", "doi", "zotero_status", "match", "dist", "live_id",
      "gone_where", "live_key", "live_title", "live_doi", "live_year", "live_collections", "chg_title", "chg_year", "chg_doi",
      "chg_doi_added_live", "chg_first_author", "chg_collection", "live_retracted"
    )],
    file.path(prisma_dir, "zotero_resync_matches.csv"),
    row.names = FALSE, na = ""
  )

  # ---------------- report ----------------
  new <- live[!live$itemID %in% snap$live_id, ]
  new$added_day <- substr(new$dateAdded, 1, 10)
  gone <- snap[snap$zotero_status != "unchanged" & snap$zotero_status != "edited_in_zotero", ]
  edited <- snap[snap$zotero_status == "edited_in_zotero", ]
  rep <- rbind(
    data.frame(
      category = "new_in_zotero", id = NA, key = new$key, status = NA, year = new$year, title = new$title,
      doi = new$doi, detail = paste(new$type, new$collections, "added", new$added_day), live_title = NA, dist = NA
    ),
    data.frame(
      category = ifelse(gone$status == "included", "gone_from_zotero_included", "gone_from_zotero_removed_by_pipeline"),
      id = gone$id, key = gone$key, status = gone$status, year = gone$year, title = gone$title, doi = gone$doi,
      detail = paste0(gone$gone_where, "; ", gone$reason), live_title = NA, dist = NA
    ),
    data.frame(
      category = "edited_in_zotero", id = edited$id, key = edited$key, status = edited$status, year = edited$year,
      title = edited$title, doi = edited$doi, detail = paste0("fuzzy match to live item ", edited$live_key),
      live_title = edited$live_title, dist = edited$dist
    )
  )
  for (f in c("title", "year", "doi", "doi_added_live", "first_author", "collection")) {
    s <- snap[snap[[paste0("chg_", f)]] %in% TRUE & snap$zotero_status == "unchanged", ]
    if (nrow(s)) {
      rep <- rbind(rep, data.frame(
        category = paste0("metadata_changed_", f), id = s$id, key = s$key, status = s$status,
        year = s$year, title = s$title, doi = s$doi,
        detail = switch(f,
          title = s$live_title,
          year = s$live_year,
          doi = s$live_doi,
          doi_added_live = s$live_doi,
          first_author = s$live_title,
          collection = s$live_collections
        ), live_title = s$live_title, dist = NA
      ))
    }
  }
  write.csv(rep, file.path(prisma_dir, "zotero_resync_report.csv"), row.names = FALSE, na = "")

  n <- function(x) format(sum(x), big.mark = ",")
  inc <- snap$status == "included"
  md <- c(
    "# Zotero re-sync report", "",
    paste0("Live Zotero compared on ", format(Sys.Date()), " (read-only copy of zotero.sqlite)."), "",
    "Machine-readable: `zotero_resync_report.csv` (one row per finding), `zotero_resync_matches.csv` (one row per snapshot record), `zotero_live_items.csv`.", "",
    "## Counts",
    paste0("- Live items in the ", nrow(cols), " export collections (excl. trash, attachments, notes): ", nrow(live)),
    paste0("- Snapshot records: ", nrow(snap), " (", sum(inc), " included, ", sum(!inc), " removed by pipeline)"),
    paste0("- Snapshot records matched unchanged (DOI or exact title): ", n(snap$zotero_status == "unchanged")),
    paste0(
      "- Edited in Zotero (fuzzy title/author/year match, so NOT deleted): ", n(snap$zotero_status == "edited_in_zotero"),
      " (included ", n(snap$zotero_status == "edited_in_zotero" & inc), ")"
    ),
    paste0(
      "- No match in live Zotero (truly gone, or edited beyond fuzzy recognition): ", n(snap$zotero_status == "not_in_live_zotero"),
      " (included ", n(snap$zotero_status == "not_in_live_zotero" & inc), ", already removed by pipeline ",
      n(snap$zotero_status == "not_in_live_zotero" & !inc), ")"
    ),
    paste0(
      "  - of those: ", paste(names(table(snap$gone_where)), table(snap$gone_where), collapse = ", "),
      " (included: ", paste(names(table(snap$gone_where[inc])), table(snap$gone_where[inc]), collapse = ", "), ")"
    ),
    paste0(
      "- New live items not in snapshot: ", nrow(new), " (", paste(names(table(new$type)), table(new$type), collapse = ", "),
      "; added on ", paste(unique(new$added_day), collapse = ", "), ")"
    ),
    paste0("- Live items flagged retracted (Zotero retraction flag or title/extra/tag text): ", sum(live$zotero_retracted_flag | live$retract_text)),
    "", "## Metadata changes among unchanged matches",
    paste0(
      "- title: ", n(snap$chg_title & snap$zotero_status == "unchanged"), "; year: ", n(snap$chg_year & snap$zotero_status == "unchanged"),
      "; DOI: ", n(snap$chg_doi & snap$zotero_status == "unchanged"), "; DOI now present in Zotero: ", n(snap$chg_doi_added_live),
      "; first author: ", n(snap$chg_first_author & snap$zotero_status == "unchanged"),
      "; moved collection: ", n(snap$chg_collection)
    ),
    "", "Normalised-title comparison is used, so punctuation/case-only edits do not count as changes."
  )
  writeLines(md, file.path(prisma_dir, "zotero_resync_report.md"))
  cat(md, sep = "\n")
  invisible(md)
}
