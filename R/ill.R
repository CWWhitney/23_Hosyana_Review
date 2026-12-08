#' Read selected fields (publisher, ISBN, DOI) from the project's .bib files
#' @param bib_dir Directory searched (recursively) for `.bib` files.
#' @return A tibble with `key`, `publisher`, `isbn`.
#' @noRd
ill_bib_fields <- function(bib_dir = here::here("bib")) {
  files <- list.files(bib_dir, pattern = "\\.bib$", recursive = TRUE, full.names = TRUE)
  out <- lapply(files, function(f) {
    txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    ent <- strsplit(txt, "\n(?=@[A-Za-z]+\\s*\\{)", perl = TRUE)[[1]]
    ent <- ent[grepl("^@[A-Za-z]+\\s*\\{", ent)]
    field <- function(e, nm) {
      m <- regmatches(e, regexec(paste0("(?i)\\n\\s*", nm, "\\s*=\\s*[{\"]+([^\n]*?)[}\"]*,?\\s*(\n|$)"), e, perl = TRUE))[[1]]
      if (length(m) > 1) trimws(m[2]) else NA_character_
    }
    tibble(
      key = sub("(?s)^@[A-Za-z]+\\s*\\{\\s*([^,\\s]+).*", "\\1", ent, perl = TRUE),
      publisher = vapply(ent, field, "", nm = "publisher", USE.NAMES = FALSE),
      isbn = vapply(ent, field, "", nm = "isbn", USE.NAMES = FALSE)
    )
  })
  if (length(out) == 0) {
    return(tibble(key = character(), publisher = character(), isbn = character()))
  }
  bind_rows(out) |> distinct(key, .keep_all = TRUE)
}

#' Tracking columns of the ILL sheet
#' @noRd
ill_tracking_cols <- c("requested_date", "received_date", "scanned_date", "extracted_date", "scan_file", "notes")

#' Read the tracking sheet (Excel sheet `tracking` if present, else the CSV)
#' @noRd
ill_read_tracking <- function(xlsx, csv) {
  tr <- NULL
  if (file.exists(xlsx) && "tracking" %in% readxl::excel_sheets(xlsx)) {
    tr <- readxl::read_excel(xlsx, sheet = "tracking", col_types = "text")
  } else if (file.exists(csv)) {
    tr <- read_csv(csv, show_col_types = FALSE, col_types = cols(.default = "c"))
  }
  if (is.null(tr)) {
    return(NULL)
  }
  for (nm in ill_tracking_cols) if (!nm %in% names(tr)) tr[[nm]] <- NA_character_
  mutate(tr, id = as.character(id))
}

#' Build the interlibrary-loan (ILL) request list for books and chapters
#'
#' @description
#' Lists the books and book chapters without usable text (and not recovered by
#' open-access recovery), ranks them, and splits them into request batches. Rank
#' score = 3 x the number of method-keyword families found in the title, plus 1 for
#' records from 2000 onward (more likely to be held by libraries), then more recent
#' first; ties by id. Citation counts are used as the first criterion when a
#' `cited_by_count` column exists in the analysis table.
#'
#' Outputs (in `out_dir`):
#' * `ill_request_list.csv`: one row per record: `priority_rank`, `batch`, title,
#'   authors, year, type, publisher, ISBN, DOI, Zotero key, and the tracking columns
#' * `ill_request_list.xlsx`: sheets `requests` (print/Excel friendly, one batch
#'   per `batch` value) and `tracking` (requested / received / scanned / extracted
#'   dates). Edit the dates in Excel; re-running keeps what you entered.
#' * `ill_tracking.csv`: copy of the tracking sheet for the pipeline
#'
#' Records already in the tracking sheet keep their rank and batch, so batches
#' already requested do not move when the list is rebuilt; new records are appended.
#'
#' @param analysis_csv Path to `analysis_table.csv` (v2).
#' @param bib_dir Directory with the `.bib` files (publisher, ISBN).
#' @param oa_csv Output of [recover_oa()]; records it recovered are left out.
#' @param out_dir Output directory.
#' @param batch_size Records per request batch.
#' @param rmd Path to `index.Rmd` (keyword families).
#' @param write Write the files (`FALSE` returns the list only).
#' @return Invisibly, the request list.
#' @family recovery
#' @export
build_ill_list <- function(analysis_csv = here::here("data", "analysis", "v2", "analysis_table.csv"),
                           bib_dir = here::here("bib"),
                           oa_csv = here::here("data", "prisma", "v2", "oa_recovery_results.csv"),
                           out_dir = here::here("data", "prisma", "v2"),
                           batch_size = 50, rmd = here::here("index.Rmd"), write = TRUE) {
  at <- read_csv(analysis_csv, show_col_types = FALSE) |>
    mutate(id = as.character(id)) |>
    filter(!text_available_for_coding, type %in% c("book", "incollection"))
  if (file.exists(oa_csv)) {
    got <- read_csv(oa_csv, show_col_types = FALSE, col_types = cols(.default = "c")) |>
      filter(status %in% c("recovered_abstract", "recovered_lead_text"))
    at <- filter(at, !id %in% got$id)
  }
  kw <- load_keyword_families(rmd)
  hits <- if (nrow(at)) rowSums(detect_families(at$title, kw)) else numeric(0)
  cites <- if ("cited_by_count" %in% names(at)) coalesce(as.numeric(at$cited_by_count), 0) else 0
  at$score <- cites * 100 + 3 * hits + as.numeric(coalesce(at$year, 0) >= 2000)
  bf <- ill_bib_fields(bib_dir)
  lst <- at |>
    left_join(bf, by = "key") |>
    arrange(desc(score), desc(year), id) |>
    transmute(
      id, key, type, year, title, authors = author, publisher, isbn, doi = norm_doi(doi_final_v2),
      title_method_hits = hits[match(id, at$id)], priority_score = score
    )
  xlsx <- file.path(out_dir, "ill_request_list.xlsx")
  tcsv <- file.path(out_dir, "ill_tracking.csv")
  old <- ill_read_tracking(xlsx, tcsv)
  if (!is.null(old) && "priority_rank" %in% names(old)) {
    old_rank <- old |>
      transmute(id, priority_rank = as.integer(priority_rank), batch = as.integer(batch))
  } else {
    old_rank <- tibble(id = character(), priority_rank = integer(), batch = integer())
  }
  lst <- lst |> left_join(old_rank, by = "id")
  new <- which(is.na(lst$priority_rank))
  start <- max(c(0L, old_rank$priority_rank), na.rm = TRUE)
  lst$priority_rank[new] <- start + seq_along(new)
  lst$batch[new] <- as.integer(ceiling(lst$priority_rank[new] / batch_size))
  lst <- arrange(lst, priority_rank)
  tr <- if (is.null(old)) tibble(id = character()) else old
  for (nm in ill_tracking_cols) if (!nm %in% names(tr)) tr[[nm]] <- NA_character_
  tracking <- lst |>
    select(id, key, priority_rank, batch, title) |>
    mutate(priority_rank = as.character(priority_rank), batch = as.character(batch)) |>
    left_join(select(tr, id, all_of(ill_tracking_cols)), by = "id")
  # keep tracking rows of records no longer on the list (e.g. received earlier)
  gone <- if (is.null(old)) NULL else filter(old, !id %in% lst$id)
  if (!is.null(gone) && nrow(gone)) tracking <- bind_rows(tracking, select(gone, any_of(names(tracking))))
  out <- bind_cols(lst, tracking |> filter(id %in% lst$id) |> select(all_of(ill_tracking_cols)))
  if (write) {
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
    write_csv(out, file.path(out_dir, "ill_request_list.csv"))
    write_csv(tracking, tcsv)
    writexl::write_xlsx(list(requests = out, tracking = tracking), xlsx)
  }
  invisible(out)
}

#' Ingest returned ILL scans into the text pipeline
#'
#' @description
#' Looks in `scan_dir` for PDFs whose file name starts with a record's Zotero key
#' or id (e.g. `smithBook2001.pdf`, `1234_scan.pdf`), plus any attachment paths
#' passed in `files` (named by key; use this for Zotero attachments). For each one
#' it extracts the lead text (3,000 characters), checks that the title occurs in
#' it, and appends one row per record to `out_csv`. Existing rows are never
#' changed. Blank `scanned_date`/`extracted_date` cells in the tracking sheet are
#' filled; dates already entered are kept.
#'
#' `status`: `recovered_lead_text`, `no_text_layer_needs_ocr` (a scanned image: run
#' OCR, then ingest again), `title_not_in_text_wrong_pdf`, `pdf_unreadable`.
#' The lead text needs the same human check as other lead-text extracts before it
#' is used for classification.
#'
#' @param scan_dir Directory with the scans.
#' @param files Optional named character vector of extra PDF paths (names = Zotero keys).
#' @param request_csv `ill_request_list.csv` from [build_ill_list()].
#' @param out_csv Result table.
#' @param out_dir Directory of the tracking files.
#' @param today Date used for blank tracking cells.
#' @return Invisibly, the new rows.
#' @family recovery
#' @export
ingest_ill_scans <- function(scan_dir, files = NULL,
                             request_csv = here::here("data", "prisma", "v2", "ill_request_list.csv"),
                             out_csv = here::here("data", "prisma", "v2", "ill_recovery_results.csv"),
                             out_dir = dirname(request_csv), today = Sys.Date()) {
  req <- read_csv(request_csv, show_col_types = FALSE, col_types = cols(.default = "c"))
  pdfs <- list.files(scan_dir, pattern = "\\.pdf$", ignore.case = TRUE, full.names = TRUE)
  names(pdfs) <- vapply(basename(pdfs), function(b) {
    hit <- req$key[!is.na(req$key) & startsWith(b, req$key)]
    if (length(hit)) hit[which.max(nchar(hit))] else sub("[_.].*$", "", b)
  }, "")
  pdfs <- c(pdfs, files)
  prev <- if (file.exists(out_csv)) read_csv(out_csv, show_col_types = FALSE, col_types = cols(.default = "c")) else NULL
  rows <- lapply(seq_along(pdfs), function(i) {
    nm <- names(pdfs)[i]
    r <- req[(!is.na(req$key) & req$key == nm) | req$id == nm, ]
    if (nrow(r) == 0 || (!is.null(prev) && r$id[1] %in% prev$id)) {
      return(NULL)
    }
    lt <- oa_pdf_lead_text(pdfs[[i]], r$title[1])
    tibble(
      id = r$id[1], key = r$key[1], title = r$title[1], scan_file = basename(pdfs[[i]]),
      text_kind = if (lt$status == "ok") "pdf_lead_text" else NA_character_, text = lt$text,
      text_chars = nchar(lt$text),
      status = if (lt$status == "ok") "recovered_lead_text" else lt$status, extracted_date = as.character(today)
    )
  })
  new <- bind_rows(rows)
  if (nrow(new) == 0) {
    message("No new matching scans found.")
    return(invisible(new))
  }
  all <- bind_rows(if (!is.null(prev)) mutate(prev, text_chars = as.numeric(text_chars)), new)
  write_csv(all, out_csv)
  xlsx <- file.path(out_dir, "ill_request_list.xlsx")
  tcsv <- file.path(out_dir, "ill_tracking.csv")
  tr <- ill_read_tracking(xlsx, tcsv)
  if (!is.null(tr)) {
    m <- match(new$id, tr$id)
    for (j in seq_along(m)) {
      if (is.na(m[j])) next
      if (is.na(tr$scanned_date[m[j]])) tr$scanned_date[m[j]] <- as.character(today)
      if (is.na(tr$scan_file[m[j]])) tr$scan_file[m[j]] <- new$scan_file[j]
      if (new$status[j] == "recovered_lead_text" && is.na(tr$extracted_date[m[j]])) tr$extracted_date[m[j]] <- as.character(today)
    }
    write_csv(tr, tcsv)
    sheets <- list(requests = read_csv(request_csv, show_col_types = FALSE, col_types = cols(.default = "c")), tracking = tr)
    writexl::write_xlsx(sheets, xlsx)
  }
  message(sprintf("Ingested %d scans: %d with usable lead text.", nrow(new), sum(new$status == "recovered_lead_text")))
  invisible(new)
}
