#' Abstract from Zotero's own extracted full text (local, free, no API)
#'
#' Zotero keeps text in `~/Zotero/storage/<KEY>/.zotero-ft-cache` (or
#' `.zotero-ft-unprocessed`); the record's `file` field lists the attachment
#' paths. Moved unchanged from `R/fulltext_abstract.R`
#' (tag `archive/abstract-recovery-v0`).
#'
#' @param file_field Attachment paths separated by ";".
#' @param title Record title (used to reject wrong attachments).
#'
#' @return A list `(abstract, source)`. `source` is `"zotero_fulltext"` (text
#'   found after an "Abstract" heading), `"zotero_fulltext_lead"` (no heading
#'   found: first ~1800 characters, lower quality) or `NA`.
#' @family abstract recovery
#' @export
ft_abstract_for_record <- function(file_field, title = NA_character_) {
  f <- ft_file_for_record(file_field)
  if (is.na(f)) {
    return(list(abstract = NA_character_, source = NA_character_))
  }
  abstract_from_text(read_ft_text(f), title)
}
