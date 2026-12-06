#' Find the Zotero extracted-text file for a record
#'
#' @param file_field Attachment paths separated by ";" (the bib `file` field).
#' @return Path of `.zotero-ft-cache`/`.zotero-ft-unprocessed`, or `NA`.
#' @noRd
ft_file_for_record <- function(file_field) {
  if (is.na(file_field) || file_field == "") {
    return(NA_character_)
  }
  dirs <- unique(dirname(str_squish(str_split(file_field, ";")[[1]])))
  cand <- unlist(map(dirs, ~ file.path(.x, c(".zotero-ft-cache", ".zotero-ft-unprocessed"))))
  cand <- cand[file.exists(cand)]
  if (length(cand) == 0) NA_character_ else cand[1]
}
