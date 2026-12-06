#' Read the text out of a Zotero JSON text file
#'
#' Control characters and Unicode non-characters (e.g. in HAL files) break
#' `tolower()`, so they are turned into spaces. Broken files give `""`.
#'
#' @param f Path to a Zotero full-text cache file (`{"text": "..."}`).
#' @return A string.
#' @noRd
read_ft_text <- function(f) {
  txt <- tryCatch(jsonlite::fromJSON(f)$text %||% "", error = function(e) "")
  stringi::stri_replace_all_regex(txt, "[\\p{C}&&[^\\n]]", " ")
}
