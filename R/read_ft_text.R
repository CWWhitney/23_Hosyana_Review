#' Read the text out of a Zotero text cache file (JSON or plain text)
#'
#' Control characters and Unicode non-characters (e.g. in HAL files) break
#' `tolower()`, so they are turned into spaces. Broken files give `""`.
#'
#' @param f Path to a Zotero full-text cache file (`{"text": "..."}`) or plain text.
#' @return A string.
#' @noRd
read_ft_text <- function(f) {
  txt <- tryCatch(
    {
      raw <- readChar(f, file.size(f), useBytes = TRUE)
      Encoding(raw) <- "UTF-8"
      # older caches are JSON, current Zotero writes plain text
      if (startsWith(trimws(raw, "left"), "{\"")) jsonlite::fromJSON(f)$text %||% "" else raw
    },
    error = function(e) ""
  )
  stringi::stri_replace_all_regex(txt, "[\\p{C}&&[^\\n]]", " ")
}
