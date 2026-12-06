#' Abstract out of one extracted text
#'
#' @param txt Extracted full text.
#' @param title Record title, used to reject wrong attachments.
#' @return `list(abstract, source)`; see [ft_abstract_for_record()].
#' @noRd
abstract_from_text <- function(txt, title = NA_character_) {
  none <- list(abstract = NA_character_, source = NA_character_)
  if (is.na(txt) || nchar(txt) < 300) {
    return(none)
  }
  # wrong attachment: the text does not mention the record's title words
  if (!is.na(title) && !title_in_text(title, txt)) {
    return(none)
  }

  # glue words split by a hyphen at a line end, then flatten whitespace
  x <- txt |>
    str_replace_all("-\\s*\\n\\s*", "") |>
    str_replace_all("\\s+", " ") |>
    str_squish()
  head <- substr(x, 1, 9000)

  # the heading "Abstract" / "Summary" (whole word), first one in the front matter
  m <- str_locate(head, regex("\\b(abstract|summary)\\b\\s*[:.\\u2014\\u2013-]?\\s*", ignore_case = TRUE))
  if (!is.na(m[1, 1])) {
    body <- substr(head, m[1, 2] + 1, nchar(head))
    # where the abstract stops: keywords / JEL / introduction / copyright
    stop_at <- str_locate(
      substr(body, 200, nchar(body)),
      regex("\\b(key\\s?-?words?|index terms|JEL (classification|codes?)|1\\.?\\s+introduction|introduction\\b|I\\.\\s+INTRODUCTION|\\u00a9|copyright)", ignore_case = TRUE)
    )[1, 1]
    end <- if (is.na(stop_at)) min(2500, nchar(body)) else min(2500, 199 + stop_at - 1)
    ab <- str_squish(substr(body, 1, end))
    # a table of contents ("I. Introduction II. ...") is not an abstract
    is_toc <- str_detect(ab, regex("^(I\\.|1\\.?)\\s+introduction", ignore_case = TRUE)) ||
      str_count(ab, "\\b\\d+(\\.\\d+)+\\s+[A-Z]") >= 4 # many "3.2.1 Heading" = a contents list
    if (nchar(ab) >= 150 && !is_toc) {
      return(list(abstract = ab, source = "zotero_fulltext"))
    }
  }
  # no usable heading: front matter as a stand-in (title, authors, first lines)
  list(abstract = substr(x, 1, 1800), source = "zotero_fulltext_lead")
}
