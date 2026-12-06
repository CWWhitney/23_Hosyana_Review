#' Is this text really about THIS record?
#'
#' Attachments are sometimes the wrong file: share of the title's words (4+
#' letters) that appear in the first 6000 characters must be at least 0.6.
#'
#' @param title Record title.
#' @param txt Extracted text.
#' @return Logical.
#' @noRd
title_in_text <- function(title, txt) {
  words <- unique(str_extract_all(tolower(title), "[a-z]{4,}")[[1]])
  if (length(words) < 2) {
    return(FALSE)
  } # title too short to check
  head <- tolower(substr(txt, 1, 6000))
  mean(map_lgl(words, ~ str_detect(head, fixed(.x)))) >= 0.6
}
