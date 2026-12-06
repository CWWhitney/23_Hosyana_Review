#' Text used for keyword labelling: title + abstract + full-text methods excerpt
#' @noRd
label_text <- function(at) {
  x <- paste(at$title, ifelse(is.na(at$abstract), "", at$abstract), ifelse(is.na(at$ft_methods_excerpt), "", at$ft_methods_excerpt))
  stringi::stri_replace_all_regex(x, "[\\p{C}]", " ")
}
