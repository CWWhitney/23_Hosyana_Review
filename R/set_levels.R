#' Factor with display labels for a matrix dimension
#' @noRd
set_levels <- function(x, dim, codes) {
  lv <- codes |> filter(dimension == dim)
  factor(x, levels = c(lv$code_id, label_unclassified(), label_no_text()), labels = c(lv$short, label_unclassified(), label_no_text()))
}
