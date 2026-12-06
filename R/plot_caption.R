#' Figure caption shared by the matrix plots
#' @noRd
plot_caption <- function(labels, extra = "") {
  str_wrap(paste0(provisional_note(labels), ". Multi-label: a paper counts in every cell it matches. Grey/italic = fewer than ", min_cell(), " papers.", extra), 110)
}
