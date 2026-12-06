#' Provisional / gold note for figure captions
#' @noRd
provisional_note <- function(labels) {
  if (is_provisional(labels)) {
    "PROVISIONAL: unvalidated keyword-rule labels, not findings until the gold sample validates them"
  } else {
    "Labels: gold (validated)"
  }
}
