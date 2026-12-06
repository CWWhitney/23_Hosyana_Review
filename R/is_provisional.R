#' Are the labels provisional?
#'
#' @param labels Labels table with a `source` column.
#'
#' @return `TRUE` unless every label is a gold label.
#' @family label sources
#' @export
is_provisional <- function(labels) !nrow(labels) || any(labels$source != "gold")
