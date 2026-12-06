#' Resolve label sources by priority
#'
#' For each id x dimension keep the labels of the highest-priority source that
#' has any. `ai_precode` is excluded by default (400 stratified records would
#' mix provenance into a corpus-wide figure).
#'
#' @param labels Labels table with a `source` column.
#' @param priority Sources to keep, highest priority first.
#'
#' @return Filtered labels table.
#' @family label sources
#' @export
#' @examples
#' l <- data.frame(id = "1", dimension = "METHOD", code_id = c("a", "b"),
#'                 source = c("keyword", "gold"))
#' resolve_labels(l)
resolve_labels <- function(labels, priority = c("gold", "keyword")) {
  labels <- filter(labels, source %in% priority)
  best <- labels |>
    distinct(id, dimension, source) |>
    mutate(rk = match(source, priority)) |>
    group_by(id, dimension) |>
    slice_min(rk, n = 1, with_ties = FALSE) |>
    ungroup()
  semi_join(labels, best, by = c("id", "dimension", "source"))
}
