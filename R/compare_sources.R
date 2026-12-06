#' Agreement between two label sources
#'
#' Overlap (Jaccard) between two label sources on the ids the second covers,
#' e.g. keyword vs ai_precode. This is agreement, NOT accuracy.
#'
#' @param labels Labels table with a `source` column.
#' @param a,b Source names to compare.
#'
#' @return Tibble per dimension with `both`, `only_a`, `only_b`, `jaccard`,
#'   `n_records`.
#' @family label sources
#' @export
compare_sources <- function(labels, a = "keyword", b = "ai_precode") {
  ids <- unique(labels$id[labels$source == b])
  la <- labels |>
    filter(source == a, id %in% ids) |>
    distinct(id, dimension, code_id) |>
    mutate(A = 1L)
  lb <- labels |>
    filter(source == b, id %in% ids) |>
    distinct(id, dimension, code_id) |>
    mutate(B = 1L)
  full_join(la, lb, by = c("id", "dimension", "code_id")) |>
    mutate(A = coalesce(A, 0L), B = coalesce(B, 0L)) |>
    group_by(dimension) |>
    summarise(
      both = sum(A & B), only_a = sum(A & !B), only_b = sum(B & !A),
      jaccard = both / (both + only_a + only_b), n_records = length(ids), .groups = "drop"
    )
}
