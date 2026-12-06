#' Observed vs expected cell counts for two dimensions
#'
#' Observed versus expected-under-independence among classified papers. A gap
#' is a cell with fewer than [min_cell()] papers where the margins predict at
#' least [min_cell()] (little literature where there should be some).
#'
#' @param ex Output of [expand_records()].
#' @param dim_a,dim_b Dimension names (`"method"`, `"stage"` or `"domain"`).
#' @param codes Display labels from [code_labels()].
#'
#' @return Tibble of cells with `n`, `expected`, `empty`, `sparse`, `gap`,
#'   sorted with gaps first.
#' @family matrix outputs
#' @export
gap_table <- function(ex, dim_a, dim_b, codes = code_labels()) {
  d <- ex |> filter(
    .data[[dim_a]] %in% filter(codes, dimension == toupper(dim_a))$code_id,
    .data[[dim_b]] %in% filter(codes, dimension == toupper(dim_b))$code_id
  )
  N <- n_distinct(d$id)
  cells <- count_cells(d, c(dim_a, dim_b))
  ra <- d |>
    distinct(id, .data[[dim_a]]) |>
    count(.data[[dim_a]], name = "na")
  rb <- d |>
    distinct(id, .data[[dim_b]]) |>
    count(.data[[dim_b]], name = "nb")
  tidyr::crossing(a = filter(codes, dimension == toupper(dim_a))$code_id, b = filter(codes, dimension == toupper(dim_b))$code_id) |>
    left_join(rename(cells, a = !!dim_a, b = !!dim_b), by = c("a", "b")) |>
    left_join(rename(ra, a = !!dim_a), by = "a") |>
    left_join(rename(rb, b = !!dim_b), by = "b") |>
    mutate(
      n = coalesce(n, 0L), na = coalesce(na, 0L), nb = coalesce(nb, 0L), expected = na * nb / N,
      empty = n == 0, sparse = n < min_cell(), gap = sparse & expected >= min_cell(), n_classified = N
    ) |>
    left_join(select(codes, a = code_id, a_label = short), by = "a") |>
    left_join(select(codes, b = code_id, b_label = short), by = "b") |>
    arrange(desc(gap), desc(expected - n))
}
