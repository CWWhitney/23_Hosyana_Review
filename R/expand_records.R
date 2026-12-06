#' Expand records to method x stage x domain rows
#'
#' One row per record x method x stage x domain. Counting is multi-label: a
#' paper counts once in every combination of its codes, so cell sums exceed N.
#' Records without text get `"(no text)"` in all dimensions; records with text
#' but no code in a dimension get `"(unclassified)"`.
#'
#' @param labels Resolved labels table, see [resolve_labels()].
#' @param at Analysis table (`id`, `text_available_for_coding`).
#' @param codes Display labels from [code_labels()].
#'
#' @return Tibble with `id`, `method`, `stage`, `domain`.
#' @family matrix outputs
#' @export
expand_records <- function(labels, at, codes = code_labels()) {
  per <- function(dim) {
    l <- labels |>
      filter(dimension == dim) |>
      distinct(id, code_id) |>
      mutate(id = as.character(id))
    base <- tibble(id = as.character(at$id), txt = at$text_available_for_coding) |>
      left_join(l, by = "id") |>
      mutate(code = case_when(!txt ~ label_no_text(), is.na(code_id) ~ label_unclassified(), TRUE ~ code_id)) |>
      select(id, code)
    names(base)[2] <- tolower(dim)
    base
  }
  per("METHOD") |>
    inner_join(per("STAGE"), by = "id", relationship = "many-to-many") |>
    inner_join(per("DOMAIN"), by = "id", relationship = "many-to-many")
}
