#' PROVISIONAL keyword-rule labeller
#'
#' Labels every record with text using the keyword families of `index.Rmd`
#' (METHOD) and the rules in `rules` (other dimensions). Records without text
#' are not labelled.
#'
#' The long labels table is the only interface the plots use:
#' `id, dimension (METHOD|STAGE|DOMAIN), code_id, source (keyword|ai_precode|gold),
#' confidence`. For keyword labels confidence is the number of distinct rule
#' hits (capped at 3 in the codebook); AI pre-codes carry the AI self-rating (1-3);
#' gold labels have `NA`. Swap sources with [resolve_labels()]; plots are unchanged.
#'
#' @param at Analysis table (needs `id`, `title`, `abstract`,
#'   `ft_methods_excerpt`, `text_available_for_coding`).
#' @param rules Path to the keyword rules CSV (`dimension`, `code_id`, `pattern`).
#' @param rmd Path to `index.Rmd` holding the METHOD keyword families.
#'
#' @return Labels tibble with `source = "keyword"`.
#' @family label sources
#' @export
label_keyword <- function(at,
                          rules = here::here("data", "codebook", "keyword_rules_provisional.csv"),
                          rmd = here::here("index.Rmd")) {
  at <- at[at$text_available_for_coding, ]
  t <- tolower(label_text(at))
  kw <- load_keyword_families(rmd)
  m <- detect_families(t, kw)
  out <- list(tibble(
    id = rep(at$id, ncol(m)), code_id = rep(colnames(m), each = nrow(m)),
    value = as.vector(m), n = as.vector(m)
  ) |> filter(value) |>
    mutate(dimension = "METHOD", confidence = 1))
  r <- read_csv(rules, show_col_types = FALSE)
  for (i in seq_len(nrow(r))) {
    hit <- str_detect(t, regex(r$pattern[i]))
    if (any(hit)) {
      out[[length(out) + 1]] <- tibble(
        id = at$id[hit], dimension = r$dimension[i],
        code_id = r$code_id[i], confidence = 1
      )
    }
  }
  bind_rows(out) |>
    mutate(id = as.character(id), source = "keyword") |>
    select(id, dimension, code_id, source, confidence)
}
