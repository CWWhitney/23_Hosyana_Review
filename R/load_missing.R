#' Records that still lack an abstract in v1, with bib fields
#'
#' @param enriched_csv Path to `records_enriched.csv`.
#' @param records_rds Path to `records_full.rds`.
#' @return A tibble of records without `abstract_final`, joined with bib fields.
#' @noRd
load_missing <- function(enriched_csv = here::here("data", "prisma", "records_enriched.csv"),
                         records_rds = here::here("data", "prisma", "records_full.rds")) {
  e <- read_csv(enriched_csv, show_col_types = FALSE)
  r <- readRDS(records_rds) |>
    select(id, file, note, journal_bib = journal, publisher, doi_bib = doi)
  e |>
    filter(is.na(abstract_final) | abstract_final == "") |>
    left_join(r, by = "id") |>
    mutate(title_n = norm_text(title), surname = first_surname(coalesce(author, "")))
}
