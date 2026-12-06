#' Build the method x stage x domain matrix outputs
#'
#' Builds the figures and tables from the labels table (priority gold, then
#' keyword). All outputs are PROVISIONAL unless every label is gold.
#'
#' Writes `matrix_*.{pdf,png,html}` to `fig_dir` and `matrix_cells.csv`,
#' `matrix_gaps.csv` and `matrix_keyword_vs_ai_agreement.csv` to `out_dir`.
#'
#' @param analysis_table Path to `analysis_table.csv`.
#' @param fig_dir Directory for figures.
#' @param out_dir Directory for CSV outputs.
#' @param priority Label sources in priority order, see [resolve_labels()].
#' @param rules,rmd,ai_dir,gold_path,codebook Inputs for [label_keyword()],
#'   [read_ai_labels()], [read_gold_labels()] and [code_labels()].
#'
#' @return The resolved labels table, invisibly.
#' @family matrix outputs
#' @export
make_matrix_outputs <- function(analysis_table = here::here("data", "analysis", "analysis_table.csv"),
                                fig_dir = here::here("figures"),
                                out_dir = here::here("data", "analysis"),
                                priority = c("gold", "keyword"),
                                rules = here::here("data", "codebook", "keyword_rules_provisional.csv"),
                                rmd = here::here("index.Rmd"),
                                ai_dir = here::here("data", "gold", "ai_precoded"),
                                gold_path = here::here("data", "gold", "gold_labels.csv"),
                                codebook = here::here("data", "codebook", "keeney_codebook.csv")) {
  at <- read_csv(analysis_table, show_col_types = FALSE) |> mutate(id = as.character(id))
  codes <- code_labels(codebook)
  all_labels <- bind_rows(label_keyword(at, rules, rmd), read_ai_labels(ai_dir), read_gold_labels(gold_path))
  labels <- resolve_labels(all_labels, priority)
  codes <- filter(codes, code_id %in% labels$code_id) # drops codes with no keyword rule (M99, D08, D99)
  ex <- expand_records(labels, at, codes)
  dir.create(out_dir, showWarnings = FALSE)

  save2 <- function(p, name, w, h) {
    for (e in c("pdf", "png")) ggsave(file.path(fig_dir, sprintf("%s.%s", name, e)), p, width = w, height = h, dpi = 200)
  }
  save2(plot_method_stage(ex, labels, codes), "matrix_method_stage_by_domain", 15, 16)
  save2(plot_method_stage(ex, labels, codes, by_domain = FALSE), "matrix_method_stage", 9, 7)
  save2(plot_method_domain(ex, labels, codes), "matrix_method_domain", 9, 7)
  save2(plot_decade_trend(labels, at, codes), "matrix_decade_trend", 9, 13)
  try(plot_interactive(ex, labels, file.path(fig_dir, "matrix_method_stage_interactive.html"), codes))

  write_csv(count_cells(ex, c("method", "stage", "domain")), file.path(out_dir, "matrix_cells.csv"))
  write_csv(bind_rows(
    gap_table(ex, "method", "stage", codes) |> mutate(pair = "method x stage"),
    gap_table(ex, "method", "domain", codes) |> mutate(pair = "method x domain")
  ), file.path(out_dir, "matrix_gaps.csv"))
  write_csv(compare_sources(all_labels), file.path(out_dir, "matrix_keyword_vs_ai_agreement.csv"))
  message("provisional: ", is_provisional(labels))
  invisible(labels)
}
