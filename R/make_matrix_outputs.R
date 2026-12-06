#!/usr/bin/env Rscript
# Builds the method x stage x domain outputs from the labels table.
# Usage: Rscript R/make_matrix_outputs.R   (labels: gold > keyword; set LABEL_PRIORITY to change)
# Outputs: figures/matrix_*.{pdf,png,html}, data/analysis/matrix_*.csv  (all PROVISIONAL unless every label is gold)
source("R/labels.R"); source("R/plot_matrix.R")
at <- read_csv("data/analysis/analysis_table.csv", show_col_types = FALSE) |> mutate(id = as.character(id))
codes <- code_labels()
all_labels <- bind_rows(label_keyword(at), read_ai_labels(), read_gold_labels())
labels <- resolve_labels(all_labels, c("gold", "keyword"))
codes <- filter(codes, code_id %in% labels$code_id)  # drops codes with no keyword rule (M99, D08, D99)
ex <- expand_records(labels, at, codes)
dir.create("data/analysis", showWarnings = FALSE)

save2 <- function(p, name, w, h) for (e in c("pdf", "png")) ggsave(sprintf("figures/%s.%s", name, e), p, width = w, height = h, dpi = 200)
save2(plot_method_stage(ex, labels, codes), "matrix_method_stage_by_domain", 15, 16)
save2(plot_method_stage(ex, labels, codes, by_domain = FALSE), "matrix_method_stage", 9, 7)
save2(plot_method_domain(ex, labels, codes), "matrix_method_domain", 9, 7)
save2(plot_decade_trend(labels, at, codes), "matrix_decade_trend", 9, 13)
try(plot_interactive(ex, labels, "figures/matrix_method_stage_interactive.html", codes))

write_csv(count_cells(ex, c("method", "stage", "domain")), "data/analysis/matrix_cells.csv")
write_csv(bind_rows(gap_table(ex, "method", "stage", codes) |> mutate(pair = "method x stage"),
                    gap_table(ex, "method", "domain", codes) |> mutate(pair = "method x domain")), "data/analysis/matrix_gaps.csv")
write_csv(compare_sources(all_labels), "data/analysis/matrix_keyword_vs_ai_agreement.csv")
message("provisional: ", is_provisional(labels))
