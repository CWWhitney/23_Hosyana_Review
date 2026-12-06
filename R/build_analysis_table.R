# ============================================================
# Unified analysis table: records + abstract (v2) + full-text features + flags
# Run after recover_abstracts_merge.R:  Rscript R/build_analysis_table.R
# Output: data/analysis/analysis_table.csv   (documented in data/analysis/ANALYSIS_TABLE_README.md)
# Join key: id (unique; `key` is checked to agree). Left join from records_enriched_v2.csv, so one row
# per included record (11,151).
# ============================================================
suppressMessages({library(dplyr); library(readr)})
dir.create("data/analysis", showWarnings = FALSE)

v2 <- read_csv("data/prisma/records_enriched_v2.csv", show_col_types = FALSE)
ft <- read_csv("data/fulltext/fulltext_features.csv", show_col_types = FALSE)
stopifnot(!anyDuplicated(ft$id), !anyDuplicated(v2$id), all(ft$id %in% v2$id))
chk <- inner_join(select(ft, id, key), select(v2, id, key), by = "id", suffix = c("_ft", "_v2"))
stopifnot(all(chk$key_ft == chk$key_v2))

ft_cols <- setdiff(names(ft), c("id", "key"))
names(ft)[match(ft_cols, names(ft))] <- paste0("ft_", ft_cols)

tab <- v2 |>
  select(id, key, type, source_file, year, title, author, journal, doi_original, doi_final, doi_final_v2,
         crossref_status, abstract_final_v2, abstract_source_v2, abstract_confidence, text_status) |>
  rename(abstract = abstract_final_v2, abstract_source = abstract_source_v2) |>
  left_join(select(ft, -key), by = "id") |>
  mutate(
    has_abstract = !is.na(abstract),
    has_fulltext_features = !is.na(ft_n_chars),
    in_review_queue = id %in% read_csv("data/prisma/abstracts_review_queue.csv", show_col_types = FALSE)$id,
    text_available_for_coding = has_abstract | has_fulltext_features
  )
write_csv(tab, "data/analysis/analysis_table.csv")

cat("rows", nrow(tab), "| has_abstract", sum(tab$has_abstract), "| has features", sum(tab$has_fulltext_features),
    "| text available", sum(tab$text_available_for_coding), "| no text", sum(!tab$text_available_for_coding), "\n")
print(count(tab, has_abstract, has_fulltext_features))
