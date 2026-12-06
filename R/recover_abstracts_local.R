# ============================================================
# Route 1: abstracts from Zotero's extracted full text (local, free, no API)
# Run: Rscript R/recover_abstracts_local.R
# Output: data/prisma/abstracts_local_candidates.csv
#   id, key, abstract, source, confidence, ft_chars, note
#   source "zotero_fulltext"       text after an 'Abstract'/'Summary' heading, title words found in text
#   source "zotero_fulltext_lead"  no heading: first 1800 chars. FLAG ONLY, never merged as an abstract.
# Uses abstract_from_text() from R/fulltext_abstract.R (wrong-attachment and contents-list checks included).
# ============================================================
source("R/recover_common.R")
source("R/fulltext_abstract.R")

m <- load_missing()
m$ft <- map_chr(m$file, ft_file_for_record)
todo <- m |> filter(!is.na(ft))
message("Zotero text files to read: ", nrow(todo))

one <- function(f, title) {
  txt <- read_ft_text(f)
  n <- nchar(txt)
  if (n < 300) return(tibble(abstract = NA_character_, source = NA_character_, ft_chars = n, note = "text_too_short"))
  if (!title_in_text(title, txt)) return(tibble(abstract = NA_character_, source = NA_character_, ft_chars = n, note = "title_not_in_text_wrong_attachment"))
  a <- abstract_from_text(txt, title)
  tibble(abstract = a$abstract, source = a$source, ft_chars = n, note = NA_character_)
}
res <- map2_dfr(todo$ft, todo$title, one)
out <- bind_cols(todo[, c("id", "key")], res) |>
  mutate(confidence = case_when(source == "zotero_fulltext" ~ "medium",
                                source == "zotero_fulltext_lead" ~ "low", TRUE ~ NA_character_))

write_csv(out, "data/prisma/abstracts_local_candidates.csv")
cat("\nBy source:\n"); print(count(out, source, confidence, note))
