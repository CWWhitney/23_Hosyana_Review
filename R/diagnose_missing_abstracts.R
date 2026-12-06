# ============================================================
# Diagnose the records that still have no abstract in records_enriched.csv
# Run: Rscript R/diagnose_missing_abstracts.R
# Output: data/prisma/missing_abstracts_diagnosis.csv  (one row per missing record, with route flags)
#         data/prisma/missing_abstracts_diagnosis_summary.csv (counts by dimension)
# ============================================================
source("R/recover_common.R")
source("R/fulltext_abstract.R")

m <- load_missing()

split_paths <- function(f) if (is.na(f) || f == "") character(0) else str_squish(str_split(f, ";")[[1]])
paths <- map(m$file, split_paths)

m <- m |> mutate(
  has_doi        = !is.na(doi_final),
  has_file_field = lengths(paths) > 0,
  has_pdf_field  = map_lgl(paths, ~ any(str_detect(.x, regex("\\.pdf$", TRUE)))),
  pdf_on_disk    = map_lgl(paths, ~ any(str_detect(.x, regex("\\.pdf$", TRUE)) & file.exists(.x))),
  has_url        = str_detect(coalesce(note, ""), "https?://"),
  ft_cache_file  = map_chr(file, ft_file_for_record),
  has_ft_cache   = !is.na(ft_cache_file),
  era = cut(year, c(0, 1999, 2009, 2019, 2100), labels = c("<=1999", "2000s", "2010s", "2020s")),
  doi_status = ifelse(has_doi, "has_doi", "no_doi")
)

# local route: how likely is a usable text? (cache or PDF on disk)
m <- m |> mutate(local_text_possible = has_ft_cache | pdf_on_disk,
                 route_priority = case_when(
                   has_ft_cache ~ "1_zotero_fulltext",
                   pdf_on_disk ~ "2_pdf_extract",
                   has_doi ~ "3_api_by_doi",
                   TRUE ~ "4_api_by_title"))

write_csv(select(m, id, key, type, source_file, year, era, has_doi, doi_final, crossref_status,
                 has_file_field, has_pdf_field, pdf_on_disk, has_url, has_ft_cache, route_priority),
          "data/prisma/missing_abstracts_diagnosis.csv")

dims <- c("type", "era", "source_file", "doi_status", "has_file_field", "pdf_on_disk", "has_url",
          "has_ft_cache", "route_priority", "crossref_status")
summ <- map_dfr(dims, ~ m |> count(value = as.character(.data[[.x]])) |> mutate(dimension = .x, .before = 1))
write_csv(summ, "data/prisma/missing_abstracts_diagnosis_summary.csv")
print(summ, n = Inf)
cat("\nMissing:", nrow(m), "| with any local text:", sum(m$local_text_possible), "\n")
