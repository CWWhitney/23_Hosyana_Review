# Analysis table: `data/analysis/analysis_table.csv`

Built by `Rscript R/build_analysis_table.R` (after `R/recover_abstracts_merge.R`). One row per included record
(11,151). Sources: `data/prisma/records_enriched_v2.csv` (metadata + abstracts) left-joined to
`data/fulltext/fulltext_features.csv`.

## Join
- Key: `id` (unique in both files; `key` is asserted equal). Features file: 4,180 rows, no duplicate ids, all ids present in the records.
- Features exist only for included records whose Zotero extracted text was usable (>= 1,000 chars and the title words found in the text). Coverage of the 4,112 originally missing abstracts: 1,595 records.

## Columns (stable contract; new columns may be appended, existing ones are not renamed)
| column | meaning |
|---|---|
| id, key, type, source_file, year, title, author, journal | record metadata |
| doi_original, doi_final, doi_final_v2 | DOI before / after v1 enrichment / plus DOIs accepted by recovery APIs |
| crossref_status | v1 Crossref check flag |
| abstract, abstract_source | v2 abstract (v1 abstract, else recovered) and its route |
| abstract_confidence | `original_pipeline` (v1), `high` (API match: title >= 0.95, year gap <= 1, author found), `medium` (Zotero full text after an Abstract heading), NA |
| text_status | `abstract`, `fulltext_only`, `lead_text_only_unreviewed`, `no_text` |
| ft_n_chars, ft_uncertain_per10k, ft_decision_per10k, ft_m_* (14 method counts), ft_methods_excerpt | full-text features (prefix `ft_` added to the original names); NA when no features |
| has_abstract | abstract is non-missing |
| has_fulltext_features | ft_* present |
| in_review_queue | record has a candidate in `data/prisma/abstracts_review_queue.csv` (not counted as abstract) |
| text_available_for_coding | `has_abstract OR has_fulltext_features` |

## For the gold-sample frame
Re-draw the frame from `has_abstract` / `text_available_for_coding`. Refresh chain:
`recover_abstracts_local.R` -> `recover_abstracts_api.R` -> `recover_abstracts_merge.R` -> `build_analysis_table.R`.
Review-queue decisions are not yet read back by the merge script; accepted queue rows should be appended to
`abstracts_recovered.csv` (same columns) with `match_confidence = "reviewed"`.
