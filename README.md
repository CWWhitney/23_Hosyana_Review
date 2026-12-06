# Hosyana Review: decision-support methods in the literature

A systematic review of decision-support methods, coded by method, decision-analysis stage (Keeney-based) and application domain. The pipeline is written in R and driven by scripts in `R/`. Counts below are taken from the current data files.

## Current state (from `data/`)

- 12,625 records in the Zotero exports (`bib/bib_raw/*.bib`); 11,151 included after de-duplication and screening (`data/prisma/prisma_counts_full.csv`).
- 7,039 included records had an abstract after enrichment; abstract recovery (Zotero full text, Semantic Scholar, Europe PMC) raised this to 8,949 records with usable text (`data/prisma/abstract_recovery_report.md`). 2,140 have no text.
- Gold sample: 400 records drawn from the abstract frame (`data/gold/frame_summary.txt`). Human coding sheets exist; classifier evaluation is run on them.
- The method x stage x domain matrix is PROVISIONAL (keyword and AI labels) until gold labels cover it.

## Pipeline (run from the project root)

| Step | Script | Output |
|---|---|---|
| 1. Import, de-duplicate, screen | `R/prisma_pipeline.R` | `data/prisma/records_*.csv`, PRISMA counts |
| 2. Enrich DOIs and abstracts | `R/enrich_records.R`, `R/review_weak_matches.R` | `data/prisma/records_enriched.csv` |
| 3. Final PRISMA counts and figure | `R/prisma_counts_final.R`, `R/plot_prisma.R` | `data/prisma/prisma_counts_full.csv`, `figures/02_PRISMA_Flow.png` |
| 3b. Whole-process PRISMA flow (chevron figure) | `Rscript R/make_prisma_flow.R` | `figures/prisma_flow.png`, `figures/prisma_flow.pdf` |
| 4. Relevance screening (title + abstract) | `R/relevance_screening.R` | `data/screening/` (criteria in `criteria.md`) |
| 5. Codebook | `data/codebook/keeney_codebook.csv`, `docs/codebook_keeney.md` | codes for method, stage, domain |
| 6. Abstract recovery | `R/recover_abstracts_local.R` -> `recover_abstracts_api.R` -> `recover_abstracts_merge.R` | `data/prisma/abstracts_recovered.csv`, `records_enriched_v2.csv` |
| 7. Full-text features and analysis table | `R/fulltext_features.R`, `R/build_analysis_table.R` | `data/analysis/analysis_table.csv` (see `ANALYSIS_TABLE_README.md`) |
| 8. Gold sample and coder sheets | `R/make_gold_sample.R`, `R/make_gold_sheets.R`, `R/make_coder_sheets.R` | `data/gold/` (protocol: `docs/gold_sample_plan.md`) |
| 9. Classifier evaluation | `R/evaluate_classifier.R`, `R/check_coding_agreement.R` | `data/gold/eval_*` |
| 10. Matrix outputs | `R/make_matrix_outputs.R` | `figures/matrix_*`, `data/analysis/matrix_*.csv` |
| 11. Report | `Rscript -e "rmarkdown::render('index.Rmd')"` (chapters `01`-`05_*.Rmd`) | `index.html` |

API steps (abstract recovery, LLM labelling) need network access and, for LLM labelling, `ANTHROPIC_API_KEY`; they cache their results under `data/`.

## Regenerating the PRISMA flow figure

`Rscript R/make_prisma_flow.R` (project root) rebuilds `figures/prisma_flow.png` and `.pdf` from the data files; every number is read from `data/` and missing numbers show as "pending". After a Zotero re-sync, re-run the pipeline steps above, then run `PRISMA_RESYNC_PENDING=false Rscript R/make_prisma_flow.R` to drop the "re-sync pending" footnote (set `ZOTERO_SNAPSHOT_DATE=YYYY-MM-DD` to override the snapshot date, otherwise taken from the last commit touching `bib/bib_raw`). `02_Review.Rmd` includes the PNG.

## Legacy keyword workflow

`run_comprehensive_analysis.R`, `R/classify_methods.R` and `scripts/r/` are the first-generation keyword classifier. They read `bib/bib_raw/*.bib` directly and write `data/analysis_results/FINAL_methods_analysis.csv` and `COMPREHENSIVE_methods_classification.csv`, plus the `sankey_*.pdf` files. They predate screening and abstract recovery, so their counts (e.g. 12,625 papers) are not the included set above.

## Layout

```
R/            pipeline scripts (see table)
bib/          bibliography files used by the report; bib_raw/ = Zotero exports
data/         prisma/, screening/, codebook/, gold/, fulltext/, analysis/, analysis_results/ (legacy), reports/
docs/         codebook_keeney.md, gold_sample_plan.md, screening/ (protocol.md, coder_instructions.md)
figures/      PRISMA and matrix figures
prompts/      LLM labelling prompt
scripts/r/    legacy workflow helpers
archive/      files no script reads (see archive/README.md)
index.Rmd, 01-05_*.Rmd, References.Rmd   the report
```

## Citation

See `CITATION.cff`.
