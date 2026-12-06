# Hosyana Review: decision-support methods in the literature

A systematic review of decision-support methods, coded by method, decision-analysis stage (Keeney-based) and application domain. The pipeline is written in R and packaged as hosyanaReview (functions in `R/`, runnable wrappers in `inst/scripts/`). Counts below are taken from the current data files.

## Current state (from `data/`)

- 12,625 records in the Zotero exports (`bib/bib_raw/*.bib`); 11,151 included after de-duplication and screening (`data/prisma/prisma_counts_full.csv`).
- 7,039 included records had an abstract after enrichment; abstract recovery (Zotero full text, Semantic Scholar, Europe PMC) raised this to 8,949 records with usable text (`data/prisma/abstract_recovery_report.md`). 2,140 have no text.
- Gold sample: 400 records drawn from the abstract frame (`data/gold/frame_summary.txt`). Human coding sheets exist; classifier evaluation is run on them.
- The method x stage x domain matrix is PROVISIONAL (keyword and AI labels) until gold labels cover it.

## Package and pipeline map

The repo is an R package, **hosyanaReview** (`DESCRIPTION`, `NAMESPACE`, `man/`, `tests/`). Every function lives in its own file in `R/`, named after the function. Each pipeline step is a function with paths as arguments (defaults are under the project root via `here::here()`), plus a thin runnable wrapper in `inst/scripts/`. Run from the project root, either with a wrapper (`Rscript inst/scripts/make_prisma_flow.R`) or interactively:

```r
devtools::load_all()          # or library(hosyanaReview) if installed
make_prisma_flow()
```

The data (`data/`, `bib/`, `figures/`, `prompts/`) stays at the project root and is not part of the installed package, so the pipeline runs from a clone. The Rmds load the package with `pkgload::load_all()` (or `library(hosyanaReview)`).

| Step | Function (`inst/scripts/<function>.R` runs it) | Output |
|---|---|---|
| 1. Import, de-duplicate, screen | `prisma_pipeline()` | `data/prisma/records_*.csv`, PRISMA counts |
| 1b. Re-sync with Zotero, retractions, records v2 | `resync_zotero()`, `check_retractions()`, `build_records_v2()` | `data/prisma/zotero_resync_*.csv`, `records_enriched_v2.csv` |
| 2. Enrich DOIs and abstracts | `enrich_records()`, `review_weak_matches()` | `data/prisma/records_enriched.csv` |
| 3. Final PRISMA counts | `prisma_counts_final()` (counting step: `prisma_counts_full()`), `prisma_counts_screening()` (`prisma_screening_counts()`) | `data/prisma/prisma_counts_full.csv` |
| 3b. Whole-process PRISMA flow (chevron figure) | `make_prisma_flow()` | `figures/prisma_flow.png`, `figures/prisma_flow.pdf` |
| 4. Relevance screening (title + abstract) | `relevance_screening()`, `screen_llm_v2()`, `llm_hybrid_dryrun()` (dry run unless `CONFIRM_PAID=yes`) | `data/screening/` (criteria in `criteria.md`) |
| 5. Codebook | `data/codebook/keeney_codebook.csv`, `docs/codebook_keeney.md` | codes for method, stage, domain |
| 6. Abstract recovery | `recover_abstracts_local()` -> `recover_abstracts_api()` -> `recover_abstracts_merge()` | `data/prisma/abstracts_recovered.csv`, `records_enriched_v2.csv` |
| 7. Full-text features and analysis table | `fulltext_features()`, `build_analysis_table()` | `data/analysis/analysis_table.csv` (see `ANALYSIS_TABLE_README.md`) |
| 8. Gold sample | `make_gold_sample()` (archive after the final draw; coder-sheet scripts are archived and must never be rerun) | `data/gold/` (protocol: `docs/gold_sample_plan.md`) |
| 9. Agreement and classifier evaluation | `human_agreement()`, `check_coding_agreement()`, `calibration_report()`, `evaluate_classifier()`; kappa helpers `cohen_kappa()`, `fleiss_kappa()` | `data/gold/eval_*` |
| 10. Matrix outputs | `make_matrix_outputs()`; label sources `resolve_labels()`, `read_ai_labels()`, `read_gold_labels()`; plots `plot_method_stage()`, `plot_method_domain()`, `plot_decade_trend()` | `figures/matrix_*`, `data/analysis/matrix_*.csv` |
| 11. Report | `Rscript -e "rmarkdown::render('index.Rmd')"` (chapters `01`-`05_*.Rmd`) | `index.html` |

Tests: `devtools::test()`; check: `devtools::check()`.

API steps (abstract recovery, LLM labelling) need network access and, for LLM labelling, `ANTHROPIC_API_KEY`; they cache their results under `data/`.

## Regenerating the PRISMA flow figure

`Rscript inst/scripts/make_prisma_flow.R` (project root) or `make_prisma_flow()` rebuilds `figures/prisma_flow.png` and `.pdf` from the data files; every number is read from `data/` and missing numbers show as "pending". After a Zotero re-sync, re-run the pipeline steps above, then run `PRISMA_RESYNC_PENDING=false Rscript inst/scripts/make_prisma_flow.R` to drop the "re-sync pending" footnote (set `ZOTERO_SNAPSHOT_DATE=YYYY-MM-DD` to override the snapshot date, otherwise taken from the last commit touching `bib/bib_raw`). `02_Review.Rmd` includes the PNG.

## Legacy keyword workflow

Retired scripts (first-generation classifier, tag validation, simulated coders, coder sheets, legacy plots, old abstract diagnostics) are no longer in the tree; see `docs/ARCHIVED_SCRIPTS.md` for tags and how to restore them. Never rerun the archived `make_coder_sheets.R` / `make_gold_sheets.R`: they overwrite human-coded sheets.

## Layout

```
R/            hosyanaReview package source: one function per file
inst/scripts/ thin runnable wrappers, one per pipeline function
man/, NAMESPACE, DESCRIPTION, tests/   package metadata, generated docs, testthat tests
bib/          bibliography files used by the report; bib_raw/ = Zotero exports
data/         prisma/, screening/, codebook/, gold/, fulltext/, analysis/, analysis_results/ (legacy), reports/
docs/         codebook_keeney.md, gold_sample_plan.md, screening/ (protocol.md, coder_instructions.md)
figures/      PRISMA and matrix figures
prompts/      LLM labelling prompt
archive/      files no script reads (see archive/README.md)
index.Rmd, 01-05_*.Rmd, References.Rmd   the report
```

## Citation

See `CITATION.cff`.
