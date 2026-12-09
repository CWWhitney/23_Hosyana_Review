# Hosyana Review: decision-support methods in the literature

A systematic review of decision-support methods, coded by method, decision-analysis stage (Keeney-based) and application domain. The pipeline is written in R and packaged as hosyanaReview (functions in `R/`, runnable wrappers in `inst/scripts/`). Counts below are taken from the current data files.

## Current state (from `data/`)

- 12,625 records in the Zotero exports (`bib/bib_raw/*.bib`); 11,151 included after de-duplication and screening, 11,093 after the Zotero re-sync (50 removed from Zotero, 8 retracted; plus 73 records added from the reference lists of included sources, tagged `identification_route = citation_chasing` and not yet screened) (`data/prisma/v3/prisma_counts_full.csv`; the v1 files keep the pre-re-sync numbers).
- 7,039 included records had an abstract after enrichment; abstract recovery (Zotero full text, Semantic Scholar, Europe PMC) raised this to 8,949 records with usable text (`data/prisma/abstract_recovery_report.md`). 2,140 have no text. After the re-sync (v2): 6,991 abstracts, 8,900 with usable text, 2,193 without. Final Zotero collection (v3, `data/prisma/v3/`, after "Find Available PDFs"): 8,355 abstracts, 8,958 with usable text (58 recovered via Zotero: 47 abstracts, 11 full-text features), 2,135 without. These 2,135 are reports not retrieved (kept, not excluded, not assessable for method classification), characterised by `characterise_missing_text()` and justified in `docs/missing_text_justification.md`.
- Gold sample: 400 records drawn (394 in `data/gold/gold_sample_v2.csv` after dropping 3 records removed from Zotero and 3 retracted ones; not redrawn) from the abstract frame (`data/gold/frame_summary.txt`). Human coding sheets exist; classifier evaluation is run on them.
- The method x stage x domain matrix is PROVISIONAL (keyword and AI labels) until gold labels cover it.

## Package and pipeline map

The repo is an R package, **hosyanaReview** (`DESCRIPTION`, `NAMESPACE`, `man/`, `tests/`). Every function lives in its own file in `R/`, named after the function. Each pipeline step is a function with paths as arguments (defaults are under the project root via `here::here()`), plus a thin runnable wrapper in `inst/scripts/`. Run from the project root, either with a wrapper (`Rscript inst/scripts/build_prisma_sankey.R`) or interactively:

```r
devtools::load_all()          # or library(hosyanaReview) if installed
build_prisma_sankey()
```

The data (`data/`, `bib/`, `figures/`, `prompts/`) stays at the project root and is not part of the installed package, so the pipeline runs from a clone. The Rmds load the package with `pkgload::load_all()` (or `library(hosyanaReview)`).

| Step | Function (`inst/scripts/<function>.R` runs it) | Output |
|---|---|---|
| 1. Import, de-duplicate, screen | `prisma_pipeline()` | `data/prisma/records_*.csv`, PRISMA counts |
| 1b. Re-sync with Zotero, retractions, records v2 | `resync_zotero()`, `check_retractions()`, `build_records_v2()` | `data/prisma/zotero_resync_*.csv`, `records_enriched_v2.csv` |
| 2. Enrich DOIs and abstracts | `enrich_records()`, `review_weak_matches()` | `data/prisma/records_enriched.csv` |
| 3. Final PRISMA counts | `prisma_counts_final()` (counting step: `prisma_counts_full()`), `prisma_counts_screening()` (`prisma_screening_counts()`) | `data/prisma/prisma_counts_full.csv` |
| 3b. Whole-process PRISMA flow (Sankey) | `build_prisma_sankey()` | `figures/prisma_flow.png`, `figures/prisma_flow.pdf` |
| 4. Relevance screening (title + abstract) | `relevance_screening()`, `screen_llm_v2()`, `llm_hybrid_dryrun()` (dry run unless `CONFIRM_PAID=yes`) | `data/screening/` (criteria in `criteria.md`) |
| 5. Codebook | `data/codebook/keeney_codebook.csv`, `docs/codebook_keeney.md` | codes for method, stage, domain |
| 6. Abstract recovery | `recover_abstracts_local()` -> `recover_abstracts_api()` -> `recover_abstracts_merge()` | `data/prisma/abstracts_recovered.csv`, `records_enriched_v2.csv` |
| 7. Full-text features and analysis table | `fulltext_features()`, `build_analysis_table()` | `data/analysis/analysis_table.csv` (see `ANALYSIS_TABLE_README.md`) |
| 8. Gold sample | `make_gold_sample()` (archive after the final draw; coder-sheet scripts are archived and must never be rerun) | `data/gold/` (protocol: `docs/gold_sample_plan.md`) |
| 9. Agreement and classifier evaluation | `human_agreement()`, `check_coding_agreement()`, `calibration_report()`, `evaluate_classifier()`; kappa helpers `cohen_kappa()`, `fleiss_kappa()` | `data/gold/eval_*` |
| 10. Matrix outputs | `make_matrix_outputs()`; label sources `resolve_labels()`, `read_ai_labels()`, `read_gold_labels()`; plots `plot_method_stage()`, `plot_method_domain()`, `plot_decade_trend()` | `figures/matrix_*`, `data/analysis/matrix_*.csv` |
| 11. Report | `Rscript -e "rmarkdown::render('index.Rmd')"` (chapters `01`-`05_*.Rmd`) | `index.html` |

Tests: `devtools::test()`; check: `devtools::check()`.

Re-sync to the final Zotero library: `inst/scripts/build_resync_v3.R` (`ZOTERO_SQLITE` = read-only copy of `zotero.sqlite`); never overwrites v1/v2.

Further recovery for the records without text (free, no LLM): `recover_oa()` (Unpaywall/CORE; `UNPAYWALL_EMAIL`, `CORE_API_KEY`; `n_max = 25` pilot, `dry_run = TRUE`), `build_ill_list()` and `ingest_ill_scans()` (interlibrary loan for books and chapters); see `docs/recovery_howto.md`. `characterise_missing_text()` reads their results into protocol steps 3 and 4.

API steps (abstract recovery, LLM labelling) need network access and, for LLM labelling, `ANTHROPIC_API_KEY`; they cache their results under `data/`.

## Regenerating the PRISMA flow figure

`Rscript inst/scripts/build_prisma_sankey.R` (project root) or `build_prisma_sankey()` rebuilds `figures/prisma_flow.png` and `.pdf` from the v3 data files (`PRISMA_VERSION=v2` or `v1` reproduces the pre-re-sync figure) as a Sankey diagram; the first cleaning round, when all PDFs and data were imported into Zotero (erroneous hits such as syllabi, reference lists, websites and theses, preprints, duplicates), is shown as **Import cleaning** with its combined number only, because no breakdown is recorded; every number is read from `data/` and missing numbers show as "pending". The Zotero re-sync is built with `Rscript inst/scripts/build_resync_v2.R` (no paid calls), which writes `data/prisma/v2/`, `data/analysis/v2/`, `figures/v2/`, `data/fulltext/v2/` and `data/gold/gold_sample_v2.csv`. The 14 records moved to other Zotero collections are kept and flagged; moving them back is manual (`docs/zotero_move_back.md`), and re-running `build_resync_v2.R` afterwards clears the flag. Set `ZOTERO_SNAPSHOT_DATE=YYYY-MM-DD` to override the snapshot date. `02_Review.Rmd` includes the PNG.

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
