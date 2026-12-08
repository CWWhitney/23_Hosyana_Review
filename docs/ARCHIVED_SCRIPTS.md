# Archived scripts

These scripts were used at some point in the review but are no longer part of the active pipeline. They were removed from the working tree and are kept in git under local annotated tags (tags are not pushed unless you push them: `git push origin 'refs/tags/archive/*'`).

Restore one file to inspect it: `git show <tag>:R/<file>` (or `git show <tag>:R/<file> > archive/<file>` to put it back; do not restore into `R/`, which is now the hosyanaReview package source and is loaded as a whole). Restore a directory: `git checkout <tag> -- <dir>`. Data files produced by these scripts were **not** deleted.

> **Never rerun `make_coder_sheets.R` or `make_gold_sheets.R`.** They write blank coder sheets and would overwrite the human-coded sheets in `data/screening/coder_sheets/` and `data/gold/human_sheets/`.

Still active, to archive after the final gold draw (after the Zotero re-sync): `R/make_gold_sample.R` (function `make_gold_sample()`, wrapper `inst/scripts/make_gold_sample.R`).

## `archive/coder-sheets-v1`

| Script | What it did | Outputs | Why retired |
|---|---|---|---|
| `R/make_coder_sheets.R` | One Excel file per coder for the 300-record validation sample | `data/screening/coder_sheets/coder_<name>.xlsx` | Sheets are filled in by humans; a rerun overwrites them |
| `R/make_gold_sheets.R` | Blank gold-sample coding sheets and coder assignment | `data/gold/human_sheets/gold_coder_<name>.xlsx`, `data/gold/coder_assignment.csv` | Same; sheets have been handed out and filled |

## `archive/tag-validation`

Validation of AI screening against the team's own Zotero tags (`bin` / `read`). Superseded by the human-coded 300-record sample and `R/human_agreement.R`.

| Script | What it did | Outputs |
|---|---|---|
| `R/make_human_tag_validation.R` | Blind validation set (346 records) from Zotero tags | `data/screening/human_tag_validation/{records,key}.csv` |
| `R/enrich_tag_validation.R` | Filled missing abstracts (Crossref, local full text) | updated `records.csv` |
| `R/setup_tag_validation_agents.R` | Folders for three blind AI screeners | agent folders |
| `R/compare_tag_validation.R` | AI vs tag comparison | `comparison.csv`, `contradictions.csv` |
| `R/diagnose_tag_validation.R` | Per-record disagreement diagnosis | `data/screening/diagnosis/tag_validation_diagnosis.csv` |
| `R/make_spot_check_package.R` | Spot-check package for human reviewers | `data/screening/spot_check/` |
| `R/show_records.R` | Print records of a coder folder for reading | console |

## `archive/simulated-coders`

| Script | What it did | Outputs |
|---|---|---|
| `R/setup_simulated_coders.R` | Three simulated (AI) coders for the 300-record sample | `data/screening/simulated_coders/<name>/` |
| `R/check_simulated_agreement.R` | Agreement/kappa between simulated coders | `agreement.csv`, `labels_wide.csv`, `disagreements.csv` |

Retired: a process test only, replaced by the real human coders.

## `archive/sankey-prisma-legacy`

| Script | What it did | Replaced by |
|---|---|---|
| `R/plot_sankey.R` | `plot_sankey()` used for the decade Sankeys | matrices from `inst/scripts/make_matrix_outputs.R` |
| `R/plot_prisma.R` | `plot_prisma()` ggplot PRISMA figure (`archive/prisma_figures_old/02_PRISMA_Flow.png`) | `inst/scripts/build_prisma_sankey.R` (`figures/prisma_flow.png`) |
| `R/make_prisma_flow.R`, `inst/scripts/make_prisma_flow.R` | `make_prisma_flow()` box/chevron PRISMA process figure (`figures/prisma_flow.png/.pdf`) | `build_prisma_sankey()` (same output files) |


In the Sankey the 5,000+ reported hits that did not reach the Zotero export are named **Import cleaning** (erroneous hits, preprints, duplicates; no breakdown recorded).

The box-style code is kept in git history: `git show archive/prisma-flow-boxes:R/make_prisma_flow.R` (tag `archive/prisma-flow-boxes`).

`03_Data_Import_Pre_Processing.Rmd` now includes `figures/prisma_flow.png`. The legacy Sankey appendix in `index.Rmd` is off by default (`run_legacy_sankey <- FALSE`); to run it, restore `plot_sankey.R` into `archive/` first (see above; not into `R/`).

## `archive/legacy-pipeline`

First-generation keyword classifier, reading `bib/bib_raw/*.bib` directly (predates screening and abstract recovery; its counts, e.g. 12,625 papers, are not the included set).

- `run_comprehensive_analysis.R`, `R/classify_methods.R`, `scripts/r/create_comprehensive_{csv,sankey}.R`: wrote `data/analysis_results/FINAL_methods_analysis.csv`, `COMPREHENSIVE_methods_classification.csv`, `sankey_*.pdf`.
- `qs/`: vendored source of the `qs` R package (including `Bib_valid_only.qs`); nothing reads it.

## `archive/abstract-recovery-v0`

| Script | What it did | Why retired |
|---|---|---|
| `R/diagnose_missing_abstracts.R` | One-off diagnosis of records without abstracts (`data/prisma/missing_abstracts_diagnosis*.csv`) | Superseded by the `recover_*` scripts and their report; nothing read its outputs |
| `R/fulltext_abstract.R` | Helpers reading Zotero full-text cache (`ft_abstract_for_record()` etc.) | Functions moved unchanged into one file per function in `R/` (`ft_abstract_for_record.R`, `read_ft_text.R`, `title_in_text.R`, `abstract_from_text.R`, ...); `recover_abstracts_local()` and `fulltext_features()` now call them |
