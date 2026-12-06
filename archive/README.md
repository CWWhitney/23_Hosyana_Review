# archive/

Files moved here with `git mv` (history kept). Nothing was deleted. Move a file back to restore it.
Before moving, every file was searched for in all `*.R`, `*.Rmd`, `*.yml` and `*.md` files; none is read by a current script.

| Now at | Was at | Why |
|---|---|---|
| `bib/Bib_clean.bib` | `bib/Bib_clean.bib` (19 MB) | Not in any `bibliography:` field and not read by any script. Only mention was a note in `docs/codebook_keeney.md` (path updated). |
| `data/analysis_results/methods_analysis.csv` | same | Earlier run of the legacy keyword classifier (13,304 rows). Superseded by `FINAL_methods_analysis.csv`. Not read anywhere. |
| `data/analysis_results/expanded_methods_analysis.csv` | same | Near-duplicate of `FINAL_methods_analysis.csv` (same 12,625 rows, different columns). Not read anywhere. |
| `data/analysis_results/practical_fulltext_analysis.csv` | same | Near-duplicate of `FINAL_methods_analysis.csv` from an old full-text run (log: `data/reports/practical_analysis.log`). Not read anywhere. |
| `data/analysis_results/methods_classification.csv` | same | 200-row older copy of the root `methods_classification.csv`. The root file is the one `index.Rmd` writes, so it stays. |

Kept in place because scripts use them: `data/analysis_results/FINAL_methods_analysis.csv` and `COMPREHENSIVE_methods_classification.csv` (legacy workflow: `run_comprehensive_analysis.R`, `R/classify_methods.R`, `scripts/r/*`), and root `methods_classification.csv` (`index.Rmd`).
