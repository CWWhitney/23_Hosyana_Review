# archive/prisma_figures_old/

Superseded PRISMA / Sankey figures and data, moved with `git mv` (history kept, nothing deleted). The one current PRISMA figure is `figures/prisma_flow.png` (+ `.pdf`), built by `build_prisma_sankey()`.
Before moving, `*.R`, `*.Rmd`, `*.md`, `*.yml` were searched; no current script or chapter reads any of these (the only mention is a log line in `data/reports/final_analysis.log`, and the disabled `run_legacy_sankey` appendix in `index.Rmd`).

| Now at | Was at | What it is |
|---|---|---|
| `02_PRISMA_Flow.png` | `figures/02_PRISMA_Flow.png` | Original hand-made PowerPoint PRISMA export (kept as the user's original). |
| `sankey_plots/comprehensive_sankey_<decade>.pdf` (1970-2024) | `figures/sankey_plots/` | Legacy decade method Sankeys from the first-generation classifier. |
| `sankey_plots/methods_evolution_sankey.png` | `figures/sankey_plots/` | Legacy methods-evolution Sankey (not used by Results/Discussion). |
| `interactive/decade_method_sankey.html`, `interactive/method_evolution_sankey.html` | `figures/interactive/` | Legacy interactive Sankeys. |
| `data_reports/FINAL_sankey_data.json`, `data_reports/sankey_data.json` | `data/reports/` | Input data of the legacy Sankeys (written by the old analysis script). |

Stale knit leftovers `index_files/figure-html/prisma_flow-1.png/.pdf` were untracked (not archived) and `index_files/` is now gitignored.
Move a file back with `git mv` to restore it.
