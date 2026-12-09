# Consolidation (integration branch `cwwhitney-consolidate-branches`)

For review. Nothing is merged to `main`; no PR opened; no paid API calls.

## Branches included

| Branch | Tip | How included |
|---|---|---|
| cwwhitney-keeney-codebook-schema | 4722c8d | already in chain (ancestor, verified) |
| cwwhitney-gold-sample-and-classifier | 1dc3253 | already in chain |
| cwwhitney-abstract-fulltext-recovery | ad3afad | already in chain |
| cwwhitney-matrix-outputs-and-writeup | 986f8ec | already in chain |
| cwwhitney-repo-housekeeping | fd14ea9 | already in chain |
| cwwhitney-prisma-flow-in-r | faff9eb | already in chain |
| cwwhitney-zotero-resync | b36ca4c | already in chain |
| cwwhitney-screening-recalibration | eb1c7db | merged (b4964a3), no conflicts |
| cwwhitney-ai-filled-coder-sheets | c7e4097 | merged (40a4439), no conflicts; stays under `data/screening/ai_filled/`, labelled AI |
| main | 4fd3edf | merged (2ca340c) so the branch fast-forwards onto main later |

`main` held two commits the chain lacked: 4fd3edf (the human-filled coder sheets) and ee79368 (Sankey PDF removal).

## Conflicts and resolution

- `data/screening/coder_sheets/coder_{Cory,Dorcas,Prajna}.xlsx` conflicted: main has the human-filled sheets, the recalibration branch had refreshed blank sheets at the same path. Resolution: human-filled kept at the original path (byte-identical to the attachments, checked by md5); a copy sits in `coder_sheets/human_filled/`; the refreshed blank criteria_v2 sheets moved to `coder_sheets/blank_criteria_v2/`.
- `R/make_coder_sheets.R` is retired (tag `archive/coder-sheets-v1`) because a rerun would overwrite human data; never rerun it.
- Human sheets were already in history (4fd3edf on main), so they were not new.

## Docs

`docs/` removed from `.gitignore`. Tracked: `docs/codebook_keeney.md`, `docs/gold_sample_plan.md`, and `docs/screening/{protocol,coder_instructions}.md` (existed only as ignored files in another worktree; copied in). `R/calibration_report.R` references to these paths now resolve. README tree updated.

## Human agreement (HUMAN labels)

`R/human_agreement.R` -> `data/screening/human_agreement/` (report, pairwise kappa, consensus, comparisons). Cohen kappa 0.87-0.88 pairwise, Fleiss 0.875 (target 0.70); consensus 183 exclude / 56 include / 61 unsure, no 3-way splits. AI-filled consensus vs human consensus: kappa 0.775. No LLM v2 screen exists, so no LLM-vs-human kappa yet.

## Sanity checks

`Rscript inst/scripts/build_prisma_sankey.R` OK (was `R/make_prisma_flow.R`); `R/make_matrix_outputs.R` OK; `index.Rmd` knits (output to a temp dir). Regenerated figures were reverted to avoid noise.

## Open decisions

1. ~~Drop or keep the 6 affected gold records~~ Resolved: dropped (3 removed from Zotero, 3 retracted) in `data/gold/gold_sample_v2.csv` (394 rows; dropped ids and reasons in `gold_sample_v2_dropped.csv`; not redrawn). Record 6561 (moved to another collection, still in the library) is kept and flagged.
2. ~~Rerun the pipeline on `records_master_v2.csv`~~ Done (`build_resync_v2()`, outputs in `data/*/v2/`, `figures/v2/`). Not re-run: paid screening, live Europe PMC title lookups for uncached records (v1 candidates re-merged instead), Semantic Scholar/CORE (no keys), full-text features (v1 filtered).
3. Open: approve the paid LLM v2 screening run (`R/screen_llm_v2.R`, cost-gated).
4. Open: obtain free Semantic Scholar / CORE API keys for abstract recovery.
5. Method family merge.
6. Keeney reference gaps in the bibliography.
7. Humans are done with the calibration sheets: decide whether criteria_v2 (survey/SEM scope rule) is final.
8. ~~Zotero re-sync handling~~ Resolved: the 14 records moved to other Zotero collections are kept (included, flagged); 50 removed-from-Zotero and 8 retracted records are excluded in the flow (11,151 -> 11,093); the 73 new items were added deliberately from the reference lists of already-included sources (citation chasing, PRISMA 2020 "other methods"; `identification_route = citation_chasing`). They are a separate inflow in the flow, still to be screened and coded like the others, and stay out of TOTAL included and the analysis table until then. Moving the 14 back is manual (no safe Zotero write route; see `docs/zotero_move_back.md`, `data/prisma/v2/zotero_move_back_14.csv`); once done, re-running `build_resync_v2.R` clears the moved-out flag.
9. Open: screen the 73 citation-chasing records and the 11,093 retained records with the v2 LLM screen (same cost gate as #3); the final INCLUDED count stays pending until then.

10. Open: the 2,135 records (v3; 2,193 in v2) without text are now "reports not retrieved" (kept, not excluded; `characterise_missing_text()`, `docs/missing_text_justification.md`). Decide on further recovery (CORE/Unpaywall, interlibrary loan for books and chapters) and on human title screening of a sample.
    Tools built (`recover_oa()`, `build_ill_list()`, `ingest_ill_scans()`; `docs/recovery_howto.md`). To do by the user: set `CORE_API_KEY` and `UNPAYWALL_EMAIL` in `~/.Renviron`, run the pilot and full OA run, and request the ILL batches via the library.

## Retired scripts

Old scripts (coder sheets, tag validation, simulated coders, legacy Sankey/PRISMA plots, first-generation classifier in `run_comprehensive_analysis.R`, `R/classify_methods.R`, `scripts/`, `qs/`, old abstract diagnostics) were removed from the tree and kept under local `archive/*` git tags. See `docs/ARCHIVED_SCRIPTS.md`. `R/make_gold_sample.R` stays until the final gold draw.

11. Final Zotero collection (v3, `build_resync_v3()`, `data/prisma/v3/`, `data/analysis/v3/`, `data/fulltext/v3/`, `figures/v3/`): library unchanged vs v2 in membership (0 added, 0 removed, 0 status changes; 73 citation-chasing records kept). 474 new PDF attachments on export items from Zotero "Find Available PDFs"; text re-extracted only for those (local, no LLM). Reports not retrieved 2,193 -> 2,135; usable text 8,900 -> 8,958; 58 recovered via Zotero (47 abstracts, 11 full-text features). The 14 flagged moved-out records were NOT moved back (17 still in other collections, 15 included). Gold sample unchanged (`data/gold/gold_sample_v3_check.csv` lists affected records). Crossref retraction check not re-run. Open: screening of new/citation-chasing records; ILL/OA for the remaining records.
