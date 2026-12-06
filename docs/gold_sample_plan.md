# Gold sample and classifier evaluation: plan and protocol

Status: draft for review. New files only; the existing pipeline, data and `data/screening/criteria.md` are unchanged.

## 1. Sampling design (`R/make_gold_sample.R`, seed 20261205)

- **Frame:** retained records with an abstract. 11,151 retained (`data/prisma/prisma_counts_full.csv`); 4,112 have no abstract and are excluded (reported, not sampled; E0 records need full text and are a separate task) -> **frame N = 7,039**.
- **Re-draw after screening:** `Rscript R/make_gold_sample.R --frame-ids <csv with id column of records that passed criteria_v2> [--n 400] [--seed ...]`. The frame is intersected with has-abstract. Sheet building (`make_gold_sheets.R`) is archived, see `docs/ARCHIVED_SCRIPTS.md`; restore it from tag `archive/coder-sheets-v1` only for a new draw, never into a folder holding human-coded sheets. Records already coded keep their labels (ids are stable); a re-draw is a new sample, so do not pool weights across draws.
- **Strata (cells):** rarest-first keyword family (the 13 `index.Rmd` families via `detect_methods_hierarchical` rules, read directly from `index.Rmd`; a record with several hits goes to its rarest family; "none") x relevance-likelihood stratum from `triage` in `records_for_screening.csv` (A high+medium, B low, C none). Decade is balanced by systematic sampling after sorting on year inside each cell (decades: <=1999, 2000s, 2010s, 2020s). Relevance strata are oversampled for screener-positive (45 / 35 / 20 target split) but all three levels stay represented so false positives are measurable. Manual `tag_read` / `tag_bin` are stored (not shown to coders).
- **Target counts:** 26 per family stratum (13 x 26 = 338; DA 27) and 61 "none" = **400**. Realised: 203 A, 144 B, 53 C; decades 20 / 68 / 189 / 123. Full table: `data/gold/strata_allocation.csv`.
- **Weights:** w = N_cell / n_cell (sum = 7,039). Population-level precision/recall use these weights; unweighted sample figures are reported too. CIs by stratified bootstrap over cells.
- **Caveat:** `triage` is a keyword heuristic, not a screening decision. Once screening is finished, replace it with the screening label (or screener score).

## 2. Sample-size justification

Items available per keyword family (records in the sample with a keyword hit, incl. incidental hits from other strata): 26-111 (`data/gold/frame_summary.txt`). Wilson 95% half-width for precision (`sample_size_table.csv`): n=26 -> +-0.15 at p=0.8; n=40 -> +-0.12; n=60 -> +-0.10. Rare families (Fuzzy, Real options, Game, Behavioural) therefore get about +-0.15; the widest. Recall depends on gold-positive counts, which are only known after coding (AI pre-code test: 22-87 positives per family). To halve the width in a rare family, quadruple its items; not planned. Codes with <10 gold positives are reported without CI interpretation.

## 3. Coding

- Coders: Cory, Dorcas, Prajna (names editable). `data/gold/human_sheets/gold_coder_<name>.xlsx` (BLANK): sheets README, papers (title + abstract), coding (51 rows per paper, `coding_template.csv` format, coder_type = human), codebook. About 163 papers per coder.
- **Overlap:** 88 of 400 records (22%, stratified over families) are double-coded by rotating coder pairs (`data/gold/coder_assignment.csv`; not visible to coders). Gives kappa per code (>= 5 pairs) and per dimension.
- Rules: `docs/codebook_keeney.md`. Disagreements: third reader or consensus meeting; record in `data/gold/adjudication.csv` (id, code_id, value). Undone disagreements are dropped from the gold and counted.
- **AI pre-coding:** `data/gold/ai_precoded/` (10 blind subagents, 40 records each, title + abstract only, no keyword hits). Labelled AI, never mixed with human data. Used only for the pipeline test and, if wanted, for triage after human coding.

## 4. Evaluation (`R/evaluate_classifier.R`)

- (a) keyword classifier: M01-M13 from the index.Rmd regexes (M99 and the other dimensions have no keyword prediction).
- (b) hybrid: LLM labels following `prompts/llm_label_prompt.md` + keyword hit as feature (METHOD codes: 5-fold cross-validated logistic regression; other codes: LLM label). Training the combiner needs the human gold; with ~400 records use cross-validation, never train and test on the same records.
- Outputs per code and per dimension: precision, recall, F1 (weighted and unweighted) with bootstrap 95% CIs, 2x2 confusion per code, STUDY confusion, keyword-vs-gold METHOD matrix, inter-rater kappa.
- `R/llm_hybrid_dryrun.R`: builds the prompt and estimates cost; no API call. Estimate at ASSUMED prices (check before use): 400 records ~ 0.25M input / 52k output tokens, ~ $0.13 (small), $1.5 (mid), $7.7 (large) per run; whole frame (7,039) ~ $2 / $26 / $129.
- **Pipeline test done:** `data/gold/eval_pipeline_test_ai/` uses AI pre-codes as pseudo-gold and a synthetic 10%-flip "LLM". It checks the code only. Against AI pre-codes the keyword METHOD micro P/R is 0.70 / 0.71 (unweighted). Not an accuracy estimate.

## 5. Timeline for human coders (relative)

1. Week 0: sign-off on codebook v0.1, strata, coder names (this document); pilot 10 records each, fix codebook wording.
2. Weeks 1-3: independent coding (~163 papers each, ~4-6 min per paper).
3. Week 4: return sheets to `data/gold/human_sheets_returned/`; run agreement; adjudicate disagreements.
4. Week 5: evaluation (a); run LLM (b) once on the sample; report.
5. After screening protocol is final: re-draw on the screened frame; reuse already-coded records only if they remain in scope.

## 6. Needed from the user

- Confirm coders and the 22% overlap; confirm 400.
- Decide whether the sample waits for criteria_v2 screening (recommended before final reporting) or proceeds on the current retained set.
- Approve a paid LLM run (and model) for the hybrid classifier; none was run.
- Decide how to handle the 4,112 records without abstract (exclude, or fetch abstracts/full text).
- Decide whether AI pre-codes may be shown to coders (we recommend not, for the validation sample).
- Add Keeney 1992 to bib if cited (codebook open point).
