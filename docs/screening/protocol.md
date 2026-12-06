# Screening protocol (draft v1, 2026-12-05)

## Principle
"Included" is reported only for records that passed title/abstract (T/A) screening against an
agreed, calibrated criteria version. Records not screened are "retained, not yet screened",
never "included". Until T/A screening and full-text checks are finished the number of included
records is not reported (NA), not 11,151.

## Stages
1. **Retained after deduplication and cleaning:** 11,151 records (`prisma_counts_full.csv`
   calls these "included"; that label is wrong: 11,062 were never read, only 89 were read by hand).
2. **Manual read (pre-protocol):** 89 records tagged `read` by one coder. Reported separately;
   they are also T/A-screened by the protocol like the rest.
3. **Criteria calibration** on the 300-record sample: three human coders label include / exclude /
   unsure with criteria v2. Run `R/check_coding_agreement.R`, then `R/calibration_report.R`.
   Revise criteria (new versioned file, never overwrite) until the thresholds below are met.
4. **T/A screening** of all retained records by the calibrated LLM screener (`R/screen_llm_v2.R`),
   cost-gated. Output include / exclude / unsure.
5. **Human audit:** a random 300 sample of LLM `exclude` records (stratified by year) is checked by
   a human. If more than 5% are wrong, revise criteria and re-screen.
6. **Full text:** `unsure` records go to `data/screening/fulltext_queue.csv` and are read in full by
   two coders; decisions go to `data/screening/fulltext_decisions.csv` (id, decision = include/exclude).
7. **Included** = T/A include + full-text include. Reported only when step 6 is complete
   (`R/prisma_counts_screening.R` -> `data/prisma/prisma_counts_screening.csv`).

## Agreement target and why
- Fleiss kappa among the three humans >= 0.70 and LLM-vs-human-consensus Cohen kappa >= 0.70
  (3 categories). 0.61-0.80 is "substantial" (Landis and Koch); a common bar for screening tools,
  where remaining disagreement is mostly borderline records, not rule confusion.
- Recall of human-`include` records >= 0.95 when LLM `unsure` counts as passed to full text.
  A false exclude is permanent, so sensitivity matters more than kappa.
- `unsure` <= ~20% of records so the full-text queue stays manageable (tag validation under
  criteria v1: 17.6%).
- The simulated-coder kappa of 0.87-0.88 does not count: it measures AI-AI consistency.

## Status
Human sheets blank; v2 not yet evaluated against any human labels. Thresholds are unmet by default.
Tag validation under v1: recall of manual `read` records 40% (include) / 55% (with unsure).
