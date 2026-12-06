# AI-filled coder sheets (NOT human coding)

All files here were produced by **independent blind AI subagents** (one per sheet), judging title + abstract against `data/screening/criteria.md` only. They had no access to other coders' labels, `validation_sample_key.csv`, manual tags, or the simulated coders.

**These labels must NOT be reported as human inter-rater reliability.** They stand in for the blank human sheets so the pipeline (`R/check_coding_agreement.R`) can be exercised. The originals in `coder_sheets/`, `spot_check/` and `validation_sample_coding_sheet.csv` are untouched and still need the humans.

| File | Content |
|---|---|
| `coder_sheets/coder_{Cory,Dorcas,Prajna}_AI.xlsx` | sheet `coding` (same columns as original + `ai_generated`), `criteria`, `AI_NOTE`. Read by `check_coding_agreement.R` if copied/pointed to (names parse as e.g. `Cory_AI`) |
| `spot_check/spot_check_{Cory,Dorcas,Prajna}_AI.xlsx` | sheet `check` (C1–C4 y/n/?, result) + `AI_NOTE`. Abstracts taken from `spot_check_records.bib` |
| `validation_sample_coding_sheet_AI.csv` | `coder1`, `coder2` = two further independent AI coders |
| `raw/*.json` | raw subagent outputs |
| `agreement_AI.csv`, `build_ai_filled.py` | agreement table and the script that assembled files + computed it |

Do not drop these `*_AI.xlsx` files into `data/screening/coder_sheets/` next to human files.

## Label counts (300 records)
| coder | include | exclude | unsure |
|---|---|---|---|
| Cory_AI | 60 | 200 | 40 |
| Dorcas_AI | 56 | 212 | 32 |
| Prajna_AI | 56 | 198 | 46 |
| coder1_AI | 59 | 192 | 49 |
| coder2_AI | 54 | 150 | 96 |

## Agreement (3-level include/exclude/unsure, Cohen's kappa)
- AI vs AI, 3 sheet coders: Cory–Dorcas 0.94 / κ 0.87; Cory–Prajna 0.93 / 0.85; Dorcas–Prajna 0.91 / 0.81. With coder1: κ 0.80–0.88; coder2 is the outlier (κ 0.60–0.68, 96 'unsure').
- AI vs simulated coders (earlier AI agents, same 300): agreement 0.84–0.90, κ 0.70–0.81 (vs sim consensus κ 0.73–0.79).
- Spot check (54), AI vs AI: κ 0.70–0.84.
- Manual tags: the tag sample (346 records) shares only 4 ids with the 300, so no meaningful comparison there. On the 54 spot-check records (selected because tags and the original AI screen disagree) the new AI agrees with the tag in 1/54 and with the original AI screen in 69–83%; i.e. the AI coders side with the earlier AI screen, not with Cory's tags.

## Caveats
Coders were fast, read mainly the first ~400–500 characters of abstracts, and notes for exclude/unsure are mostly generic. Agreement among AI coders partly reflects shared model bias; it tests criteria clarity, not truth.
