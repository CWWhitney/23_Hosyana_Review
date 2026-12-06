# Keeney-based codebook for included papers (draft v0.1)

Purpose: code each included paper by **which decision-analysis (DA) stage its method supports, for what problem and level**, instead of one keyword-based "primary method". Machine-readable version: `data/codebook/keeney_codebook.csv` (one row per code). Coding sheet: `data/codebook/coding_template.csv` (tidy long format).

This is a draft. It does not change the pipeline, data or `data/screening/criteria.md`.

## Basis and sources

- DA as a structured cycle (structure the problem, assess uncertainty and preferences, evaluate alternatives, test sensitivity, decide and communicate): Keeney 1982, *Decision Analysis: An Overview* (`keeneyFeatureArticleDecision1982b` in `bib/01_Introduction.bib`).
- Decisions needing formal vs. informal support: Keeney 2004, *Making Better Decision Makers* (`keeneyMakingBetterDecision2004b`, `bib/01_Introduction.bib`).
- Risk communication as part of the analysis: Keeney & von Winterfeldt 1986, *Improving Risk Communication* (`keeneyImprovingRiskCommunication1986`, `archive/bib/Bib_clean.bib`).
- Value-focused thinking (S2) is Keeney 1992, *Value-Focused Thinking*. It appears in `bib/` only inside reference lists of other records and has no own entry. Add a proper entry before citing it.
- Decision levels (L1/L2) follow `01_Introduction.Rmd` (decision to act vs. decision to allocate resources to reduce uncertainty).
- The mapping of S1-S8 onto the Keeney cycle is our operationalisation, not a quotation.

## Unit, scope, process

- Unit: one included record (`id`, `key` from `data/prisma/records_enriched.csv`).
- Scope: only records that passed screening. Do not re-screen; if a record clearly fails the criteria, set `U5_MENTIONED` and write "screening?" in notes.
- Sources: title + `abstract_final`; optionally `data/fulltext/fulltext_features.csv` (`methods_excerpt`) or full text. Record this in the E code.
- Coders: human or LLM, independently; compare with the existing agreement scripts (`R/check_coding_agreement.R`) after adapting them. Disagreements go to a third reader.

## Dimensions and codes

All codes are in the CSV with definition, include rule, exclude rule, two examples and keyword mapping. Summary:

| Dimension | Codes | Label type |
|---|---|---|
| STAGE (DA cycle) | S1 framing; S2 objectives and alternatives; S3 uncertainty/probability (incl. elicitation); S4 preferences/values/trade-offs; S5 evaluation/optimisation; S6 sensitivity/robustness; S7 value of information; S8 implementation/communication | multi |
| METHOD | M01-M13 = the 13 families in `index.Rmd` (`method_categories`); M99 other | multi, no "primary" |
| DOMAIN | D01-D08, D99 | multi |
| LEVEL | L1 decision on action; L2 decision on information gathering | multi (both allowed) |
| STAKEHOLDER | P0 none; P1 experts; P2 decision-makers; P3 wider stakeholders | multi (P0 excludes others) |
| UNC_ROLE | U1 characterised; U2 propagated; U3 shapes decision rule; U4 communicated; U5 mentioned only | multi (U5 excludes others) |
| STUDY | T1 empirical; T2 illustrative; T3 theory/methods; T4 review; T5 conceptual | single |
| EVIDENCE | E0 none; E1 abstract only; E2 abstract + features; E3 full text | single |

### Mapping to existing keyword categories

- METHOD M01-M13 follow the names in `index.Rmd`. M99 covers what the 20 categories in `R/classify_methods.R` capture but the 13 families do not (ECONOMIC_EVALUATION, MODELING_SIMULATION, RISK_SAFETY, FORECASTING_PREDICTION).
- Stages S3-S7 have partial keyword support (UNCERTAINTY_ANALYSIS, STAKEHOLDER_EXPERT, MULTI_CRITERIA, OPTIMIZATION, VALUE_INFORMATION). S1, S2 and S8 have none or only weak support, so keywords cannot pre-fill them.
- Known false-positive risks: `VALUE_INFORMATION` contains "sensitivity", "precision", "validity" (statistical senses); `DECISION_ANALYSIS` contains "decision making"; `BAYESIAN_PROBABILISTIC` contains "prior", "probability". A keyword hit is never enough to code a stage.
- Keyword hits may be shown to coders as hints only, and should be hidden for validation of keyword accuracy.

## Coding sheet

`coding_template.csv` has one row per paper x code (placeholders `<id>`, `<key>`). Duplicate the 51 rows per paper.

| Column | Content |
|---|---|
| id, key | from `records_enriched.csv` |
| coder_id, coder_type | coder name; `human` or `llm` (+ model/version in notes) |
| dimension, code_id | as in the codebook |
| value | `1` present, `0` absent, `unclear` |
| confidence | 1 low, 2 medium, 3 high |
| evidence_quote | short quote (<= 30 words) supporting a `1` |
| notes | free text, incl. specified `M99`/`D99` label |

## Decision rules for coders

1. **Code what the paper does, not what it mentions.** A stage or method needs an action in the paper (built, elicited, computed, tested), not a reference to it.
2. **Multi-label.** Code every method and stage that applies. No primary method.
3. **Unclear.** Use `unclear` if the text is too short or vague to judge; use `0` only when the text gives positive grounds (or enough detail) to say the item is absent. With evidence E0 or E1 and no relevant words, prefer `unclear` for S1, S2, S4, S8 (rarely stated in abstracts).
4. **Single-label dimensions** (STUDY, EVIDENCE): exactly one `1`; if undecidable, set all to `unclear`.
5. **Mutual exclusions.** P0 excludes P1-P3. U5 excludes U1-U4. Any S-code set to `1` implies the paper has a decision context (L1 or L2 should be `1`; if neither, set both `unclear` and note).
6. **Levels.** L2 only if choosing/prioritising information or research is itself the decision. VOI (S7) normally implies L2; a paper may have both.
7. **Method vs. stage.** Method = tool used (e.g. AHP); stage = decision step it supports (e.g. S4 and S5). One method may support several stages.
8. **Domain.** Code the domain of the application case. Generic methods with a toy example: D08.
9. **Quote.** Every `1` for S, L, P and U codes needs an evidence quote or a clear note.
10. **LLM coders:** return the sheet only for the codes asked, use only the supplied text, never infer from title alone beyond E0 rules, and report `unclear` instead of guessing.

## Open points

- Whether to merge the 13 `index.Rmd` families with the 20 `classify_methods.R` categories into one list (cost-effectiveness is only in the latter).
- Whether Keeney 1992 and Keeney & Raiffa (1976/1993) should be added as bib entries.
- Pilot on the existing validation sample (`data/screening/validation_sample_coding_sheet.csv`) before full coding.
