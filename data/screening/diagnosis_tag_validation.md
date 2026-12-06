# Diagnosis: LLM screeners vs manual tags (346 records)

Source: `data/screening/human_tag_validation/` (3 blind AI agents, criteria v1), recomputed by
`R/diagnose_tag_validation.R`. The "human" side is ONE coder's earlier `read` / `bin` tags, not
labels made against `criteria.md`. This is a diagnosis, not an agreement estimate.

| Manual tag | n | AI exclude | AI unsure | AI include |
|---|---|---|---|---|
| read (keep) | 89 | 40 | 13 | 36 |
| bin (exclude) | 257 | 195 | 48 | 14 |

Recall of manual `read` records: 40.4% if only `include` counts; 55.1% if `unsure` goes to full text.
Too low for screening, where a wrong exclude is permanent.

## Where criteria v1 were ambiguous (40 read -> exclude, 14 bin -> include)
1. **Title-only / stub abstracts (12 of the 40).** Agents excluded "no abstract" records; v1 says
   unsure only when "too short or too vague", which agents read as licence to exclude. -> v2 step 1.
2. **Deterministic decision methods (MCDA, decision rules, game theory) (~6).** Manual coder kept
   them, v1 C3 excludes them. Full text often has a sensitivity analysis. -> v2 rule 1: unsure.
3. **Estimation / elicitation / Bayesian inference papers (~4)** (koala expert elicitation, Bayesian
   ideas in health-care evaluation, crowd accuracy). Decision link ambiguous. -> v2 rule 3.
4. **Surveys/SEM/behaviour in supply-chain and management (~10 read->exclude).** The manual coder
   kept them as background reading; by criteria they are correct excludes. This is a scope
   question for the team, not an AI error. User decision: case by case; a proposed rule is in
   criteria_v2.md rule 5 and is flagged for team review.
5. **AI includes of manual bin (14):** OR/engineering optimisation under uncertainty, an
   abstract-less decision-analysis title, a Bayesian tutoring system. -> v2 rules 2 and 6.

## Limit
v2 has NOT yet been re-run against these records or any human labels. All human coder sheets
are blank (see report). The simulated-coder kappa (0.87-0.88) measures AI-vs-AI consistency only.
