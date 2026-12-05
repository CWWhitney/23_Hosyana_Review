# Relevance criteria v2 (DRAFT for calibration, 2026-12-05)

Supersedes nothing yet: `criteria.md` (v1, CW 2026-10-06) stays the agreed version until the
human coders have used v2 and the agreement target (protocol.md) is met.

Research question: methodological approaches and best practices for uncertainty
quantification in decision-making frameworks, to assess the value of information and
inform interventions or policies.

Judge each record on TITLE + ABSTRACT only. Three labels: include / exclude / unsure.
`unsure` means "send to full-text check", it is NOT a soft exclude and NOT a soft include.

## Step 1. Is there enough text to judge?
- Abstract present and longer than a short fragment: go to step 2.
- No abstract, or only a stub ("[no abstract]", front matter, table of contents, <= ~30 words):
  - title clearly shows a non-research item (journal issue, news, syllabus, catalogue,
    proceedings front matter, author biography): **exclude** (C1).
  - title clearly shows an off-topic field with no decision or uncertainty angle
    (e.g. "Phase Theory and the Judicial Process" is NOT clear; "Civic engagement on Facebook" is): **exclude**.
  - otherwise (title names decisions, risk, uncertainty, Bayesian, decision analysis, value of
    information, optimisation, MCDA, forecasting, or is too general to tell): **unsure**.
  Do not exclude a title-only record just because the title is vague.

## Step 2. Criteria (all four needed for include)
C1 Research output (article, chapter, book, report, thesis). Textbook front matter, journal
   issues, workshop proceedings front matter, news, syllabi = no.
C2 Decision context: a choice between options (policy, intervention, investment, management,
   allocation, design, research prioritisation). Adoption or behaviour studies in which the
   authors are not themselves modelling a decision = no.
C3 Uncertainty treated explicitly: probabilistic, Bayesian, simulation, stochastic, value of
   information, risk analysis, sensitivity analysis, scenario analysis, expert elicitation
   used as an input to a decision.
C4 A decision-support method is described, applied or evaluated (not just mentioned).
   Reviews and tutorials of such methods count (the review is about methods).

## Step 3. Rules for the cases that caused disagreement
(From the tag-validation diagnosis, see `diagnosis_tag_validation.md`.)

1. **Deterministic decision methods** (MCDA/AHP, deterministic optimisation, decision rules,
   game theory with no uncertainty): include only if uncertainty is mentioned as treated
   (sensitivity analysis, fuzzy/risk weights, stochastic parameters). Abstract is silent on
   uncertainty but the method is clearly a decision-support method: **unsure** (full text may
   show a sensitivity analysis). Pure deterministic and abstract is explicit about it: exclude.
2. **Operations research / engineering under uncertainty** (stochastic programming, simulation
   optimisation, demand uncertainty): include only if the output is a choice between
   policy/management/design options. Pure algorithm or model-building with no decision choice
   being supported: exclude. Unclear: unsure.
3. **Expert elicitation, forecasting, Bayesian inference, crowd accuracy**: include if the
   abstract says the output feeds a decision, management action, or value-of-information
   assessment. Estimation / inference / forecasting only, no decision link: exclude.
   Decision link implied but not stated: unsure.
4. **Reviews and frameworks** of quantitative decision-support methods: include if the review is
   about decision methods that treat uncertainty. Generic reviews (e.g. "AI in healthcare")
   or reviews of empirical findings: exclude.
5. **Surveys, SEM, questionnaires, case descriptions, adoption/behaviour studies**: exclude,
   even when "risk" or "decision" appears in the title.
6. **Conceptual or theoretical papers on decisions and information** (information value,
   decision theory, rational choice with imperfect information): include if a formal decision
   model with uncertainty is presented; philosophy/sociology of knowledge: exclude.
7. **Case or sample study required?** No. **Language:** not checked.
8. **Mentioned in passing** still means exclude, but a method named in the title and
   described in the abstract is not "in passing".

## Step 4. Order of preference when torn
include > unsure > exclude is the order of RISK to the review (a wrong exclude is lost for good;
a wrong include or unsure is caught at full text). If you hesitate between include and exclude,
write `unsure`. Keep `unsure` below ~20% of records: if every vague abstract is `unsure`
the full-text queue becomes unmanageable, so use step 1 and step 3 first.
