AI PRE-CODES (blind subagents, Claude). NOT HUMAN LABELS.
Never merge with data/gold/human_sheets_returned/ or report as human coding.
Use: pipeline test of R/evaluate_classifier.R, and optional pre-fill/triage after human coding is complete.
Inputs (inputs/batch_XX.csv) contained only id, year, title, abstract: no keyword hits, strata or screening data.
raw_batch_XX.json = subagent output (present / unclear lists; everything else = 0).
AI_PRECODED_long_NOT_HUMAN.csv = same in coding_template format (coder_type = llm).
Known limits: one model pass, no evidence quotes verified, abstract-only (EVIDENCE fixed to E1).
