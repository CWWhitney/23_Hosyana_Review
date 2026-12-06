# Instructions for coders (Cory, Prajna, Dorcas)

You are helping test whether our screening criteria are clear. Code independently: do not
discuss records or look at anyone else's sheet until all three of you have returned it.

1. Open your own file `coder_<name>.xlsx`, sheet `coding` (300 records, same for everyone).
   Sheet `criteria` has the rules (criteria v2). Read them once fully before starting.
2. For each record, judge TITLE + ABSTRACT only (no Google, no full text).
3. In column `label` type exactly one of: `include`, `exclude`, `unsure` (lower case).
   - `unsure` = send to full-text check. If you hesitate between include and exclude, use `unsure`.
   - No abstract and the title is vague: `unsure`. Title clearly not a research output: `exclude`.
4. Use `notes` for a few words whenever a record was hard. Those notes tell us which criteria to fix.
5. Aim for about 1 minute per record. Do not leave rows blank. Return the file under the same name.
6. Do not change the order of rows or edit the other columns.

Facilitator: put returned files in `data/screening/coder_sheets/`, then run
`Rscript R/check_coding_agreement.R` and `Rscript R/calibration_report.R`.
