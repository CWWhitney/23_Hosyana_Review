# Recovering text for the records without an abstract

2,135 records have no usable text (final Zotero collection, v3) (`docs/missing_text_justification.md`). Two free routes remain:
**A. open-access recovery** (Unpaywall + CORE, records with a DOI or a title) and **B. interlibrary loan** (books and chapters).
No paid API and no LLM is used. Nothing is overwritten: caches and result tables are only appended to.

## A. Open-access recovery (Unpaywall and CORE)

1. **Unpaywall** needs no key, only a contact e-mail. **CORE** needs a free API key: register at <https://core.ac.uk/services/api>, request a key, and copy it from the confirmation e-mail.
2. Put both in `~/.Renviron` (open it with `usethis::edit_r_environ()`), then restart R:
   ```
   UNPAYWALL_EMAIL=you@example.org
   CORE_API_KEY=your-core-key
   ```
   `UNPAYWALL_EMAIL` is the only source of the e-mail (no fallback). Without it Unpaywall is skipped; without `CORE_API_KEY` CORE is skipped.
3. Dry run (no requests, nothing written) shows what would be asked:
   ```r
   devtools::load_all()
   recover_oa(dry_run = TRUE)
   ```
4. **Pilot** (25 records; DOI records first):
   ```r
   recover_oa(n_max = 25)
   ```
5. **Full run** (about 2,200 records, roughly 1 request per second per service; stop and restart at any time, finished records are skipped):
   ```r
   recover_oa()
   ```
   Output: `data/prisma/v2/oa_recovery_results.csv` (one row per record: source, OA status, license, URL, retrieval date, text kind, text, status) and one JSON per record in `data/fulltext/v2/oa_recovery/`.
6. Statuses: `recovered_abstract` (CORE abstract, title/DOI matched), `recovered_lead_text` (first pages of a legally open PDF; needs the same human check as other lead-text extracts), `oa_found_no_text` (open access, but the PDF could not be fetched automatically, e.g. the host refuses scripts: open the `url` in the browser and attach the PDF to the Zotero item; it is then picked up with the Zotero text route), `not_found`.
7. `oa_recovered_abstracts()` returns the accepted abstracts in the format of `abstracts_recovered.csv`. Adding them to the analysis table is a separate, reviewed step.

## B. Interlibrary loan (books and chapters)

1. `build_ill_list()` writes `data/prisma/v2/ill_request_list.csv`, `ill_request_list.xlsx` (sheets `requests` and `tracking`) and `ill_tracking.csv`. Records are ranked (method keywords in the title first, then year 2000 onward, then recent first) and split into batches of 50. Re-running keeps rank, batch and every date you entered in the Excel `tracking` sheet.
2. Take one batch (the `batch` column) to your library's ILL service (online form or list upload). Use title, authors, year, publisher, ISBN/DOI from the `requests` sheet. For chapters request the chapter (or the first pages incl. abstract/introduction), not the whole book: a few scanned pages are enough.
3. Fill in `requested_date`, `received_date` and `scanned_date` in the `tracking` sheet as you go.
4. Save each scan as PDF named `<zotero key>.pdf` (or `<id>_scan.pdf`) in one folder, or attach it to the Zotero item. Then:
   ```r
   ingest_ill_scans("path/to/scans")                    # keys from the file names
   ingest_ill_scans("path/to/scans", files = c(zoteroKey = "path/to/attachment.pdf"))
   ```
   This extracts the lead text, checks the title, appends to `data/prisma/v2/ill_recovery_results.csv` and fills `scanned_date`/`extracted_date`. Scans without a text layer get `no_text_layer_needs_ocr`: run OCR, then ingest again.

## After recovery: update the PRISMA counts and the Sankey

1. Re-run the recovery protocol and its counts:
   ```r
   characterise_missing_text()
   ```
   Steps 3 and 4 of `missing_text_recovery_protocol.csv` now show records asked and recovered (`attempted` / `partial`), and the last row gives the records still without text.
2. Add the accepted text to the corpus (abstracts from `oa_recovered_abstracts()`; lead texts only after the human check), then rebuild the tables and figure: `Rscript inst/scripts/build_resync_v2.R` and `build_prisma_sankey()`. The Sankey reads the counts from `data/`, so "Reports not retrieved" shrinks and the retrieved box grows by the records recovered by **OA recovery / ILL**; state both numbers in the text of the PRISMA description (items 16b/17).
