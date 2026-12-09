# Zotero re-sync report

Live Zotero compared on 2026-12-09 (read-only copy of zotero.sqlite).

Machine-readable: `zotero_resync_report.csv` (one row per finding), `zotero_resync_matches.csv` (one row per snapshot record), `zotero_live_items.csv`.

## Counts
- Live items in the 33 export collections (excl. trash, attachments, notes): 11444
- Snapshot records: 12625 (11151 included, 1474 removed by pipeline)
- Snapshot records matched unchanged (DOI or exact title): 12,495
- Edited in Zotero (fuzzy title/author/year match, so NOT deleted): 46 (included 28)
- No match in live Zotero (truly gone, or edited beyond fuzzy recognition): 84 (included 65, already removed by pipeline 19)
  - of those: absent_from_library 67, in_other_collection_only 17 (included: absent_from_library 50, in_other_collection_only 15)
- New live items not in snapshot: 73 (book 20, bookSection 7, document 2, journalArticle 40, report 3, webpage 1; added on 2025-10-28)
- Live items flagged retracted (Zotero retraction flag or title/extra/tag text): 0

## Metadata changes among unchanged matches
- title: 47; year: 50; DOI: 0; DOI now present in Zotero: 33; first author: 217; moved collection: 1,095

Normalised-title comparison is used, so punctuation/case-only edits do not count as changes.
