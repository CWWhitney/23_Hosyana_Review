# Moving the 14 moved-out records back into their export collections (manual)

Status: **manual, not done.** No safe write route exists on this machine: the Zotero local API is not running (port 23119 refused) and no Zotero web API key is configured. `zotero.sqlite` must never be written to directly (corruption risk).

List: `data/prisma/v2/zotero_move_back_14.csv` (14 records, 19 matching Zotero items because some are duplicated; columns: zotero_item_key, citation_key, title, doi, original_export_collection, zotero_library_id, current_collections).

All 19 items sit in Zotero library id 2 (not in the export collections' library) and in no collection. So "Add to Collection" is not enough:

1. In Zotero, open library 2 (a group library) and search each `zotero_item_key` (or title/DOI) from the CSV.
2. Select the items for one `original_export_collection`, right-click, and copy them into your own library (drag them onto the target collection in My Library, or use "Add to Collection" once the item exists in My Library).
3. Check that each item is now in its original export collection (`papers_2011_12`, `papers_2013_14`, `papers_2015`, `papers_2001_2002`, `papers_2009`, `papers_2010`, `papers_2016`, `reports`) and delete any duplicate copy.
4. Re-export the collections to `bib/bib_raw/` and re-run `Rscript inst/scripts/build_resync_v2.R`. The "moved out" flag then clears for these records.

Decision: until this is done the 14 stay **included and flagged** in the pipeline (11,093 included).
