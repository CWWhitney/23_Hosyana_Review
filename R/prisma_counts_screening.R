# ============================================================
# PRISMA counts with honest "included" logic + full-text queue.
# Run: Rscript R/prisma_counts_screening.R
# Reads:  data/prisma/prisma_counts.csv (identification -> dedup -> removal),
#         data/screening/records_for_screening.csv,
#         data/screening/llm_screening_v2.csv (optional; absent = T/A screening not done)
# Writes: data/prisma/prisma_counts_screening.csv, data/screening/fulltext_queue.csv
# prisma_counts_full.csv is NOT changed. Its "included" rows mean "retained".
# ============================================================
suppressMessages({library(dplyr); library(readr); library(tibble)})
base <- read_csv("data/prisma/prisma_counts.csv", show_col_types = FALSE)
recs <- read_csv("data/screening/records_for_screening.csv", show_col_types = FALSE)
stopifnot(nrow(recs) == base$n[base$item == "TOTAL included"])

llm_f <- "data/screening/llm_screening_v2.csv"
fulltext_f <- "data/screening/fulltext_decisions.csv"     # optional: id, decision (include/exclude)
llm <- if (file.exists(llm_f)) read_csv(llm_f, show_col_types = FALSE) else tibble(id = integer(), decision = character(), reason = character())
ft  <- if (file.exists(fulltext_f)) read_csv(fulltext_f, show_col_types = FALSE) else tibble(id = integer(), decision = character())

d <- recs |> select(id, key, year, title, abstract, tag_read) |>
  left_join(select(llm, id, ta = decision, ta_reason = reason), by = "id") |>
  left_join(select(ft, id, ft = decision), by = "id")
n_ta_done <- sum(!is.na(d$ta))
screening_complete <- n_ta_done == nrow(d)

queue <- filter(d, ta == "unsure", is.na(ft)) |>
  transmute(id, key, year, title, abstract, ta_reason, fulltext_decision = "", fulltext_notes = "")
write_csv(queue, "data/screening/fulltext_queue.csv")

n_ft_pending <- nrow(queue)
n_incl <- if (screening_complete && n_ft_pending == 0) sum(d$ta == "include" | d$ft == "include", na.rm = TRUE) else NA

out <- bind_rows(
  base |> filter(stage != "included") |> select(stage, item, n, source),
  tribble(~stage, ~item, ~n, ~source,
    "retained", "Retained after dedup and automatic rules (NOT included; not yet screened)", nrow(d), "records_for_screening.csv",
    "retained", "  of which read by hand before protocol ('read' tag)", sum(d$tag_read), "records_for_screening.csv",
    "ta_screening", "Screened on title/abstract (calibrated LLM v2)", n_ta_done, "llm_screening_v2.csv",
    "ta_screening", "Not yet screened", nrow(d) - n_ta_done, "llm_screening_v2.csv",
    "ta_screening", "T/A: include", sum(d$ta == "include", na.rm = TRUE), "llm_screening_v2.csv",
    "ta_screening", "T/A: exclude", sum(d$ta == "exclude", na.rm = TRUE), "llm_screening_v2.csv",
    "ta_screening", "T/A: unsure, sent to full-text check", sum(d$ta == "unsure", na.rm = TRUE), "llm_screening_v2.csv",
    "fulltext", "Full-text decided: include", sum(d$ft == "include", na.rm = TRUE), "fulltext_decisions.csv",
    "fulltext", "Full-text decided: exclude", sum(d$ft == "exclude", na.rm = TRUE), "fulltext_decisions.csv",
    "fulltext", "Full-text pending (data/screening/fulltext_queue.csv)", n_ft_pending, "fulltext_queue.csv",
    "included", "INCLUDED (reported only when T/A screening and full text are both complete; NA until then)", n_incl, "this script"))
write_csv(out, "data/prisma/prisma_counts_screening.csv")
print(as.data.frame(select(out, stage, item, n)[out$stage %in% c("retained", "ta_screening", "fulltext", "included"), ]))
