# ============================================================
# Where do the LLM screeners disagree with the manual tags (346 records)?
# Run: Rscript R/diagnose_tag_validation.R
# Output: data/screening/diagnosis/tag_validation_diagnosis.csv (one row per record, with flags)
#         and a printed summary. Manual tags were NOT made against criteria.md:
#         they are one coder's 'read' / 'bin' decisions, so this is a diagnosis, not a kappa.
# ============================================================
library(dplyr); library(readr); library(stringr)
base <- "data/screening/human_tag_validation"
key  <- read_csv(file.path(base, "key.csv"), show_col_types = FALSE)
rec  <- read_csv(file.path(base, "records.csv"), show_col_types = FALSE)
lab  <- bind_rows(lapply(1:3, function(k)
  read_csv(file.path(base, "agents", paste0("agent", k), "labels.csv"), show_col_types = FALSE) |>
    transmute(sample_no, agent = k, label)))
wide <- lab |> tidyr::pivot_wider(names_from = agent, values_from = label, names_prefix = "agent")
# AI consensus: majority, otherwise unsure (split vote = full-text check)
wide$ai <- apply(wide[, c("agent1", "agent2", "agent3")], 1, function(x) {
  tb <- sort(table(x), decreasing = TRUE)
  if (tb[1] >= 2) names(tb)[1] else "unsure"
})
d <- key |> left_join(rec, by = "sample_no") |> left_join(wide, by = "sample_no") |>
  mutate(abs_words = ifelse(is.na(abstract) | str_detect(abstract, "^\\[no abstract"), 0L,
                            str_count(abstract, "\\S+")),
         thin = abs_words < 30)
dir.create("data/screening/diagnosis", showWarnings = FALSE)
write_csv(d |> select(sample_no, human_decision, ai, agent1, agent2, agent3, abs_words, thin, year, title),
          "data/screening/diagnosis/tag_validation_diagnosis.csv")

cat("Human tag x AI consensus\n"); print(table(d$human_decision, d$ai))
keep <- filter(d, human_decision == "keep")
cat("\nManual 'read' (n=", nrow(keep), "): AI exclude =", sum(keep$ai == "exclude"),
    " of which thin abstract (<30 words):", sum(keep$ai == "exclude" & keep$thin), "\n")
cat("Manual 'read' with thin abstract: ", sum(keep$thin), ", AI said unsure for ",
    sum(keep$thin & keep$ai == "unsure"), ", exclude for ", sum(keep$thin & keep$ai == "exclude"), "\n")
cat("Recall of 'read' if include only:", round(mean(keep$ai == "include"), 3),
    "| if include+unsure pass to full text:", round(mean(keep$ai != "exclude"), 3), "\n")
ex <- filter(d, human_decision == "exclude")
cat("Manual 'bin' (n=", nrow(ex), "): AI include =", sum(ex$ai == "include"),
    ", unsure =", sum(ex$ai == "unsure"), "\n")
cat("Unsure share overall:", round(mean(d$ai == "unsure"), 3), "\n")
