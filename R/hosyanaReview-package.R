#' hosyanaReview: pipeline for the Hosyana review
#'
#' Functions for the Hosyana systematic review of decision-support methods.
#' Paths default to locations under the project root (found with
#' [here::here()]), so the functions are meant to be used from a clone of the
#' repository, not from an installed copy.
#'
#' @keywords internal
#' @import dplyr tidyr purrr stringr readr tibble ggplot2
#' @importFrom stats na.omit setNames
#' @importFrom utils capture.output combn head read.csv write.csv URLencode
"_PACKAGE"

# Column names used through tidy evaluation (dplyr, ggplot2 aes), not real globals.
utils::globalVariables(c(".", "batch", "isbn", "match_score", "priority_rank", "score", "text_chars", "code_method", "code_stage", "level", "n_missing", "n_obs", "n_observed",
  "n_reweighted", "n_text", "n_title", "pct_missing", "pct_text", "share_of_level_missing", "subgroup", "flow", "ytop", "nh", "kind", "dashed",
  ".", "A", "B", "N", "N_c", "a", "abstract", "abstract_confidence",
  "abstract_confidence_new", "abstract_final", "abstract_final_v2",
  "abstract_recovered", "abstract_source", "abstract_source_new", "abstract_source_v2",
  "ai_consensus", "at_lines", "author", "author_ok", "auto_reason", "b", "both",
  "cand_authors", "cand_doi", "cand_title", "cand_year", "cell", "classifier", "code",
  "code_id", "coder", "coder_id", "colour", "confidence", "consensus", "cr_title",
  "cr_year", "crossref_status", "decade", "decision", "dimension", "doi", "doi_clean",
  "doi_final", "doi_final_v2", "doi_original", "doi_source", "domain", "dup_of",
  "expected", "f1", "face", "family_stratum", "fn", "fp", "ft", "ft_n_chars", "g",
  "gap", "gold_no", "has_abstract", "has_fulltext_features", "hjust", "human_consensus",
  "id", "in_per_M", "input_Mtok", "item", "j", "journal", "key", "keywords", "kw",
  "lab", "label", "llm_decision", "low", "lty", "match_confidence", "match_sim",
  "method", "methods_excerpt", "n_c", "n_f", "n_families", "n_items", "na", "nb",
  "note", "only_a", "only_b", "our_author", "our_year", "out_per_M", "output_Mtok", "p",
  "parsed", "pct_agree", "precision", "priority", "publisher", "queue_reason", "reason",
  "recall", "relevance", "rk", "route", "sample_no", "share", "short", "sim", "size",
  "source_file", "sparse", "status", "stratum", "stratum_n", "ta", "ta_reason",
  "tag_bin", "tag_read", "text", "text_available_for_coding", "text_status", "title",
  "title_clean", "title_n", "tn", "triage", "type", "usd_standard", "v", "value",
  "verdict", "weight", "weighting", "x", "x0", "y", "y0", "year", "year_gap"
))
