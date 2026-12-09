#' Characterise the records without usable text
#'
#' @description
#' Records without an abstract or full-text features are not excluded on
#' eligibility; their reports were **not retrieved** and they are **not assessable
#' for method classification** (PRISMA 2020, item 16b/17 "reports not retrieved").
#' This function documents what they are and how far that could bias the matrix.
#' It writes NEW files (existing files are never overwritten with other content) to `out_dir`:
#'
#' * `missing_text_subgroups.csv`: mutually exclusive reasons that sum to the total
#' * `missing_text_profile.csv`: type, decade, DOI, Crossref status and venue of the
#'   missing records against the records with text
#' * `missing_text_recovery_protocol.csv`: recovery steps, with what was attempted and
#'   what remains (steps without evidence in the repository are marked `not_attempted`)
#' * `missing_text_bias_tests.csv`: tests of the missing records against the records with text
#' * `missing_text_sensitivity_cells.csv` and `missing_text_sensitivity_summary.csv`: the
#'   method x Keeney-stage matrix under four scenarios (see below)
#'
#' Sensitivity scenarios (record-level co-occurrence, share of all records; all labels
#' are PROVISIONAL keyword labels, NOT HUMAN, and no LLM is called):
#' 1. `observed`: records with text only, share of those records
#' 2. `proportional`: the missing records are assumed to be distributed like the
#'    observed ones; cell shares are unchanged, counts are scaled to all records
#' 3. `title_only`: observed labels plus keyword labels from the title alone for the
#'    missing records (a lower bound, titles carry fewer keywords)
#' 4. `reweighted`: records with text are weighted so that their type x decade mix
#'    equals that of all records (post-stratification)
#'
#' @param analysis_csv Path to `analysis_table.csv` (v2).
#' @param api_csv,local_csv Candidate files from the abstract recovery routes.
#' @param oa_csv,ill_csv Results of [recover_oa()] and [ingest_ill_scans()] (protocol steps 3
#'   and 4); when present, the protocol counts what was attempted and recovered, and the
#'   final row shows the records still without text.
#' @param find_csv Results of the Zotero "Find Available PDFs" step (`zotero_find_fulltext_results.csv`,
#'   written by [build_resync_v3()]); adds a protocol step with the records attempted and found by type.
#'   Skipped when `NULL` or missing.
#' @param rules,rmd Keyword rules and `index.Rmd`, see [label_keyword()].
#' @param out_dir Directory for the output files; `NULL` skips writing.
#' @param min_level Levels with fewer records than this are pooled as "other" in tests.
#'
#' @return Invisibly, a list with `subgroups`, `profile`, `protocol`, `tests`,
#'   `cells` and `summary`.
#' @family prisma
#' @export
characterise_missing_text <- function(analysis_csv = here::here("data", "analysis", "v2", "analysis_table.csv"),
                                      api_csv = here::here("data", "prisma", "v2", "abstracts_api_candidates.csv"),
                                      local_csv = here::here("data", "prisma", "v2", "abstracts_local_candidates.csv"),
                                      rules = here::here("data", "codebook", "keyword_rules_provisional.csv"),
                                      rmd = here::here("index.Rmd"),
                                      out_dir = here::here("data", "prisma", "v2"),
                                      min_level = 30,
                                      oa_csv = file.path(out_dir, "oa_recovery_results.csv"),
                                      ill_csv = file.path(out_dir, "ill_recovery_results.csv"),
                                      find_csv = NULL) {
  at <- read_csv(analysis_csv, show_col_types = FALSE) |>
    mutate(
      id = as.character(id),
      missing = !text_available_for_coding,
      has_doi = !is.na(doi_final_v2) & doi_final_v2 != "",
      decade = ifelse(is.na(year), NA, paste0(floor(year / 10) * 10, "s")),
      type = ifelse(is.na(type), "unknown", type)
    )
  stopifnot(nrow(at) > 0)

  # ---- 1. mutually exclusive sub-groups (first matching rule wins)
  at$subgroup <- case_when(
    !at$missing ~ NA_character_,
    at$text_status == "lead_text_only_unreviewed" ~ "S1 Lead text only, awaiting human check of the extract",
    at$type == "book" ~ "S2 Book: no abstract in any source",
    at$type == "incollection" ~ "S3 Book chapter: no abstract in any source",
    at$type %in% c("techreport", "misc", "phdthesis", "mastersthesis", "report", "thesis") ~ "S4 Report, thesis or other grey item",
    !at$has_doi ~ "S5 Journal article or other, no DOI",
    TRUE ~ "S6 Journal article or other with DOI: sources hold no abstract"
  )
  sg <- at |>
    filter(missing) |>
    count(subgroup, name = "n") |>
    arrange(subgroup) |>
    mutate(share = n / sum(n), total_missing = sum(n), total_records = nrow(at))

  # ---- 2. profile
  by_level <- function(dimension, f) {
    at |>
      mutate(level = as.character(f)) |>
      filter(!is.na(level)) |>
      group_by(level) |>
      summarise(n_missing = sum(missing), n_text = sum(!missing), .groups = "drop") |>
      mutate(
        dimension = dimension, pct_missing = n_missing / sum(n_missing),
        pct_text = n_text / sum(n_text), share_of_level_missing = n_missing / (n_missing + n_text)
      ) |>
      select(dimension, level, n_missing, pct_missing, n_text, pct_text, share_of_level_missing)
  }
  top_j <- at |>
    filter(!is.na(journal), journal != "") |>
    count(journal, sort = TRUE) |>
    head(15)
  kw <- load_keyword_families(rmd)
  tmat <- detect_families(at$title, kw)
  at$title_method_hit <- rowSums(tmat) > 0
  profile <- bind_rows(
    by_level("type", at$type),
    by_level("decade", at$decade),
    by_level("doi_present", ifelse(at$has_doi, "DOI", "no DOI")),
    by_level("crossref_status", at$crossref_status),
    by_level("title_method_keyword", ifelse(at$title_method_hit, "title has method keyword", "title has none")),
    by_level("venue_top15", ifelse(at$journal %in% top_j$journal, at$journal, NA))
  )

  # ---- 3. recovery protocol
  miss_ids <- at$id[at$missing]
  api <- if (file.exists(api_csv)) read_csv(api_csv, show_col_types = FALSE) |> mutate(id = as.character(id)) else NULL
  loc <- if (file.exists(local_csv)) read_csv(local_csv, show_col_types = FALSE) |> mutate(id = as.character(id)) else NULL
  n_miss <- length(miss_ids)
  step <- function(step, route, attempted, found_match, status, note) {
    tibble(
      step = step, route = route, records_attempted = attempted, source_record_found = found_match,
      status = status, note = note
    )
  }
  prot <- list(step(
    "0", "Crossref DOI check and abstract", sum(at$missing & at$has_doi), sum(at$missing & at$crossref_status %in% "verified"),
    "attempted",
    "DOI verified in Crossref but no abstract field returned (publisher did not deposit one)"
  ))
  prot[[2]] <- step(
    "0", "OpenAlex by DOI and by title", n_miss, NA_integer_, "attempted",
    "run in enrich_records() for every record without an abstract; per-record outcome not stored, none returned an abstract for these"
  )
  if (!is.null(api)) {
    a <- api[api$id %in% miss_ids, ]
    for (r in sort(unique(a$route))) {
      ar <- a[a$route == r, ]
      prot[[length(prot) + 1]] <- step(
        "1", r, n_distinct(ar$id), n_distinct(ar$id[ar$verdict %in% c("accept", "review")]),
        "attempted", "match found, source holds no abstract text for these records"
      )
    }
    prot[[length(prot) + 1]] <- step(
      "1", "any API route (union)", n_distinct(a$id), n_distinct(a$id[a$verdict %in% c("accept", "review")]),
      "attempted", "records with at least one candidate; recovered records have already left the missing set"
    )
  }
  if (!is.null(loc)) {
    l <- loc[loc$id %in% miss_ids, ]
    prot[[length(prot) + 1]] <- step(
      "2", "Zotero full text (PDF) extraction", n_distinct(l$id), sum(l$note %in% NA),
      "attempted", sprintf(
        "attachment present for %d; text too short (scan or empty) %d; wrong attachment %d; lead-text extract only %d (awaiting human check); no attachment for %d",
        n_distinct(l$id), sum(l$note %in% "text_too_short"), sum(l$note %in% "title_not_in_text_wrong_attachment"),
        sum(l$note %in% NA), n_miss - n_distinct(l$id)
      )
    )
  }
  if (!is.null(find_csv) && file.exists(find_csv)) {
    fz <- read_csv(find_csv, show_col_types = FALSE) |> mutate(id = as.character(id))
    rec_out <- c("recovered_abstract", "recovered_fulltext_features")
    got_z <- fz[fz$outcome %in% c(rec_out, "lead_text_only"), ]
    by_type <- paste(names(table(got_z$type)), as.integer(table(got_z$type)), collapse = ", ")
    prot[[length(prot) + 1]] <- step(
      "2b", "Zotero Find Full Text (Find Available PDFs)", nrow(fz), nrow(got_z), "attempted",
      sprintf(
        "attempted on the records without text that were in the Find Full Text collection; new PDF found for %d (by type: %s); usable abstract %d, usable full-text features %d, lead text only %d; PDF unusable (too short or wrong attachment) %d; no PDF found %d",
        nrow(got_z), by_type, sum(fz$outcome == "recovered_abstract"), sum(fz$outcome == "recovered_fulltext_features"),
        sum(fz$outcome == "lead_text_only"), sum(grepl("^pdf_unusable", fz$outcome)), sum(fz$outcome == "no_new_pdf")
      )
    )
  }
  rd <- function(f) if (length(f) == 1 && file.exists(f)) read_csv(f, show_col_types = FALSE, col_types = cols(.default = "c")) else NULL
  oa <- rd(oa_csv)
  il <- rd(ill_csv)
  ill_req <- rd(file.path(dirname(ill_csv), "ill_tracking.csv"))
  got <- function(x) if (is.null(x)) character() else x$id[x$status %in% c("recovered_abstract", "recovered_lead_text") & x$id %in% miss_ids]
  oa_got <- got(oa)
  ill_got <- got(il)
  n_doi <- sum(at$missing & at$has_doi)
  n_bk <- sum(at$missing & at$type %in% c("book", "incollection"))
  s3 <- if (is.null(oa)) {
    step("3", "CORE / Unpaywall open-access full text", n_doi, NA_integer_, "not_attempted", "eligible: records with a DOI")
  } else {
    n_oa <- n_distinct(oa$id[oa$id %in% miss_ids & oa$status != "skipped_no_credentials"])
    step(
      "3", "CORE / Unpaywall open-access full text", n_oa, length(oa_got),
      if (n_oa >= length(miss_ids)) "attempted" else "partial",
      sprintf(
        "%d of %d missing records asked (%d with a DOI eligible); %d recovered (abstract %d, open-access PDF lead text %d, the latter awaiting human check)",
        n_oa, n_miss, n_doi, length(oa_got), sum(oa$status[oa$id %in% oa_got] == "recovered_abstract"), sum(oa$status[oa$id %in% oa_got] == "recovered_lead_text")
      )
    )
  }
  n_req <- if (is.null(ill_req)) 0L else sum(!is.na(ill_req$requested_date))
  s4 <- if (n_req == 0 && is.null(il)) {
    step("4", "Library / interlibrary loan for books and chapters", n_bk, NA_integer_, "not_attempted", "books and chapters have no abstracts in the databases")
  } else {
    step(
      "4", "Library / interlibrary loan for books and chapters", n_req, length(ill_got),
      if (n_req >= n_bk) "attempted" else "partial",
      sprintf("%d of %d books/chapters requested; %d received with usable lead text (awaiting human check)", n_req, n_bk, length(ill_got))
    )
  }
  prot <- c(prot, list(s3, s4, step(
    "5", "Human title-and-metadata screening of a sample", NA_integer_, NA_integer_, "not_attempted",
    "fallback; needs a decision"
  )))
  n_rec <- length(unique(c(oa_got, ill_got)))
  protocol <- bind_rows(prot, step(
    "end", "Remaining without text after all attempted steps", n_miss - n_rec, NA_integer_, "result",
    if (n_rec == 0) "reports not retrieved" else sprintf("reports not retrieved; %d of %d retrieved by OA recovery / ILL", n_rec, n_miss)
  ))

  # ---- 4. bias tests
  pool <- function(x) {
    tb <- table(x)
    ifelse(x %in% names(tb)[tb >= min_level], x, "other")
  }
  chi <- function(variable, x) {
    ok <- !is.na(x)
    tab <- table(pool(x[ok]), at$missing[ok])
    if (nrow(tab) < 2 || ncol(tab) < 2) {
      return(tibble(variable = variable, test = "chi-square", statistic = NA_real_, df = NA_real_, p = NA_real_, effect = NA_real_, effect_name = "Cramer V"))
    }
    t <- suppressWarnings(stats::chisq.test(tab))
    tibble(
      variable = variable, test = "chi-square", statistic = unname(t$statistic), df = unname(t$parameter), p = t$p.value,
      effect = sqrt(unname(t$statistic) / (sum(tab) * (min(dim(tab)) - 1))), effect_name = "Cramer V"
    )
  }
  wil <- stats::wilcox.test(year ~ missing, data = at[!is.na(at$year), ], exact = FALSE)
  yr <- tibble(
    variable = "year", test = "Wilcoxon rank sum", statistic = unname(wil$statistic), df = NA_real_, p = wil$p.value,
    effect = stats::median(at$year[at$missing], na.rm = TRUE) - stats::median(at$year[!at$missing], na.rm = TRUE),
    effect_name = "median year difference (missing minus text)"
  )
  # method keyword strata on titles only, so both groups are read the same way
  fam <- lapply(colnames(tmat), function(f) {
    tab <- table(factor(tmat[, f], c(FALSE, TRUE)), at$missing)
    p <- if (min(dim(tab)) < 2 || any(rowSums(tab) == 0)) NA_real_ else stats::fisher.test(tab)$p.value
    tibble(
      variable = paste0("title keyword ", f), test = "Fisher exact", statistic = NA_real_, df = NA_real_, p = p,
      effect = (tab[2, 2] / sum(tab[, 2])) - (tab[2, 1] / sum(tab[, 1])), effect_name = "share with title hit, missing minus text"
    )
  })
  tests <- bind_rows(
    chi("type", at$type), chi("decade", at$decade), chi("doi_present", ifelse(at$has_doi, "DOI", "no DOI")),
    chi("crossref_status", at$crossref_status), yr, fam
  )
  tests$p_holm <- stats::p.adjust(tests$p, "holm")
  tests$biased_at_0.05 <- !is.na(tests$p_holm) & tests$p_holm < 0.05

  # ---- 5. sensitivity of the method x stage matrix
  lab <- function(d) {
    l <- label_keyword(d, rules, rmd)
    list(
      m = l |> filter(dimension == "METHOD") |> distinct(id, code = code_id),
      s = l |> filter(dimension == "STAGE") |> distinct(id, code = code_id)
    )
  }
  cooc <- function(l, w = NULL) {
    x <- inner_join(l$m, l$s, by = "id", suffix = c("_method", "_stage"), relationship = "many-to-many")
    if (is.null(w)) x$w <- 1 else x$w <- w[match(x$id, names(w))]
    x |>
      group_by(method = code_method, stage = code_stage) |>
      summarise(n = sum(w), .groups = "drop")
  }
  txt <- at[!at$missing, ]
  mis <- at[at$missing, ]
  mis_t <- mis |> mutate(abstract = NA_character_, ft_methods_excerpt = NA_character_, text_available_for_coding = TRUE)
  l_obs <- lab(txt)
  l_ttl <- lab(mis_t)
  strata_all <- paste(at$type, at$decade)
  strata_txt <- paste(txt$type, txt$decade)
  wt <- table(strata_all)[strata_txt] / table(strata_txt)[strata_txt]
  w <- stats::setNames(as.numeric(wt), txt$id)
  n_all <- nrow(at)
  n_txt <- nrow(txt)
  c_obs <- cooc(l_obs)
  c_ttl <- cooc(list(m = l_ttl$m, s = l_ttl$s))
  c_w <- cooc(l_obs, w)
  cells <- full_join(c_obs, c_ttl, by = c("method", "stage"), suffix = c("_obs", "_title")) |>
    full_join(rename(c_w, n_reweighted = n), by = c("method", "stage")) |>
    mutate(across(starts_with("n"), \(x) coalesce(x, 0))) |>
    transmute(
      method, stage,
      n_observed = n_obs,
      share_observed = n_obs / n_txt,
      n_proportional = n_obs * n_all / n_txt,
      share_proportional = n_obs / n_txt,
      n_title_only_missing = n_title,
      n_observed_plus_title = n_obs + n_title,
      share_observed_plus_title = (n_obs + n_title) / n_all,
      n_reweighted,
      share_reweighted = n_reweighted / n_all
    ) |>
    arrange(desc(n_observed))
  top_overlap <- function(x, k = 20) {
    a <- order(-cells$share_observed)[seq_len(min(k, nrow(cells)))]
    b <- order(-x)[seq_len(min(k, nrow(cells)))]
    length(intersect(a, b))
  }
  cmp <- function(scen, x) {
    tibble(
      scenario = scen,
      spearman_vs_observed = suppressWarnings(stats::cor(cells$share_observed, x, method = "spearman")),
      max_abs_share_diff_pp = 100 * max(abs(cells$share_observed - x)),
      top20_cells_shared_with_observed = top_overlap(x)
    )
  }
  summ <- bind_rows(
    cmp("observed", cells$share_observed),
    cmp("proportional", cells$share_proportional),
    cmp("title_only", cells$share_observed_plus_title),
    cmp("reweighted", cells$share_reweighted)
  ) |>
    mutate(n_records_in_denominator = c(n_txt, n_all, n_all, n_all), n_cells = nrow(cells))

  out <- list(subgroups = sg, profile = profile, protocol = protocol, tests = tests, cells = cells, summary = summ)
  if (!is.null(out_dir)) {
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
    write_csv(sg, file.path(out_dir, "missing_text_subgroups.csv"))
    write_csv(profile, file.path(out_dir, "missing_text_profile.csv"))
    write_csv(protocol, file.path(out_dir, "missing_text_recovery_protocol.csv"))
    write_csv(tests, file.path(out_dir, "missing_text_bias_tests.csv"))
    write_csv(cells, file.path(out_dir, "missing_text_sensitivity_cells.csv"))
    write_csv(summ, file.path(out_dir, "missing_text_sensitivity_summary.csv"))
  }
  invisible(out)
}
