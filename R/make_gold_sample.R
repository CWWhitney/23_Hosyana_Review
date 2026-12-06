#' Draw the stratified gold sample for Keeney-codebook coding
#'
#' @description
#' Frame (default): retained records WITH an abstract. Strata: cell = keyword
#' family (rarest-first) x relevance stratum; decade is balanced inside each
#' cell by systematic sampling after sorting on year. Weights: `N_cell /
#' n_cell`. To re-draw after screening, pass `frame_ids` (CSV with an `id`
#' column of records that PASSED the final screening). Writes `gold_sample.csv`,
#' `keyword_hits.csv` (private classifier input, never show to coders),
#' `strata_allocation.csv`, `sample_size_table.csv` and `frame_summary.txt`
#' to `out_dir`. Existing pipeline files are only read.
#'
#' @param seed Random seed.
#' @param n_target Target sample size.
#' @param frame_ids Optional path to a CSV with an `id` column restricting the
#'   frame, or `NA`.
#' @param records_file Records CSV (needs `has_abstract`, `year`, `triage`...).
#' @param rmd Rmd file the keyword families are read from.
#' @param out_dir Output directory (created if missing).
#'
#' @return Invisibly, the sampled records tibble.
#' @export
make_gold_sample <- function(seed = 20261205, n_target = 400, frame_ids = NA,
                             records_file = here::here("data", "screening", "records_for_screening.csv"),
                             rmd = here::here("index.Rmd"),
                             out_dir = here::here("data", "gold")) {
  seed <- as.integer(seed)
  n_target <- as.integer(n_target)
  floor_per_family <- 26 # minimum sampled records per keyword stratum
  rel_share <- c(A_high_med = 0.45, B_low = 0.35, C_none = 0.20) # target split inside a family stratum
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  # --- 13 keyword families, read straight from index.Rmd (single source of truth)
  kw <- load_keyword_families(rmd)

  # --- frame
  rec <- read_csv(records_file, show_col_types = FALSE)
  n_retained <- nrow(rec)
  if (!is.na(frame_ids)) rec <- semi_join(rec, read_csv(frame_ids, show_col_types = FALSE), by = "id")
  n_in_scope <- nrow(rec)
  n_no_abs <- sum(!rec$has_abstract)
  frame <- rec |>
    filter(has_abstract) |>
    mutate(
      decade = case_when(year < 2000 ~ "<=1999", year < 2010 ~ "2000s", year < 2020 ~ "2010s", TRUE ~ "2020s"),
      relevance = case_when(triage %in% c("high", "medium") ~ "A_high_med", triage == "low" ~ "B_low", TRUE ~ "C_none")
    )

  # --- keyword detection on title + abstract
  hits <- detect_families(paste(frame$title, frame$abstract), kw)
  frame <- bind_cols(frame, as_tibble(hits))
  fam_cols <- colnames(hits)
  prev <- colSums(hits) # frame prevalence per family
  frame$n_families <- rowSums(hits)
  # rarest-first stratum: the detected family with the lowest frame prevalence
  frame$family_stratum <- apply(hits, 1, function(r) if (!any(r)) "none" else names(which.min(ifelse(r, prev[fam_cols], Inf))))
  frame$cell <- paste(frame$family_stratum, frame$relevance, sep = "|")

  # --- allocation
  set.seed(seed)
  fam_N <- frame |> count(family_stratum, name = "N_f")
  floors <- pmin(fam_N$N_f, ifelse(fam_N$family_stratum == "none", 40, floor_per_family))
  extra <- n_target - sum(floors)
  alloc_f <- floors + floor(extra * (fam_N$N_f - floors) / sum(fam_N$N_f - floors))
  alloc_f <- pmin(alloc_f, fam_N$N_f)
  while (sum(alloc_f) < n_target) {
    i <- which(alloc_f < fam_N$N_f)
    i <- i[which.max((fam_N$N_f - alloc_f)[i])]
    alloc_f[i] <- alloc_f[i] + 1
  }
  fam_N$n_f <- alloc_f

  cell_N <- frame |> count(family_stratum, relevance, name = "N_c")
  cell_N <- left_join(cell_N, fam_N, by = "family_stratum") |>
    group_by(family_stratum) |>
    mutate(
      share = rel_share[relevance], share = share / sum(share[N_c > 0]),
      n_c = pmin(N_c, pmax(1, round(n_f * share)))
    ) |>
    ungroup()
  # trim / top up to hit the target within each family stratum, keeping >= 1 per cell
  cell_N <- cell_N |>
    group_by(family_stratum) |>
    group_modify(~ {
      d <- .x
      tgt <- d$n_f[1]
      while (sum(d$n_c) > tgt && any(d$n_c > 1)) {
        i <- which(d$n_c > 1)
        i <- i[which.max(d$n_c[i])]
        d$n_c[i] <- d$n_c[i] - 1
      }
      while (sum(d$n_c) < tgt && any(d$n_c < d$N_c)) {
        i <- which(d$n_c < d$N_c)
        i <- i[which.max((d$N_c - d$n_c)[i])]
        d$n_c[i] <- d$n_c[i] + 1
      }
      d
    }) |>
    ungroup() |>
    mutate(weight = N_c / n_c)

  # --- systematic draw inside each cell, sorted by year (balances decade)
  draw <- function(d, n) {
    d <- d |> arrange(year, id)
    N <- nrow(d)
    step <- N / n
    start <- stats::runif(1, 0, step)
    d[unique(pmin(N, floor(start + (0:(n - 1)) * step) + 1)), ]
  }
  samp <- frame |>
    group_by(cell) |>
    group_split() |>
    lapply(function(d) {
      n <- cell_N$n_c[cell_N$family_stratum == d$family_stratum[1] & cell_N$relevance == d$relevance[1]]
      draw(d, n)
    }) |>
    bind_rows()
  samp <- samp |> left_join(select(cell_N, family_stratum, relevance, weight, N_c, n_c), by = c("family_stratum", "relevance"))
  stopifnot(!anyDuplicated(samp$id))
  samp <- samp |>
    arrange(id) |>
    mutate(gold_no = row_number())

  write_csv(
    samp |> select(gold_no, id, key, year, decade, title, journal, abstract, family_stratum, relevance, triage, tag_bin, tag_read, cell, N_c, n_c, weight, n_families),
    file.path(out_dir, "gold_sample.csv")
  )
  write_csv(samp |> select(gold_no, id, key, all_of(fam_cols)), file.path(out_dir, "keyword_hits.csv"))
  write_csv(cell_N |> select(family_stratum, relevance, N_c, n_c, weight), file.path(out_dir, "strata_allocation.csv"))

  # --- sample-size justification: Wilson 95% half-width
  wilson_hw <- function(p, n, z = 1.96) {
    z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  }
  ss <- expand_grid(p = c(0.5, 0.7, 0.8, 0.9), n_items = c(15, 20, 30, 40, 60, 100)) |>
    mutate(ci_half_width = round(wilson_hw(p, n_items), 3))
  write_csv(ss, file.path(out_dir, "sample_size_table.csv"))

  samp_hits <- samp |>
    select(all_of(fam_cols)) |>
    summarise(across(everything(), sum)) |>
    unlist()
  cat(
    sprintf(
      paste0(
        "Gold sample frame summary (seed %d)\nRetained records: %d; in scope: %d; without abstract (excluded from frame): %d\n",
        "Frame (retained with abstract): %d\nSample size: %d (target %d)\nSum of weights: %.0f\n\n",
        "Frame prevalence of keyword hits vs hits in sample (items available for precision):\n%s\n"
      ),
      seed, n_retained, n_in_scope, n_no_abs, nrow(frame), nrow(samp), n_target, sum(samp$weight),
      paste(sprintf(
        "  %-12s frame %5d  sample %3d  half-width@p=.8 ~ %.2f", fam_cols, prev[fam_cols], samp_hits[fam_cols],
        wilson_hw(0.8, pmax(samp_hits[fam_cols], 1))
      ), collapse = "\n")
    ),
    file = file.path(out_dir, "frame_summary.txt")
  )
  cat(readLines(file.path(out_dir, "frame_summary.txt")), sep = "\n")
  print(count(samp, decade))
  print(count(samp, relevance))
  print(count(samp, family_stratum))
  invisible(samp)
}
