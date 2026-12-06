#' Evaluate classifiers against the gold sample
#'
#' @description
#' Evaluates (a) the keyword classifier: the 13 index.Rmd families (METHOD
#' M01-M13 only) and (b) the hybrid classifier: LLM labels (all codes) plus
#' keyword hits as features (METHOD codes: cross-validated logistic regression
#' on llm label + keyword hit; other codes: the LLM label itself).
#'
#' `gold = "human"` uses the returned human sheets
#' (`data/gold/human_sheets_returned/`). Two coders that disagree are dropped
#' unless `adjudication` (id, code_id, value) resolves them. `gold = "ai"` uses
#' AI pre-codes as pseudo-gold; the output is labelled PIPELINE TEST and must
#' not be reported as accuracy against human labels. `synthetic_llm = TRUE`
#' makes fake "LLM" predictions by flipping 10% of pseudo-gold labels, only to
#' exercise the hybrid code path.
#'
#' Weighted metrics use the design weights (population-level estimates for the
#' frame); CIs come from a stratified bootstrap over sampling cells. 'unclear'
#' gold labels are excluded per code; 'unclear' predictions count as 0.
#'
#' @param gold `"ai"` or `"human"`; source of the gold labels.
#' @param boot Number of bootstrap replicates.
#' @param llm_pred Path to a long CSV of LLM predictions (id, code_id, value),
#'   or `NA` for none.
#' @param out Output directory. `NULL` picks `data/gold/eval_pipeline_test_ai`
#'   or `data/gold/eval_human` according to `gold`.
#' @param synthetic_llm Use synthetic LLM predictions (pipeline test only).
#' @param seed Random seed.
#' @param gold_sample Gold sample CSV (id, cell, weight, gold_no).
#' @param codebook Codebook CSV (dimension, code_id).
#' @param keyword_hits Keyword hits CSV (id and M* columns).
#' @param adjudication Optional adjudication CSV (id, code_id, value); used
#'   only when `gold = "human"` and the file exists.
#'
#' @return Invisibly, the metrics tibble written to `metrics_by_code.csv`.
#' @family agreement
#' @export
evaluate_classifier <- function(gold = "ai", boot = 1000, llm_pred = NA, out = NULL,
                                synthetic_llm = FALSE, seed = 20261207,
                                gold_sample = here::here("data", "gold", "gold_sample.csv"),
                                codebook = here::here("data", "codebook", "keeney_codebook.csv"),
                                keyword_hits = here::here("data", "gold", "keyword_hits.csv"),
                                adjudication = here::here("data", "gold", "adjudication.csv")) {
  boot <- as.integer(boot)
  if (is.null(out)) out <- here::here("data", "gold", if (gold == "ai") "eval_pipeline_test_ai" else "eval_human")
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  set.seed(seed)
  banner <- if (gold == "ai") "PIPELINE TEST: gold = AI pre-codes (not human labels); numbers are NOT accuracy estimates" else "Gold = human consensus"

  smp <- read_csv(gold_sample, show_col_types = FALSE) |> select(id, cell, weight, gold_no)
  cb <- read_csv(codebook, show_col_types = FALSE) |> select(dimension, code_id)
  kwh <- read_csv(keyword_hits, show_col_types = FALSE)

  # ---- gold labels -> id x code matrix (1/0/NA) ----
  raw <- if (gold == "human") read_human_sheets() else ai_json_to_long()
  raw <- raw |>
    mutate(id = as.integer(id), value = tolower(trimws(value))) |>
    filter(id %in% smp$id, value %in% c("1", "0", "unclear"))
  agree <- NULL
  if (gold == "human") {
    two <- raw |>
      group_by(id, code_id) |>
      filter(n() == 2) |>
      arrange(coder_id) |>
      summarise(a = value[1], b = value[2], .groups = "drop")
    agree <- two |>
      filter(a != "unclear", b != "unclear") |>
      left_join(cb, by = "code_id") |>
      group_by(dimension, code_id) |>
      summarise(
        n_pairs = n(), pct_agree = mean(a == b),
        kappa = if (n() > 5) kappa_binary(a == "1", b == "1") else NA_real_, .groups = "drop"
      )
    agree_dim <- agree |>
      group_by(dimension) |>
      summarise(mean_kappa = mean(kappa, na.rm = TRUE), mean_pct_agree = mean(pct_agree))
    write_csv(agree, file.path(out, "inter_rater_by_code.csv"))
    write_csv(agree_dim, file.path(out, "inter_rater_by_dimension.csv"))
    adj <- if (file.exists(adjudication)) read_csv(adjudication, show_col_types = FALSE) |> mutate(value = as.character(value)) else tibble(id = integer(), code_id = character(), value = character())
    gold_long <- raw |>
      group_by(id, code_id) |>
      summarise(n = n(), v = if (n() == 1) value[1] else if (n_distinct(value) == 1) value[1] else NA_character_, .groups = "drop") |>
      left_join(adj, by = c("id", "code_id")) |>
      mutate(value = coalesce(v, value)) |>
      filter(!is.na(value))
    message("Disagreements without adjudication dropped: ", sum(is.na(coalesce(
      (raw |> group_by(id, code_id) |> summarise(v = if (n_distinct(value) == 1) value[1] else NA_character_, .groups = "drop"))$v
    ))))
  } else {
    gold_long <- raw |> select(id, code_id, value)
  }
  G <- gold_long |>
    mutate(g = case_when(value == "1" ~ 1L, value == "0" ~ 0L, TRUE ~ NA_integer_)) |>
    select(id, code_id, g) |>
    pivot_wider(names_from = code_id, values_from = g)
  G <- smp |>
    select(id) |>
    inner_join(G, by = "id")
  ids <- G$id
  codes <- intersect(cb$code_id, names(G))
  Gm <- as.matrix(G[codes])
  rownames(Gm) <- ids

  # ---- predictions ----
  KW <- as.matrix(kwh[match(ids, kwh$id), grep("^M", names(kwh), value = TRUE)]) * 1L
  rownames(KW) <- ids
  preds <- list(keyword = {
    m <- matrix(NA_integer_, length(ids), length(codes), dimnames = list(ids, codes))
    mc <- intersect(colnames(KW), codes)
    m[, mc] <- KW[, mc]
    m
  })

  llm_long <- NULL
  if (synthetic_llm) {
    llm_long <- gold_long |>
      filter(value != "unclear") |>
      mutate(p = as.integer(value), p = ifelse(stats::runif(n()) < 0.10, 1L - p, p))
    llm_long$value <- as.character(llm_long$p)
  } else if (!is.na(llm_pred)) {
    llm_long <- read_csv(llm_pred, show_col_types = FALSE, col_types = cols(.default = "c")) |>
      mutate(id = as.integer(id)) |>
      select(id, code_id, value)
  }
  if (!is.null(llm_long)) {
    L <- llm_long |>
      mutate(p = ifelse(value == "1", 1L, 0L)) |>
      select(id, code_id, p) |>
      distinct(id, code_id, .keep_all = TRUE) |>
      pivot_wider(names_from = code_id, values_from = p)
    L <- as.matrix(L[match(ids, L$id), codes])
    rownames(L) <- ids
    L[is.na(L)] <- 0L
    H <- L
    folds <- sample(rep(1:5, length.out = length(ids)))
    for (cd in intersect(colnames(KW), codes)) { # keyword hit as a feature for METHOD codes
      y <- Gm[, cd]
      ok <- !is.na(y)
      d <- data.frame(y = y, llm = L[, cd], kw = KW[, cd])
      if (sum(y[ok]) >= 10 && sum(1 - y[ok]) >= 10) {
        for (f in 1:5) {
          tr <- ok & folds != f
          te <- folds == f
          fit <- tryCatch(suppressWarnings(stats::glm(y ~ llm + kw, stats::binomial, d[tr, ])), error = function(e) NULL)
          if (!is.null(fit)) H[te, cd] <- as.integer(stats::predict(fit, d[te, ], type = "response") >= 0.5)
        }
      }
    }
    preds$hybrid_llm_kw <- H
    preds$llm_only <- L
  }

  # ---- metrics with stratified bootstrap ----
  cellv <- smp$cell[match(ids, smp$id)]
  wv <- smp$weight[match(ids, smp$id)]
  cell_idx <- split(seq_along(ids), cellv)
  counts <- function(idx, P, w) { # TP FP FN per code, weighted by w
    g <- Gm[idx, , drop = FALSE]
    p <- P[idx, , drop = FALSE]
    ww <- w[idx]
    ok <- !is.na(g) & !is.na(p)
    g[!ok] <- 0
    p[!ok] <- 0
    cbind(
      tp = colSums(ww * (g == 1 & p == 1)), fp = colSums(ww * (g == 0 & p == 1 & ok)), fn = colSums(ww * (g == 1 & p == 0 & ok)),
      npos = colSums(ww * (g == 1))
    )
  }
  prf <- function(tp, fp, fn) {
    cbind(
      precision = ifelse(tp + fp > 0, tp / (tp + fp), NA), recall = ifelse(tp + fn > 0, tp / (tp + fn), NA),
      f1 = ifelse(2 * tp + fp + fn > 0, 2 * tp / (2 * tp + fp + fn), NA)
    )
  }
  dims <- cb$dimension[match(codes, cb$code_id)]
  eval_one <- function(name) {
    P <- preds[[name]]
    evalcodes <- which(colSums(!is.na(P)) > 0)
    outl <- list()
    for (wt in c("weighted", "unweighted")) {
      w <- if (wt == "weighted") wv else rep(1, length(ids))
      point <- counts(seq_along(ids), P, w)
      boots <- replicate(boot,
        {
          idx <- unlist(lapply(cell_idx, function(i) i[sample.int(length(i), replace = TRUE)]))
          counts(idx, P, w)
        },
        simplify = "array"
      )
      stat <- function(cn) prf(cn[, "tp"], cn[, "fp"], cn[, "fn"])
      pt <- stat(point)
      bs <- lapply(1:boot, function(b) stat(boots[, , b]))
      ci <- function(metric) t(sapply(seq_len(nrow(pt)), function(i) stats::quantile(sapply(bs, function(m) m[i, metric]), c(.025, .975), na.rm = TRUE)))
      res <- tibble(classifier = name, weighting = wt, dimension = dims, code_id = codes, n_gold_pos = round(point[, "npos"], 1))
      for (m in c("precision", "recall", "f1")) {
        res[[m]] <- pt[, m]
        cc <- ci(m)
        res[[paste0(m, "_lo")]] <- cc[, 1]
        res[[paste0(m, "_hi")]] <- cc[, 2]
      }
      res <- res[evalcodes, ]
      # dimension-level micro average (pooled TP/FP/FN over evaluated codes)
      micro <- function(cn) {
        d <- tapply(seq_len(nrow(cn)), dims, identity)
        sapply(names(d), function(k) {
          i <- intersect(d[[k]], evalcodes)
          prf(sum(cn[i, "tp"]), sum(cn[i, "fp"]), sum(cn[i, "fn"]))
        })
      }
      mp <- micro(point)
      mb <- lapply(1:boot, function(b) micro(boots[, , b]))
      mres <- tibble(classifier = name, weighting = wt, dimension = colnames(mp)[!is.na(mp[1, ])], code_id = "ALL (micro)")
      keep <- mres$dimension
      for (j in 1:3) {
        m <- c("precision", "recall", "f1")[j]
        mres[[m]] <- mp[j, keep]
        q <- t(sapply(keep, function(k) stats::quantile(sapply(mb, function(x) x[j, k]), c(.025, .975), na.rm = TRUE)))
        mres[[paste0(m, "_lo")]] <- q[, 1]
        mres[[paste0(m, "_hi")]] <- q[, 2]
      }
      outl[[wt]] <- bind_rows(res, mres)
    }
    bind_rows(outl)
  }
  metrics <- bind_rows(lapply(names(preds), eval_one)) |>
    mutate(across(where(is.numeric), ~ round(.x, 3))) |>
    mutate(note = banner)
  write_csv(metrics, file.path(out, "metrics_by_code.csv"))

  # ---- confusion tables ----
  conf2 <- bind_rows(lapply(names(preds), function(n) {
    P <- preds[[n]]
    tibble(
      classifier = n, code_id = codes,
      tp = colSums(Gm == 1 & P == 1, na.rm = TRUE), fp = colSums(Gm == 0 & P == 1, na.rm = TRUE),
      fn = colSums(Gm == 1 & P == 0, na.rm = TRUE), tn = colSums(Gm == 0 & P == 0, na.rm = TRUE)
    )
  })) |> filter(tp + fp + fn + tn > 0)
  write_csv(conf2, file.path(out, "confusion_2x2_by_code.csv"))
  if ("hybrid_llm_kw" %in% names(preds) || "llm_only" %in% names(preds)) { # single-label dimension: STUDY
    P <- preds[[if ("hybrid_llm_kw" %in% names(preds)) "hybrid_llm_kw" else "llm_only"]]
    sc <- grep("^T[1-5]", codes, value = TRUE)
    tg <- sc[max.col(replace(Gm[, sc], is.na(Gm[, sc]), 0), "first")]
    tp <- sc[max.col(P[, sc], "first")]
    keepi <- rowSums(Gm[, sc], na.rm = TRUE) == 1
    write_csv(as.data.frame(table(gold = tg[keepi], predicted = tp[keepi])), file.path(out, "confusion_STUDY.csv"))
  }
  # keyword family confusion: gold METHOD code (rows) x keyword family hit (cols), unweighted counts
  mc <- intersect(colnames(KW), codes)
  fam_conf <- sapply(mc, function(k) sapply(mc, function(g) sum(Gm[, g] == 1 & KW[, k] == 1, na.rm = TRUE)))
  utils::write.csv(fam_conf, file.path(out, "confusion_keyword_vs_gold_METHOD.csv"))

  writeLines(c(banner, sprintf(
    "Records with gold labels: %d; classifiers: %s%s; bootstrap B=%d", length(ids), paste(names(preds), collapse = ", "),
    if (synthetic_llm) " (llm = SYNTHETIC 10%-flip stand-in)" else "", boot
  )), file.path(out, "README.txt"))
  cat(banner, "\n")
  print(metrics |> filter(weighting == "weighted", grepl("micro", code_id)) |> select(classifier, dimension, precision, recall, f1), n = 30)
  invisible(metrics)
}
