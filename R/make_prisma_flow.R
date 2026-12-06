#' PRISMA-style process flow for the whole review (chevron layout)
#'
#' @description
#' Draws the process flow for the whole review and writes `prisma_flow.png` and
#' `prisma_flow.pdf`. Every number is read from the data files; nothing is typed by
#' hand. A number that cannot be read (or does not exist yet) is drawn as "pending".
#' AI labels are always tagged as AI and never counted as human review.
#'
#' Zotero re-sync: [resync_zotero()], [check_retractions()] and [build_records_v2()]
#' write `zotero_resync_counts.csv`, which feeds the re-sync note in the figure. The
#' counts in the flow are still the snapshot until the pipeline is re-run on
#' `records_master_v2.csv` (then set env `PRISMA_RESYNC_PENDING=false`).
#' The snapshot date is the date of the newest commit touching `bib/bib_raw`;
#' override with env `ZOTERO_SNAPSHOT_DATE=YYYY-MM-DD`.
#'
#' @param version `"v2"` (default, env `PRISMA_VERSION`): counts re-run on the re-synced
#'   Zotero data from `data/prisma/v2`, `data/analysis/v2` and `gold_sample_v2.csv`
#'   (see [build_resync_v2()]); `"v1"`: the original snapshot files.
#' @param prisma_dir Directory with `prisma_counts_full.csv`,
#'   `abstract_recovery_report.md` and `zotero_resync_counts.csv`.
#' @param analysis_dir Directory with `analysis_table.csv` and `matrix_gaps.csv`.
#' @param gold_dir Directory with the gold sample, AI pre-codes, coder assignment and
#'   gold labels.
#' @param gold_file File name of the gold sample inside `gold_dir`.
#' @param bib_dir Directory with the raw `.bib` exports; only used to look up the
#'   snapshot date from the git history.
#' @param out_dir Directory for `prisma_flow.png` and `prisma_flow.pdf`.
#' @param resync_pending Logical: are the flow counts still the snapshot, not yet
#'   updated for the Zotero re-sync? Defaults to `TRUE` unless env
#'   `PRISMA_RESYNC_PENDING` is `"false"`.
#' @param snapshot_date Snapshot date as text. Defaults to env
#'   `ZOTERO_SNAPSHOT_DATE`; if empty, the date of the newest git commit touching
#'   `bib_dir`, or `"unknown date"`.
#'
#' @return Invisibly, the figure as a ggplot object.
#' @family prisma
#' @export
make_prisma_flow <- function(version = Sys.getenv("PRISMA_VERSION", "v2"),
                             prisma_dir = here::here("data", "prisma", if (version == "v2") "v2"),
                             analysis_dir = here::here("data", "analysis", if (version == "v2") "v2"),
                             gold_dir = here::here("data", "gold"),
                             gold_file = if (version == "v2") "gold_sample_v2.csv" else "gold_sample.csv",
                             bib_dir = here::here("bib", "bib_raw"),
                             out_dir = here::here("figures"),
                             resync_pending = if (version == "v2") FALSE else !identical(tolower(Sys.getenv("PRISMA_RESYNC_PENDING", "true")), "false"),
                             snapshot_date = Sys.getenv("ZOTERO_SNAPSHOT_DATE", "")) {
  # ---------------- data readers (NA when missing) ----------------
  rd <- function(path) if (file.exists(path)) utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE) else NULL
  num <- function(x) if (length(x) == 0) NA_real_ else suppressWarnings(as.numeric(x[1]))
  cnt <- function(df, start) { # n of the row whose item starts with `start`
    if (is.null(df)) {
      return(NA_real_)
    }
    num(df$n[startsWith(df$item, start)])
  }
  nrow_or_na <- function(path) {
    d <- rd(path)
    if (is.null(d)) NA_real_ else nrow(d)
  }
  add <- function(...) {
    v <- c(...)
    if (anyNA(v)) NA_real_ else sum(v)
  }
  minus <- function(a, b) if (is.na(a) || is.na(b)) NA_real_ else a - b

  gold_ids <- rd(file.path(gold_dir, gold_file))$id
  pc <- rd(file.path(prisma_dir, "prisma_counts_full.csv"))
  at <- rd(file.path(analysis_dir, "analysis_table.csv"))
  gap <- rd(file.path(analysis_dir, "matrix_gaps.csv"))

  # abstract recovery numbers come from the markdown report written by recover_abstracts_merge()
  report_f <- file.path(prisma_dir, "abstract_recovery_report.md")
  rep_txt <- if (file.exists(report_f)) readLines(report_f) else character()
  rep_n <- function(pattern) {
    l <- grep(pattern, rep_txt, value = TRUE)[1]
    if (is.na(l)) {
      return(NA_real_)
    }
    v <- sub(".*: ", "", l)
    num(gsub(",", "", regmatches(v, regexpr("[0-9,]+", v))))
  }

  D <- list(
    gs = cnt(pc, "Google Scholar"),
    wos = cnt(pc, "Web of Science"),
    cabi = cnt(pc, "CABI"),
    lib = cnt(pc, "Records in Zotero"),
    d_key = cnt(pc, "Removed: same citekey"),
    d_doi = cnt(pc, "Removed: same DOI"),
    d_title = cnt(pc, "Removed: same title"),
    d_hand = cnt(pc, "Removed: same work"),
    bin = cnt(pc, "Removed: manual"),
    rule = add(
      cnt(pc, "Removed: auto rule, invalid"), cnt(pc, "Removed: auto rule, non-sci"),
      cnt(pc, "Removed: auto rule, preprint"), cnt(pc, "Removed: auto rule, irrelevant")
    ),
    read = cnt(pc, "Included (manual"),
    unrev = cnt(pc, "Included (not manually"),
    inc = cnt(pc, "TOTAL included"),
    snap_inc = cnt(pc, "Included, snapshot total"),
    rs_removed = cnt(pc, "Zotero re-sync: removed"),
    rs_retr = cnt(pc, "Zotero re-sync: retracted"),
    rs_moved = cnt(pc, "Zotero re-sync: moved"),
    rs_new = cnt(pc, "Zotero re-sync: new items, not"),
    rs_new_abs = cnt(pc, "Zotero re-sync: new items with"),
    rs_new_miss = cnt(pc, "Zotero re-sync: new items without"),
    doi = cnt(pc, "DOI: total"),
    ab_orig = cnt(pc, "Abstract: already"),
    ab_tot = cnt(pc, "Abstract: total"),
    ab_miss = cnt(pc, "Abstract: still missing"),
    cr_ok = cnt(pc, "Verified (DOI"),
    rec_ok = rep_n("^- Recovered"),
    rec_q = rep_n("^- In human review queue"),
    rec_miss = rep_n("^- Missing after"),
    with_text = rep_n("^- Records with any text"),
    gold = nrow_or_na(file.path(gold_dir, gold_file)),
    ai_gold = if (file.exists(file.path(gold_dir, "ai_precoded", "AI_PRECODED_long_NOT_HUMAN.csv"))) {
      length(intersect(rd(file.path(gold_dir, "ai_precoded", "AI_PRECODED_long_NOT_HUMAN.csv"))$id, gold_ids))
    } else {
      NA_real_
    },
    coders = {
      a <- rd(file.path(gold_dir, "coder_assignment.csv"))
      if (is.null(a)) NA_real_ else length(unique(a$coder[a$id %in% gold_ids]))
    },
    dbl = {
      a <- rd(file.path(gold_dir, "coder_assignment.csv"))
      if (is.null(a)) NA_real_ else sum(as.logical(a$double_coded[a$id %in% gold_ids]))
    },
    # human-returned gold labels only exist once gold_labels.csv (adjudicated) exists
    gold_h = {
      g <- file.path(gold_dir, "gold_labels.csv")
      if (file.exists(g)) length(unique(rd(g)$id)) else NA_real_
    },
    n_class = if (is.null(gap)) NA_real_ else num(gap$n_classified),
    no_text = if (is.null(at)) NA_real_ else sum(!as.logical(at$text_available_for_coding))
  )
  D$dedup <- add(D$d_key, D$d_doi, D$d_title, D$d_hand)
  D$uniq <- minus(D$lib, D$dedup)
  D$scr_rm <- add(D$bin, D$rule)
  D$ident <- add(D$gs, D$wos, D$cabi)
  D$text_ok <- if (is.null(at)) NA_real_ else sum(as.logical(at$text_available_for_coding))
  D$unclass <- minus(D$text_ok, D$n_class)

  stage_n <- function(code) if (is.null(gap)) NA_real_ else num(unique(gap$nb[gap$pair == "method x stage" & gap$b == code]))
  meth_n <- function(code) if (is.null(gap)) NA_real_ else num(unique(gap$na[gap$pair == "method x stage" & gap$a == code]))
  stages <- c(
    S1_FRAMING = "S1 Framing", S2_OBJ_ALT = "S2 Objectives", S3_UNCERTAINTY = "S3 Uncertainty",
    S4_PREFERENCES = "S4 Preferences", S5_EVALUATION = "S5 Evaluation", S6_SENSITIVITY = "S6 Sensitivity",
    S7_VOI = "S7 Value of info.", S8_IMPLEMENTATION = "S8 Implementation"
  )

  if (snapshot_date == "") {
    snapshot_date <- tryCatch(system2("git", c("log", "-1", "--format=%ad", "--date=short", "--", bib_dir),
      stdout = TRUE, stderr = FALSE
    ), error = function(e) "")
    if (length(snapshot_date) == 0 || snapshot_date == "") snapshot_date <- "unknown date"
  }

  # ---------------- formatting ----------------
  fm <- function(x) ifelse(is.na(x), "pending", format(x, big.mark = ",", trim = TRUE))
  pct <- function(a, b) ifelse(is.na(a) | is.na(b) | b == 0, "", sprintf(" (%.0f%%)", 100 * a / b))

  # ---------------- drawing helpers ----------------
  FONT <- "serif"
  grey_lo <- "#F6F6F6"
  grey_hi <- "#A3A3A3"
  col <- c(src = "#D9B3B0", step = "#EBAA4B", cls = "#C9D79A", pend = "#FFFFFF")
  ramp <- grDevices::colorRamp(c(grey_lo, grey_hi))

  # Arrow built from thin slices so it can carry a light -> dark gradient along its length.
  # (x, y) = tail centre; len = length; w = body width; hl / hw = head length / width.
  arrow_polys <- function(id, x, y, len, w, hl, hw, dir = "right") {
    ub <- seq(0, len - hl, length.out = 25)
    uh <- seq(len - hl, len, length.out = 25)
    u0 <- c(ub[-25], uh[-25])
    u1 <- c(ub[-1], uh[-1])
    h0 <- c(rep(w / 2, 24), hw / 2 * (len - uh[-25]) / hl)
    h1 <- c(rep(w / 2, 24), hw / 2 * (len - uh[-1]) / hl)
    h0[25] <- hw / 2
    g <- (u0 + u1) / 2 / len
    do.call(rbind, lapply(seq_along(u0), function(k) {
      uu <- c(u0[k], u1[k], u1[k], u0[k])
      vv <- c(-h0[k], -h1[k], h1[k], h0[k])
      data.frame(
        id = paste(id, k), fill = grDevices::rgb(ramp(g[k]) / 255),
        x = switch(dir,
          right = x + uu,
          left = x - uu,
          up = x + vv,
          down = x + vv
        ),
        y = switch(dir,
          right = y + vv,
          left = y + vv,
          up = y + uu,
          down = y - uu
        )
      )
    }))
  }

  polys <- list()
  texts <- list()
  ells <- list()
  A <- function(...) polys[[length(polys) + 1]] <<- arrow_polys(paste0("a", length(polys)), ...)
  T <- function(x, y, label, size = 3, face = "plain", colour = "black", hjust = 0.5) {
    texts[[length(texts) + 1]] <<- data.frame(
      x = x, y = y, label = label, size = size, face = face,
      colour = colour, hjust = hjust
    )
  }
  E <- function(x, y, a, b, kind, label, size = 2.7) {
    ells[[length(ells) + 1]] <<- data.frame(
      x0 = x, y0 = y, a = a, b = b, fill = col[[kind]],
      lty = if (kind == "pend") "dashed" else "solid"
    )
    T(x, y, label, size)
  }
  ttl <- function(x, y, title, n = NULL, sub = NULL, size = 4.4) { # stage title + count
    T(x, y, title, size, "bold")
    if (!is.null(n)) T(x, y - 8.5, n, size - 0.4, "italic")
    if (!is.null(sub)) T(x, y - 14.5, sub, 2.5)
  }

  # ---------------- layout: canvas x 0-220, y -32-215; row 1 flows right, row 2 flows left ----------------
  R1 <- 130
  R2 <- 36
  L <- 80
  HL <- 26
  W <- 52
  HW <- 82

  # --- Row 1 -------------------------------------------------------------
  # 1 Identification
  A(0, R1, L, W, HL, HW, "right")
  ttl(63, R1 + 6, "Database\nsearch", paste0(fm(D$ident), "\nreported"), size = 4.2)
  E(14, R1 + 13, 13, 6.5, "src", paste0("Google Scholar\n", fm(D$gs)))
  E(40, R1 + 13, 12.5, 6.5, "src", paste0("Web of Science\n", fm(D$wos)))
  E(14, R1 - 1, 13, 6.5, "src", paste0("Scopus\n", fm(NA)))
  E(40, R1 - 1, 12.5, 6.5, "src", paste0("CABI\n", fm(D$cabi)))
  T(27, R1 - 15, "counts as reported at search time", 2.3, "italic")
  # 2 Zotero export + de-duplication
  A(70, R1, L, W, HL, HW, "right")
  ttl(129.5, R1 + 6, "Export &\nde-duplication", paste0(fm(D$uniq), "\nunique"), size = 3.5)
  E(98, R1 + 12, 19, 7.5, "src", paste0("Zotero export\n(snapshot)\n", fm(D$lib), " records"), 2.7)
  E(98, R1 - 5, 19, 7, "step", paste0("Unique records\n", fm(D$uniq)), 2.9)
  # 3 Screening
  A(140, R1, L, W, HL, HW, "right")
  ttl(205, R1 + 6, "Screening", paste0(fm(D$uniq), "\nrecords"), size = 4.2)
  E(171, R1 + 17, 22, 5.8, "cls", paste0("HUMAN-reviewed (tags): ", fm(add(D$bin, D$read))), 2.6)
  E(171, R1 + 6.5, 22, 5.8, "step", paste0("RULE-based: ", fm(D$rule), " removed"), 2.6)
  E(171, R1 - 4, 22, 5.8, "pend", "AI-assisted title/abstract:\npending", 2.5)
  E(171, R1 - 14.5, 22, 6.2, "pend", paste0("NOT yet screened (relevance):\n", fm(D$unrev), pct(D$unrev, D$uniq)), 2.5)

  # --- connector row 1 -> row 2 ------------------------------------------
  A(206, R1 - 22, 42, 20, 10, 32, "down")
  resync_on <- !is.na(D$rs_removed)
  T(206, R1 - 36, paste0("Included\n", fm(D$inc), if (resync_on) "\nafter re-sync" else ""), 2.9, "bold")
  if (resync_on) {
    # exclusions caused by the Zotero re-sync, and new items not yet screened
    T(172, 100, "Excluded after Zotero re-sync", 2.7, "bold")
    E(172, 93, 19, 4.4, "step", paste0("Removed from Zotero: ", fm(D$rs_removed), "\n(no longer in library)"), 2.2)
    E(172, 84.5, 19, 4.4, "step", paste0("Retracted (Crossref/Zotero): ", fm(D$rs_retr), "\n(flagged for removal)"), 2.2)
    E(172, 76, 19, 4.4, "cls", paste0("Moved to other collection: ", fm(D$rs_moved), "\n(kept in, flagged)"), 2.2)
    T(136, 100, "New in Zotero since snapshot", 2.7, "bold")
    E(136, 91.5, 17, 6, "pend", paste0("NOT yet screened: ", fm(D$rs_new), "\nabstract ", fm(D$rs_new_abs), ", missing ", fm(D$rs_new_miss)), 2.2)
  }

  # --- Row 2 (flows left) ------------------------------------------------
  # 4 Data enrichment
  A(220, R2, L, W, HL, HW, "left")
  ttl(157.5, R2 + 6, "Data\nenrichment", paste0(fm(D$inc), "\nincluded"), size = 3.5)
  E(192, R2 + 15, 24, 6.2, "step", paste0("DOI (Zotero + title match): ", fm(D$doi)), 2.6)
  E(192, R2 + 3, 24, 6.2, "step", paste0("Verified in Crossref: ", fm(D$cr_ok)), 2.6)
  E(192, R2 - 9, 24, 6.2, "step", paste0("Abstracts: ", fm(D$ab_tot), "\n(+", fm(D$rec_ok), " recovered)"), 2.6)
  E(192, R2 - 20, 24, 4.4, "pend", paste0("with usable text: ", fm(D$with_text)), 2.5)
  # 5 Gold sample & classification
  A(150, R2, L, W, HL, HW, "left")
  ttl(89, R2 + 6, "Gold sample\n& coding", paste0(fm(D$gold), "\nrecords"), size = 3.4)
  E(119, R2 + 15, 21, 6.4, "pend", paste0("HUMAN gold coding: ", fm(D$gold_h), "\n", fm(D$coders), " coders, ", fm(D$dbl), " double-coded"), 2.4)
  E(119, R2 + 2, 21, 6.4, "step", paste0("AI pre-codes: ", fm(D$ai_gold), "\nNOT HUMAN labels"), 2.6)
  E(119, R2 - 11, 21, 6.4, "step", paste0("Keyword rules (provisional)\n", fm(D$n_class), " classified"), 2.4)
  # 6 Overview
  A(80, R2, L, W, HL, HW, "left")
  ttl(13, R2 + 6, "Overview", "method x\nDA stage", size = 3.7)
  sx <- c(36, 58.5)
  for (i in seq_along(stages)) {
    r <- (i - 1) %% 4
    cidx <- (i - 1) %/% 4 + 1
    E(sx[cidx], R2 + 19 - 12.5 * r, 11, 5.4, "cls", paste0(stages[[i]], "\n", fm(stage_n(names(stages)[i]))), 2.3)
  }
  T(47, R2 - 28, "records per Keeney DA stage\n(keyword labels, provisional)", 2.3, "italic")

  # --- in / out arrows ----------------------------------------------------
  # secondary literature in (below the Zotero export)
  A(105, R2 + 27, 41, 28, 14, 42, "up")
  T(105, R2 + 47, "Secondary literature", 2.9, "bold")
  T(105, R2 + 39, "400+ reported;\ncount pending", 2.2, "italic")
  # duplicates out (up)
  A(105, R1 + 26, 48, 44, 12, 58, "up")
  T(105, R1 + 59, "Duplicates, spurious, erroneous etc.", 2.8, "bold")
  T(105, R1 + 50.5, fm(D$dedup), 3.8, "italic")
  T(105, R1 + 40, paste0("citekey ", fm(D$d_key), ", DOI ", fm(D$d_doi), "\ntitle+year ", fm(D$d_title), ", by hand ", fm(D$d_hand)), 2.3)
  # removed in screening (up)
  A(180, R1 + 26, 48, 44, 12, 58, "up")
  T(180, R1 + 59, "Removed in screening", 2.8, "bold")
  T(180, R1 + 50.5, fm(D$scr_rm), 3.8, "italic")
  T(180, R1 + 40, paste0("manual 'bin' ", fm(D$bin), " (human)\nauto rules ", fm(D$rule)), 2.3)
  # no usable text (down)
  A(192, R2 - 26, 48, 44, 12, 58, "down")
  T(192, R2 - 33, "No usable text", 2.8, "bold")
  T(192, R2 - 41.5, fm(D$no_text), 3.8, "italic")
  T(192, R2 - 51, paste0("of ", fm(D$inc), " included\n(none or lead text only)"), 2.3)
  # not classified (down)
  A(119, R2 - 26, 48, 44, 12, 58, "down")
  T(119, R2 - 33, "Not classified yet", 2.8, "bold")
  T(119, R2 - 41.5, fm(D$unclass), 3.8, "italic")
  T(119, R2 - 51, paste0("of ", fm(D$text_ok), " with text\n(method + stage)"), 2.3)

  # --- title, legend, footnote ---------------------------------------------
  T(0, 214, "Process for reviewing methods that support decisions under uncertainty", 7.5, "bold", hjust = 0)
  T(0, 206, "Following PRISMA: Preferred Reporting Items for Systematic Reviews and Meta-Analyses. All numbers are read from the repository data.", 3.8, hjust = 0)
  rs <- rd(file.path(prisma_dir, "zotero_resync_counts.csv"))
  rsn <- function(start) cnt(rs, start)
  rs_md <- file.path(prisma_dir, "zotero_resync_report.md")
  rs_date <- if (file.exists(rs_md)) sub(".*compared on ([0-9-]+).*", "\\1", grep("compared on", readLines(rs_md), value = TRUE)[1]) else NA
  note <- if (!resync_pending && !is.na(rs_date) && nzchar(rs_date)) {
    paste0("Zotero snapshot of ", snapshot_date, "; re-synced ", rs_date, " against the live Zotero library (read-only copy of zotero.sqlite).")
  } else {
    paste0("Zotero snapshot of ", snapshot_date, if (resync_pending) "; flow counts above are the snapshot, not yet updated for the re-sync." else ".")
  }
  resync_note <- if (is.null(rs)) {
    "Zotero re-sync: not run yet."
  } else {
    paste0(
      "Zotero re-sync (live library vs snapshot; new items not yet screened): ", fm(rsn("New in Zotero")), " new items (", fm(rsn("  of new")),
      " with abstract); of included records ", fm(rsn("Snapshot records removed")), " removed from Zotero, ", fm(rsn("Snapshot records moved")),
      " moved out of the export collections, ", fm(rsn("Snapshot records edited")), " edited; ", fm(rsn("Retracted (Zotero")),
      " retracted (Crossref/Zotero). Gold sample: ", fm(rsn("Gold sample")), " removed/retracted records dropped, ", fm(D$gold), " left (not redrawn)."
    )
  }
  T(0, -50.5, resync_note, 2.6, "italic", hjust = 0)
  T(0, -56, note, 3, "bold", hjust = 0)
  T(0, -63, paste0(
    "'pending' = number does not exist yet (not invented). Classification labels are PROVISIONAL keyword rules; no human gold labels yet.",
    "\nAI labels are never counted as human review. Identification counts are as reported at search time and cannot be re-checked from files."
  ), 2.5, hjust = 0)
  leg <- data.frame(
    x = c(0, 38, 92, 125), kind = c("src", "step", "cls", "pend"),
    lab = c("source / record set", "process step, rule or AI output", "human tags / class", "pending (no number yet)")
  )
  for (i in seq_len(nrow(leg))) {
    E(leg$x[i] + 3, -45, 3, 2, leg$kind[i], "")
    T(leg$x[i] + 7.5, -45, leg$lab[i], 2.8, hjust = 0)
  }

  p <- ggplot() +
    geom_polygon(data = do.call(rbind, polys), aes(x, y, group = id, fill = fill, colour = fill), linewidth = 0.25) +
    ggforce::geom_ellipse(
      data = do.call(rbind, ells), aes(x0 = x0, y0 = y0, a = a, b = b, angle = 0, fill = fill, linetype = lty),
      colour = "grey45", linewidth = 0.25
    ) +
    geom_text(
      data = do.call(rbind, texts), aes(x, y, label = label, size = size, fontface = face, colour = colour, hjust = hjust),
      family = FONT, lineheight = 0.9
    ) +
    scale_fill_identity() +
    scale_colour_identity() +
    scale_size_identity() +
    scale_linetype_identity() +
    coord_fixed(xlim = c(-2, 222), ylim = c(-69, 220), expand = FALSE) +
    theme_void() +
    theme(plot.background = element_rect(fill = "white", colour = NA))

  dir.create(out_dir, showWarnings = FALSE)
  W_IN <- 14
  H_IN <- W_IN * 289 / 224
  ggsave(file.path(out_dir, "prisma_flow.png"), p, width = W_IN, height = H_IN, dpi = 200, device = ragg::agg_png)
  ggsave(file.path(out_dir, "prisma_flow.pdf"), p, width = W_IN, height = H_IN, device = grDevices::cairo_pdf)
  message("wrote ", file.path(out_dir, "prisma_flow.png"), " and .pdf (snapshot ", snapshot_date, ")")
  invisible(p)
}
