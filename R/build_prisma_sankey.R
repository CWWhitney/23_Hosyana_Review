#' PRISMA flow as a Sankey diagram
#'
#' @description
#' Draws the review's record flow as a left-to-right Sankey (ggplot2 ribbons, no extra
#' packages) and writes `prisma_flow.png` and `prisma_flow.pdf`. Stages: identification,
#' Zotero export, cleaning and screening, Zotero re-sync, text retrieval (reports not retrieved), and the
#' gold sample as a side branch. Every in and out flow is labelled with its count and
#' reason. The first cleaning round (reported hits minus records kept in Zotero) is called
#' "Import cleaning"; its breakdown is not recorded, so only the combined number is shown.
#' All numbers are read from the data files; a number that cannot be read is
#' drawn as a thin dashed stub labelled "pending". Dashed outlines mark items that are
#' pending or not human (keyword labels, AI pre-codes); they are never counted as
#' human coding. Flows smaller than about 1.5% of the widest node are drawn with a
#' minimum thickness so they stay visible; the labels carry the exact counts.
#'
#' @param version `"v3"` (default, env `PRISMA_VERSION`, the final Zotero collection) or `"v2"`
#'   read `data/prisma/<version>`, `data/analysis/<version>` and `gold_sample_v2.csv` (the gold
#'   sample is unchanged since v2); `"v1"` the original snapshot files.
#' @param prisma_dir Directory with `prisma_counts_full.csv`,
#'   `zotero_resync_report.md`.
#' @param analysis_dir Directory with `analysis_table.csv` and `matrix_gaps.csv`.
#' @param gold_dir Directory with the gold sample, AI pre-codes and gold labels.
#' @param gold_file File name of the gold sample inside `gold_dir`.
#' @param bib_dir Raw `.bib` directory; only used to look up the snapshot date in git.
#' @param out_dir Directory for `prisma_flow.png` and `prisma_flow.pdf`; `NULL` skips
#'   writing the files.
#' @param snapshot_date Snapshot date as text. Defaults to env `ZOTERO_SNAPSHOT_DATE`;
#'   if empty, the date of the newest git commit touching `bib_dir`.
#'
#' @return Invisibly, a list with the ggplot `plot`, the `nodes` and the `flows`
#'   (with `n_in` and `n_out` per node, which are equal for every node that has both).
#' @family prisma
#' @export
build_prisma_sankey <- function(version = Sys.getenv("PRISMA_VERSION", "v3"),
                                prisma_dir = here::here("data", "prisma", if (version != "v1") version),
                                analysis_dir = here::here("data", "analysis", if (version != "v1") version),
                                gold_dir = here::here("data", "gold"),
                                gold_file = if (version != "v1") "gold_sample_v2.csv" else "gold_sample.csv",
                                bib_dir = here::here("bib", "bib_raw"),
                                out_dir = here::here("figures"),
                                snapshot_date = Sys.getenv("ZOTERO_SNAPSHOT_DATE", "")) {
  # ---------------- data (NA when missing) ----------------
  rd <- function(path) if (file.exists(path)) utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE) else NULL
  num <- function(x) if (length(x) == 0) NA_real_ else suppressWarnings(as.numeric(x[1]))
  cnt <- function(df, start) if (is.null(df)) NA_real_ else num(df$n[startsWith(df$item, start)])
  add <- function(...) {
    v <- c(...)
    if (anyNA(v)) NA_real_ else sum(v)
  }
  minus <- function(a, b) if (is.na(a) || is.na(b) || a < b) NA_real_ else a - b

  pc <- rd(file.path(prisma_dir, "prisma_counts_full.csv"))
  at <- rd(file.path(analysis_dir, "analysis_table.csv"))
  gap <- rd(file.path(analysis_dir, "matrix_gaps.csv"))
  sgp <- rd(file.path(prisma_dir, "missing_text_subgroups.csv"))
  gold_ids <- rd(file.path(gold_dir, gold_file))$id
  ai <- rd(file.path(gold_dir, "ai_precoded", "AI_PRECODED_long_NOT_HUMAN.csv"))
  gl <- file.path(gold_dir, "gold_labels.csv")

  D <- list(
    gs = cnt(pc, "Google Scholar"), wos = cnt(pc, "Web of Science"), cabi = cnt(pc, "CABI"),
    lib = cnt(pc, "Records in Zotero"),
    d_key = cnt(pc, "Removed: same citekey"), d_doi = cnt(pc, "Removed: same DOI"),
    d_title = cnt(pc, "Removed: same title"), d_hand = cnt(pc, "Removed: same work"),
    bin = cnt(pc, "Removed: manual"),
    rule = add(
      cnt(pc, "Removed: auto rule, invalid"), cnt(pc, "Removed: auto rule, non-sci"),
      cnt(pc, "Removed: auto rule, preprint"), cnt(pc, "Removed: auto rule, irrelevant")
    ),
    snap = cnt(pc, "Included, snapshot total"), inc = cnt(pc, "TOTAL included"),
    rs_removed = cnt(pc, "Zotero re-sync: removed"), rs_retr = cnt(pc, "Zotero re-sync: retracted"),
    rs_moved = cnt(pc, "Zotero re-sync: moved"), rs_new = cnt(pc, "Other methods: added from reference"),
    rs_new_abs = cnt(pc, "Other methods: citation chasing, with abstract"), rs_new_miss = cnt(pc, "Other methods: citation chasing, without"),
    text_ok = if (is.null(at)) NA_real_ else sum(as.logical(at$text_available_for_coding)),
    no_text = if (is.null(at)) NA_real_ else sum(!as.logical(at$text_available_for_coding)),
    n_class = if (is.null(gap)) NA_real_ else num(gap$n_classified),
    gold = if (is.null(gold_ids)) NA_real_ else length(gold_ids),
    ai_gold = if (is.null(ai) || is.null(gold_ids)) NA_real_ else length(intersect(ai$id, gold_ids)),
    gold_h = if (file.exists(gl)) length(unique(rd(gl)$id)) else NA_real_
  )
  sg_n <- function(code) if (is.null(sgp)) NA_real_ else num(sgp$n[startsWith(sgp$subgroup, code)])
  zf <- rd(file.path(prisma_dir, "zotero_find_fulltext_results.csv"))
  D$zot_found <- if (is.null(zf)) NA_real_ else sum(grepl("^recovered|^lead", zf$outcome))
  D$nr_book <- add(sg_n("S2"), sg_n("S3"))
  D$nr_grey <- sg_n("S4")
  D$nr_nodoi <- sg_n("S5")
  D$nr_doi <- sg_n("S6")
  D$nr_lead <- sg_n("S1")
  D$dedup <- add(D$d_key, D$d_doi, D$d_title, D$d_hand)
  D$ident <- add(D$gs, D$wos, D$cabi)

  fm <- function(x) ifelse(is.na(x), "pending", format(x, big.mark = ",", trim = TRUE))

  # ---------------- nodes and flows ----------------
  # kind: main, removed, retracted, new, nothuman (keyword/AI), pending
  N <- function(id, col, ord, title, kind, detail = "") {
    data.frame(id = id, col = col, ord = ord, title = title, kind = kind, detail = detail, stringsAsFactors = FALSE)
  }
  F <- function(from, to, n) data.frame(from = from, to = to, n = n, stringsAsFactors = FALSE)
  nodes <- rbind(
    N("ident", 1, 1, "Records reported", "main", paste0("Google Scholar ", fm(D$gs), "\nWeb of Science ", fm(D$wos), " | CABI ", fm(D$cabi))),
    N("notexp", 2, 2, "Import cleaning", "removed", "erroneous hits (syllabi, reference lists, websites, theses), preprints, duplicates; combined, breakdown not recorded"),
    N("zot", 2, 1, "Zotero export", "main", "all .bib exports"),
    N("dup", 3, 2, "Duplicates removed", "removed", paste0(
      "citekey ", fm(D$d_key), " | DOI ", fm(D$d_doi), "\ntitle+year ", fm(D$d_title), " | by hand ", fm(D$d_hand)
    )),
    N("bin", 3, 3, "Screened out: 'bin' tag", "removed", "manual (human) tag"),
    N("rule", 3, 4, "Screened out: auto rules", "removed", "invalid type, non-scientific"),
    N("new", 1, 2, "Added from reference lists of included sources", "new", paste0("citation chasing (other methods)\nabstract ", fm(D$rs_new_abs), " | none ", fm(D$rs_new_miss))),
    N("snap", 3, 1, "Cleaned and screened", "main", "snapshot, before re-sync"),
    N("rs_rm", 4, 2, "Removed from Zotero", "removed", "no longer in the library"),
    N("rs_rt", 4, 3, "Retracted", "retracted", "Crossref / Zotero"),
    N("unscr", 4, 6, "Citation-chasing records, not yet screened", "new", "to be screened and coded like the others; not counted as included"),
    N("inc", 4, 1, "Included after re-sync", "main", paste0("incl. ", fm(D$rs_moved), " moved to other\ncollections (kept, flagged)")),
    N("notext", 5, 2, "Reports not retrieved", "notretrieved", paste0(
      "kept; not assessable for method\nclassification (not an exclusion)\nbooks, chapters ", fm(D$nr_book), "\nreports, theses ", fm(D$nr_grey),
      "\narticles, no DOI ", fm(D$nr_nodoi), "\narticles with DOI, no abstract found ", fm(D$nr_doi),
      "\nlead text only, to be checked ", fm(D$nr_lead)
    )),
    N("text", 5, 1, "Text retrieved", "main", paste0(
      "abstract or full-text features",
      if (is.na(D$zot_found)) "" else paste0("\nincl. ", fm(D$zot_found), " via Zotero Find Full Text")
    )),
    N("rest", 6, 2, "Keyword labels only", "notnhuman", paste0(fm(D$n_class), " classified (all records);\nPROVISIONAL, NOT HUMAN")),
    N("gold", 6, 1, "Gold sample (side branch)", "pending", paste0(
      "AI pre-codes ", fm(D$ai_gold), " (NOT HUMAN)\nhuman coding: ", if (is.na(D$gold_h)) "pending" else paste(fm(D$gold_h), "done")
    ))
  )
  flows <- rbind(
    F("ident", "zot", D$lib), F("ident", "notexp", minus(D$ident, D$lib)),
    F("zot", "dup", D$dedup), F("zot", "bin", D$bin), F("zot", "rule", D$rule), F("zot", "snap", D$snap),
    F("snap", "rs_rm", D$rs_removed), F("snap", "rs_rt", D$rs_retr), F("snap", "inc", D$inc),
    F("new", "unscr", D$rs_new),
    F("inc", "text", D$text_ok), F("inc", "notext", D$no_text),
    F("text", "gold", D$gold), F("text", "rest", minus(D$text_ok, D$gold))
  )
  nsum <- function(id, side) {
    v <- flows$n[flows[[side]] == id]
    if (length(v) == 0) NA_real_ else sum(v, na.rm = TRUE)
  }
  nodes$n_in <- vapply(nodes$id, nsum, numeric(1), side = "to")
  nodes$n_out <- vapply(nodes$id, nsum, numeric(1), side = "from")
  nodes$n <- ifelse(is.na(nodes$n_in), nodes$n_out, nodes$n_in)
  # a node whose flows are all unreadable is "pending"
  all_na <- vapply(nodes$id, function(i) all(is.na(flows$n[flows$from == i | flows$to == i])), logical(1))
  nodes$n[all_na] <- NA_real_

  # ---------------- layout ----------------
  nmax <- suppressWarnings(max(nodes$n, na.rm = TRUE))
  if (!is.finite(nmax)) nmax <- 1
  k <- 10 / nmax
  floor_h <- 0.12
  h <- function(n) ifelse(is.na(n), floor_h, pmax(n * k, floor_h))
  flows$h <- h(flows$n)
  nodes$flow_h <- vapply(nodes$id, function(i) max(sum(flows$h[flows$to == i]), sum(flows$h[flows$from == i])), numeric(1))
  nodes$nh <- ifelse(nodes$kind == "main", nodes$flow_h, pmax(nodes$flow_h, 1.25))
  nodes <- nodes[order(nodes$col, nodes$ord), ]
  nodes$x <- (nodes$col - 1) * 3.9
  nodes$ytop <- NA_real_
  for (cl in unique(nodes$col)) {
    i <- which(nodes$col == cl)
    cursor <- 0
    for (j in i) {
      nodes$ytop[j] <- cursor
      cursor <- cursor - nodes$nh[j] - 1.7
    }
  }
  # the citation-chasing source sits low in column 1, its unscreened node low in column 4, both aligned
  nodes$ytop[nodes$id == "unscr"] <- min(nodes$ytop[nodes$id %in% c("rule", "rs_rt")]) - 3
  nodes$ytop[nodes$id == "new"] <- nodes$ytop[nodes$id == "unscr"]
  nodes$ytop[nodes$id == "gold"] <- nodes$ytop[nodes$id == "text"]
  nodes$ytop[nodes$id == "rest"] <- nodes$ytop[nodes$id == "text"] - nodes$nh[nodes$id == "text"] - 1.7 - 5

  # ribbons: stack out-flows at the source and in-flows at the target, top to bottom
  nodew <- 0.32
  pos <- function(id, side, order_ids) {
    nd <- nodes[nodes$id == id, ]
    fl <- flows[flows[[side]] == id, ]
    fl <- fl[match(order_ids[order_ids %in% fl[[if (side == "from") "to" else "from"]]], fl[[if (side == "from") "to" else "from"]]), ]
    start <- nd$ytop - (nd$nh - sum(fl$h)) / 2
    top <- start - c(0, cumsum(fl$h))[seq_len(nrow(fl))]
    data.frame(other = fl[[if (side == "from") "to" else "from"]], top = top, h = fl$h)
  }
  ids <- nodes$id
  rib <- lapply(seq_len(nrow(flows)), function(r) {
    f <- flows[r, ]
    o <- pos(f$from, "from", ids)
    i <- pos(f$to, "to", ids)
    o <- o[o$other == f$to, ]
    i <- i[i$other == f$from, ]
    x0 <- nodes$x[nodes$id == f$from] + nodew
    x1 <- nodes$x[nodes$id == f$to]
    t <- seq(0, 1, length.out = 40)
    s <- t^2 * (3 - 2 * t)
    top <- o$top + (i$top - o$top) * s
    data.frame(
      flow = r, x = c(x0 + (x1 - x0) * t, rev(x0 + (x1 - x0) * t)),
      y = c(top, rev(top - f$h)), kind = nodes$kind[nodes$id == f$to], pending = is.na(f$n)
    )
  })
  rib <- do.call(rbind, rib)

  rib_pal <- c(main = "#4C78A8", removed = "#9AA0A6", notretrieved = "#C9B37E", retracted = "#C0392B", new = "#E8963C", notnhuman = "#9B7FC8", pending = "#6F6F6F")
  pal <- c(
    main = "#4C78A8", removed = "#9AA0A6", notretrieved = "#C9B37E", retracted = "#C0392B", new = "#E8963C",
    notnhuman = "#9B7FC8", pending = "#FFFFFF"
  )
  names_kind <- c(
    main = "Retained", removed = "Removed", notretrieved = "Report not retrieved (kept)", retracted = "Retracted",
    new = "Citation chasing, unscreened", notnhuman = "Keyword labels: provisional, NOT HUMAN",
    pending = "Gold sample: human coding pending"
  )
  nodes$dashed <- nodes$kind %in% c("pending", "notnhuman", "new")
  wrap <- function(s, w = 32) vapply(strsplit(s, "\n"), function(p) paste(strwrap(p, w), collapse = "\n"), "")
  nodes$label <- paste0(
    nodes$title, "\n", fm(nodes$n),
    ifelse(nodes$detail == "", "", paste0("\n", vapply(nodes$detail, wrap, "")))
  )
  main <- nodes$kind == "main"
  stage_names <- c(
    "1  Identification and\n    other methods", "2  Zotero export", "3  Cleaning and\n    screening",
    "4  Zotero re-sync", "5  Text retrieval", "6  Gold sample and\n    coding"
  )
  ytop_all <- max(nodes$ytop)

  # ---------------- footnote ----------------
  if (snapshot_date == "") {
    snapshot_date <- tryCatch(system2("git", c("log", "-1", "--format=%ad", "--date=short", "--", bib_dir),
      stdout = TRUE, stderr = FALSE
    ), error = function(e) "")
    if (length(snapshot_date) == 0 || snapshot_date == "") snapshot_date <- "unknown date"
  }
  rs_md <- file.path(prisma_dir, "zotero_resync_report.md")
  rs_date <- if (file.exists(rs_md)) sub(".*compared on ([0-9-]+).*", "\\1", grep("compared on", readLines(rs_md), value = TRUE)[1]) else NA
  note <- paste0(
    "Zotero snapshot of ", snapshot_date,
    if (!is.na(rs_date) && nzchar(rs_date)) paste0("; re-synced ", rs_date, " against the live Zotero library (read-only copy).") else ".",
    "\n'pending' = number does not exist yet (not invented). Dashed outlines: pending or NOT HUMAN (keyword rules, AI pre-codes); ",
    "never counted as human coding.\nFlows under about 1.5% of the widest node are drawn at a minimum thickness; labels give exact counts. ",
    "Reports not retrieved stay in the corpus and are covered by a title-only sensitivity analysis (docs/missing_text_justification.md).\n",
    "All numbers are read from the repository data."
  )

  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = rib, ggplot2::aes(x, y, group = flow), fill = rib_pal[rib$kind],
      alpha = 0.4, colour = NA
    ) +
    ggplot2::geom_rect(
      data = nodes, ggplot2::aes(
        xmin = x, xmax = x + nodew, ymin = ytop - nh, ymax = ytop, fill = kind, linetype = dashed
      ), colour = "grey20", linewidth = 0.4
    ) +
    ggplot2::geom_text(
      data = nodes[main, ], ggplot2::aes(x, ytop + 0.25, label = label),
      hjust = 0, vjust = 0, size = 3.1, fontface = "bold", lineheight = 0.95
    ) +
    ggplot2::geom_label(
      data = nodes[!main, ], ggplot2::aes(x + nodew + 0.05, ytop - nh / 2, label = label),
      hjust = 0, vjust = 0.5, size = 2.9, lineheight = 0.95, fill = ggplot2::alpha("white", 0.85),
      linewidth = 0, label.padding = grid::unit(0.15, "lines")
    ) +
    ggplot2::annotate("text",
      x = (seq_along(stage_names) - 1) * 3.9, y = ytop_all + 4.6, label = stage_names,
      hjust = 0, vjust = 1, size = 3.4, colour = "grey30", fontface = "italic", lineheight = 0.9
    ) +
    ggplot2::scale_fill_manual(values = pal, breaks = names(names_kind), labels = names_kind, name = NULL) +
    ggplot2::scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, override.aes = list(alpha = 1, colour = "grey20"))) +
    ggplot2::scale_x_continuous(limits = c(-0.1, 6 * 3.9 + 0.4), expand = c(0, 0)) +
    ggplot2::labs(
      title = "Records flowing through the review of decision-support methods",
      subtitle = "PRISMA-style Sankey: every in and out flow with its count and reason", caption = note
    ) +
    ggplot2::theme_void(base_size = 10) +
    ggplot2::theme(
      legend.position = "bottom", plot.title = ggplot2::element_text(face = "bold", size = 14),
      plot.caption = ggplot2::element_text(hjust = 0, size = 7.5, colour = "grey30"),
      plot.margin = ggplot2::margin(8, 8, 8, 8), plot.background = ggplot2::element_rect(fill = "white", colour = NA)
    )

  if (!is.null(out_dir)) {
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
    ggplot2::ggsave(file.path(out_dir, "prisma_flow.png"), p, width = 18, height = 9, dpi = 200, device = ragg::agg_png)
    ggplot2::ggsave(file.path(out_dir, "prisma_flow.pdf"), p, width = 18, height = 9, device = grDevices::cairo_pdf)
  }
  invisible(list(plot = p, nodes = nodes[, c("id", "title", "kind", "n", "n_in", "n_out")], flows = flows[, c("from", "to", "n")]))
}
