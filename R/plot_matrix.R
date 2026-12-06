# Method x DA-stage x domain outputs. Input: labels table (R/labels.R) + analysis table.
# Counting: a paper counts once in EVERY combination of its codes (multi-label), so cell sums exceed N.
# Margins: "unclassified" = text available but no code in that dimension; "no text" = no abstract/full text.
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(ggplot2); library(stringr); library(readr); library(scales)})

MIN_CELL <- 5
UNCL <- "(unclassified)"; NOTXT <- "(no text)"

code_labels <- function(cb = "data/codebook/keeney_codebook.csv") {
  x <- read_csv(cb, show_col_types = FALSE) |> filter(dimension %in% c("METHOD", "STAGE", "DOMAIN"))
  short <- c(M01_DA = "Decision analysis", M02_PROBABILISTIC = "Probabilistic", M03_BAYESIAN = "Bayesian", M04_MCDA = "MCDA",
             M05_TREES = "Trees / infl. diagrams", M06_OPTIMIZATION = "Optimisation", M07_GAME = "Game theory",
             M08_FUZZY = "Fuzzy", M09_RDM = "Robust / deep uncert.", M10_AI = "Expert systems / AI",
             M11_REAL_OPTIONS = "Real options", M12_EXPERT = "Delphi / expert judg.", M13_BEHAVIORAL = "Behavioural",
             S1_FRAMING = "S1 Framing", S2_OBJ_ALT = "S2 Objectives/alt.", S3_UNCERTAINTY = "S3 Uncertainty",
             S4_PREFERENCES = "S4 Preferences", S5_EVALUATION = "S5 Evaluation", S6_SENSITIVITY = "S6 Sensitivity",
             S7_VOI = "S7 Value of info.", S8_IMPLEMENTATION = "S8 Implementation",
             D01_HEALTH = "Health", D02_AGRI_FOOD = "Agri / food", D03_ENV_WATER = "Environment / water",
             D04_ENERGY_ENGINEERING = "Energy / engineering", D05_BUSINESS_FINANCE = "Business / finance",
             D06_POLICY_DEV = "Policy / development", D07_IT_SECURITY = "IT / security")
  x |> mutate(short = coalesce(unname(short[code_id]), label)) |> select(dimension, code_id, short)
}

# One row per record x method x stage x domain. Records without text get NO_TEXT in all dimensions.
expand_records <- function(labels, at, codes = code_labels()) {
  per <- function(dim) {
    l <- labels |> filter(dimension == dim) |> distinct(id, code_id) |> mutate(id = as.character(id))
    lv <- codes |> filter(dimension == dim) |> pull(code_id)
    base <- tibble(id = as.character(at$id), txt = at$text_available_for_coding) |>
      left_join(l, by = "id") |>
      mutate(code = case_when(!txt ~ NOTXT, is.na(code_id) ~ UNCL, TRUE ~ code_id)) |> select(id, code)
    names(base)[2] <- tolower(dim); base
  }
  per("METHOD") |> inner_join(per("STAGE"), by = "id", relationship = "many-to-many") |>
    inner_join(per("DOMAIN"), by = "id", relationship = "many-to-many")
}

set_levels <- function(x, dim, codes) {
  lv <- codes |> filter(dimension == dim)
  factor(x, levels = c(lv$code_id, UNCL, NOTXT), labels = c(lv$short, UNCL, NOTXT))
}

# Counts of distinct papers per cell for any pair/triple of dimensions
count_cells <- function(ex, by) ex |> distinct(across(all_of(c("id", by)))) |> count(across(all_of(by)), name = "n")

provisional_note <- function(labels) {
  src <- labels |> distinct(id, source) |> count(source)
  if (is_provisional(labels)) "PROVISIONAL: unvalidated keyword-rule labels, not findings until the gold sample validates them"
  else "Labels: gold (validated)"
}
.caption <- function(labels, extra = "") str_wrap(paste0(provisional_note(labels), ". Multi-label: a paper counts in every cell it matches. Grey/italic = fewer than ", MIN_CELL, " papers.", extra), 110)

# no-text papers only exist in the all-"(no text)" cell; mixed cells are structurally empty and left blank
drop_impossible <- function(d) {
  k <- intersect(c("x", "y", "domain"), names(d))
  nt <- Reduce(`+`, lapply(k, function(v) as.character(d[[v]]) == NOTXT))
  d[nt == 0 | nt == length(k), ]
}
.heat <- function(d, xlab, ylab) {
  d <- drop_impossible(d)
  d <- d |> mutate(low = n < MIN_CELL, lab = ifelse(low, paste0(n, "*"), as.character(n)))
  ggplot(d, aes(x, y, fill = ifelse(low, NA, n))) +
    geom_tile(colour = "white", linewidth = .3) +
    geom_text(aes(label = lab, fontface = ifelse(low, "italic", "plain"),
                  colour = ifelse(low, "grey45", ifelse(n >= 60, "white", "black"))), size = 2.4) +
    scale_colour_identity(guide = "none") +
    scale_fill_viridis_c(trans = "log10", option = "mako", direction = -1, na.value = "grey90", name = "Papers\n(log scale)") +
    scale_y_discrete(limits = rev) +
    labs(x = xlab, y = ylab) +
    theme_minimal(base_size = 9) +
    theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "right")
}

plot_method_stage <- function(ex, labels, codes = code_labels(), by_domain = TRUE) {
  ex <- ex |> mutate(method = set_levels(method, "METHOD", codes), stage = set_levels(stage, "STAGE", codes),
                     domain = set_levels(domain, "DOMAIN", codes))
  d <- if (by_domain) count_cells(ex, c("method", "stage", "domain")) |> tidyr::complete(method, stage, domain, fill = list(n = 0L))
       else count_cells(ex, c("method", "stage")) |> tidyr::complete(method, stage, fill = list(n = 0L))
  d <- d |> rename(x = stage, y = method)
  p <- .heat(d, "DA stage (Keeney)", "Method") + (if (by_domain) facet_wrap(~domain, ncol = 3) else NULL) +
    labs(title = if (by_domain) "Method x DA stage, by domain" else "Method x DA stage (all domains)",
         subtitle = "PROVISIONAL (keyword labels): number of papers per cell", caption = .caption(labels))
  p + theme(plot.subtitle = element_text(colour = "firebrick", face = "bold"))
}

plot_method_domain <- function(ex, labels, codes = code_labels()) {
  ex <- ex |> mutate(method = set_levels(method, "METHOD", codes), domain = set_levels(domain, "DOMAIN", codes))
  d <- count_cells(ex, c("method", "domain")) |> tidyr::complete(method, domain, fill = list(n = 0L)) |> rename(x = domain, y = method)
  .heat(d, "Domain", "Method") +
    labs(title = "Method x domain", subtitle = "PROVISIONAL (keyword labels): number of papers per cell", caption = .caption(labels)) +
    theme(plot.subtitle = element_text(colour = "firebrick", face = "bold"))
}

decade_of <- function(y) ifelse(y < 1980, "<1980", paste0(floor(y / 10) * 10, "s"))

# Coverage bar + share of papers per decade by method and by stage (share of papers WITH text in the decade)
plot_decade_trend <- function(labels, at, codes = code_labels()) {
  at <- at |> mutate(id = as.character(id), decade = decade_of(year))
  cov <- at |> count(decade, status = ifelse(text_available_for_coding, "text available", "no text"))
  lab_ids <- labels |> filter(dimension %in% c("METHOD", "STAGE")) |> distinct(id, dimension)
  denom <- at |> filter(text_available_for_coding) |> count(decade, name = "N")
  one <- function(dim) {
    labels |> filter(dimension == dim) |> distinct(id, code_id) |> inner_join(select(at, id, decade), by = "id") |>
      count(decade, code_id) |> right_join(distinct(select(denom, decade)) |> tidyr::crossing(code_id = filter(codes, dimension == dim)$code_id), by = c("decade", "code_id")) |>
      mutate(n = coalesce(n, 0L)) |> left_join(denom, by = "decade") |>
      mutate(share = n / N, dimension = dim, code = set_levels(code_id, dim, codes))
  }
  d <- bind_rows(one("METHOD"), one("STAGE"))
  dec <- sort(unique(at$decade))
  d <- d |> mutate(decade = factor(decade, dec), low = n < MIN_CELL, lab = ifelse(low, paste0(n, "*"), n))
  p_cov <- ggplot(cov |> mutate(decade = factor(decade, dec)), aes(decade, n, fill = status)) + geom_col() +
    geom_text(aes(label = n), position = position_stack(vjust = .5), size = 2.6, colour = "white") +
    scale_fill_manual(values = c("text available" = "steelblue4", "no text" = "grey60"), name = NULL) +
    labs(x = NULL, y = "Papers", title = "Coverage by decade") + theme_minimal(base_size = 9)
  hm <- function(dim, ttl) ggplot(filter(d, dimension == dim), aes(decade, code, fill = share)) + geom_tile(colour = "white") +
    geom_text(aes(label = lab, colour = ifelse(low, "grey45", ifelse(share > .1, "white", "black"))), size = 2.3) + scale_colour_identity() +
    scale_fill_viridis_c(option = "mako", direction = -1, labels = percent, name = "Share of\ntext papers") +
    scale_y_discrete(limits = rev) + labs(x = NULL, y = NULL, title = ttl) + theme_minimal(base_size = 9) +
    theme(panel.grid = element_blank())
  patchwork::wrap_plots(p_cov, hm("METHOD", "Method share by decade"), hm("STAGE", "DA-stage share by decade"), ncol = 1, heights = c(1, 2, 1.5)) +
    patchwork::plot_annotation(title = "Decade trends", subtitle = "PROVISIONAL (keyword labels). Numbers = papers; * = fewer than 5",
                               caption = .caption(labels), theme = theme(plot.subtitle = element_text(colour = "firebrick", face = "bold")))
}

# Observed vs expected-under-independence for two dimensions among classified papers.
# Gap = observed < MIN_CELL while expected >= MIN_CELL (little literature where the margins say there should be some).
gap_table <- function(ex, dim_a, dim_b, codes = code_labels()) {
  d <- ex |> filter(.data[[dim_a]] %in% filter(codes, dimension == toupper(dim_a))$code_id,
                    .data[[dim_b]] %in% filter(codes, dimension == toupper(dim_b))$code_id)
  N <- n_distinct(d$id)
  cells <- count_cells(d, c(dim_a, dim_b))
  ra <- d |> distinct(id, .data[[dim_a]]) |> count(.data[[dim_a]], name = "na")
  rb <- d |> distinct(id, .data[[dim_b]]) |> count(.data[[dim_b]], name = "nb")
  tidyr::crossing(a = filter(codes, dimension == toupper(dim_a))$code_id, b = filter(codes, dimension == toupper(dim_b))$code_id) |>
    left_join(rename(cells, a = !!dim_a, b = !!dim_b), by = c("a", "b")) |>
    left_join(rename(ra, a = !!dim_a), by = "a") |> left_join(rename(rb, b = !!dim_b), by = "b") |>
    mutate(n = coalesce(n, 0L), na = coalesce(na, 0L), nb = coalesce(nb, 0L), expected = na * nb / N,
           empty = n == 0, sparse = n < MIN_CELL, gap = sparse & expected >= MIN_CELL, n_classified = N) |>
    left_join(select(codes, a = code_id, a_label = short), by = "a") |> left_join(select(codes, b = code_id, b_label = short), by = "b") |>
    arrange(desc(gap), desc(expected - n))
}

# Interactive HTML: method x stage heatmap with a domain dropdown
plot_interactive <- function(ex, labels, file, codes = code_labels()) {
  stopifnot(requireNamespace("plotly", quietly = TRUE), requireNamespace("htmlwidgets", quietly = TRUE))
  ex <- ex |> mutate(method = set_levels(method, "METHOD", codes), stage = set_levels(stage, "STAGE", codes))
  dcodes <- filter(codes, dimension == "DOMAIN")
  doms <- c("All domains", dcodes$short, UNCL, NOTXT)
  dids <- c(NA, dcodes$code_id, UNCL, NOTXT)
  mk <- function(i) {
    e <- if (is.na(dids[i])) ex else filter(ex, domain == dids[i])
    count_cells(e, c("method", "stage")) |> tidyr::complete(method, stage, fill = list(n = 0L))
  }
  fig <- plotly::plot_ly()
  for (i in seq_along(doms)) {
    d <- mk(i)
    m <- xtabs(n ~ method + stage, d)
    fig <- plotly::add_heatmap(fig, x = colnames(m), y = rownames(m), z = unclass(m)[], text = ifelse(unclass(m) < MIN_CELL, paste0(unclass(m), "*"), unclass(m)),
                               texttemplate = "%{text}", hovertemplate = "%{y} / %{x}: %{z} papers<extra></extra>", colorscale = "Viridis", reversescale = TRUE,
                               visible = i == 1, name = doms[i])
  }
  btn <- lapply(seq_along(doms), function(i) list(label = doms[i], method = "update", args = list(list(visible = seq_along(doms) == i))))
  fig <- plotly::layout(fig, title = list(text = "PROVISIONAL: method x DA stage (keyword labels, unvalidated)"),
                        updatemenus = list(list(buttons = btn, x = 0, y = 1.15)), yaxis = list(autorange = "reversed"),
                        xaxis = list(side = "top"), margin = list(t = 110),
                        annotations = list(list(text = .caption(labels), x = 0, y = -0.15, xref = "paper", yref = "paper", showarrow = FALSE, font = list(size = 10))))
  htmlwidgets::saveWidget(fig, file, selfcontained = TRUE)
  invisible(fig)
}

# Agreement between two label sources on the ids both cover (e.g. keyword vs ai_precode). NOT accuracy.
compare_sources <- function(labels, a = "keyword", b = "ai_precode") {
  ids <- intersect(unique(labels$id[labels$source == a]), unique(labels$id[labels$source == b]))
  ids <- unique(labels$id[labels$source == b])
  la <- labels |> filter(source == a, id %in% ids) |> distinct(id, dimension, code_id) |> mutate(A = 1L)
  lb <- labels |> filter(source == b, id %in% ids) |> distinct(id, dimension, code_id) |> mutate(B = 1L)
  full_join(la, lb, by = c("id", "dimension", "code_id")) |> mutate(A = coalesce(A, 0L), B = coalesce(B, 0L)) |>
    group_by(dimension) |> summarise(both = sum(A & B), only_a = sum(A & !B), only_b = sum(B & !A),
                                     jaccard = both / (both + only_a + only_b), n_records = length(ids), .groups = "drop")
}
