#' Decade trends of method and stage shares
#'
#' Coverage bar plus the share of papers per decade by method and by stage
#' (share of papers WITH text in the decade).
#'
#' @param labels Resolved labels table.
#' @param at Analysis table (`id`, `year`, `text_available_for_coding`).
#' @param codes Display labels from [code_labels()].
#'
#' @return A patchwork object.
#' @family matrix outputs
#' @export
plot_decade_trend <- function(labels, at, codes = code_labels()) {
  at <- at |> mutate(id = as.character(id), decade = decade_of(year))
  cov <- at |> count(decade, status = ifelse(text_available_for_coding, "text available", "no text"))
  denom <- at |>
    filter(text_available_for_coding) |>
    count(decade, name = "N")
  one <- function(dim) {
    labels |>
      filter(dimension == dim) |>
      distinct(id, code_id) |>
      inner_join(select(at, id, decade), by = "id") |>
      count(decade, code_id) |>
      right_join(distinct(select(denom, decade)) |> tidyr::crossing(code_id = filter(codes, dimension == dim)$code_id), by = c("decade", "code_id")) |>
      mutate(n = coalesce(n, 0L)) |>
      left_join(denom, by = "decade") |>
      mutate(share = n / N, dimension = dim, code = set_levels(code_id, dim, codes))
  }
  d <- bind_rows(one("METHOD"), one("STAGE"))
  dec <- sort(unique(at$decade))
  d <- d |> mutate(decade = factor(decade, dec), low = n < min_cell(), lab = ifelse(low, paste0(n, "*"), n))
  p_cov <- ggplot(cov |> mutate(decade = factor(decade, dec)), aes(decade, n, fill = status)) +
    geom_col() +
    geom_text(aes(label = n), position = position_stack(vjust = .5), size = 2.6, colour = "white") +
    scale_fill_manual(values = c("text available" = "steelblue4", "no text" = "grey60"), name = NULL) +
    labs(x = NULL, y = "Papers", title = "Coverage by decade") +
    theme_minimal(base_size = 9)
  hm <- function(dim, ttl) {
    ggplot(filter(d, dimension == dim), aes(decade, code, fill = share)) +
      geom_tile(colour = "white") +
      geom_text(aes(label = lab, colour = ifelse(low, "grey45", ifelse(share > .1, "white", "black"))), size = 2.3) +
      scale_colour_identity() +
      scale_fill_viridis_c(option = "mako", direction = -1, labels = scales::percent, name = "Share of\ntext papers") +
      scale_y_discrete(limits = rev) +
      labs(x = NULL, y = NULL, title = ttl) +
      theme_minimal(base_size = 9) +
      theme(panel.grid = element_blank())
  }
  patchwork::wrap_plots(p_cov, hm("METHOD", "Method share by decade"), hm("STAGE", "DA-stage share by decade"), ncol = 1, heights = c(1, 2, 1.5)) +
    patchwork::plot_annotation(
      title = "Decade trends", subtitle = "PROVISIONAL (keyword labels). Numbers = papers; * = fewer than 5",
      caption = plot_caption(labels), theme = theme(plot.subtitle = element_text(colour = "firebrick", face = "bold"))
    )
}
