#' Method x domain heatmap
#'
#' @inheritParams plot_method_stage
#'
#' @return A ggplot object.
#' @family matrix outputs
#' @export
plot_method_domain <- function(ex, labels, codes = code_labels()) {
  ex <- ex |> mutate(method = set_levels(method, "METHOD", codes), domain = set_levels(domain, "DOMAIN", codes))
  d <- count_cells(ex, c("method", "domain")) |>
    tidyr::complete(method, domain, fill = list(n = 0L)) |>
    rename(x = domain, y = method)
  plot_heatmap(d, "Domain", "Method") +
    labs(title = "Method x domain", subtitle = "PROVISIONAL (keyword labels): number of papers per cell", caption = plot_caption(labels)) +
    theme(plot.subtitle = element_text(colour = "firebrick", face = "bold"))
}
