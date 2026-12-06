#' Method x DA-stage heatmap
#'
#' @param ex Output of [expand_records()].
#' @param labels Resolved labels table (for the caption).
#' @param codes Display labels from [code_labels()].
#' @param by_domain Facet by domain (`TRUE`) or pool all domains.
#'
#' @return A ggplot object.
#' @family matrix outputs
#' @export
plot_method_stage <- function(ex, labels, codes = code_labels(), by_domain = TRUE) {
  ex <- ex |> mutate(
    method = set_levels(method, "METHOD", codes), stage = set_levels(stage, "STAGE", codes),
    domain = set_levels(domain, "DOMAIN", codes)
  )
  d <- if (by_domain) {
    count_cells(ex, c("method", "stage", "domain")) |> tidyr::complete(method, stage, domain, fill = list(n = 0L))
  } else {
    count_cells(ex, c("method", "stage")) |> tidyr::complete(method, stage, fill = list(n = 0L))
  }
  d <- d |> rename(x = stage, y = method)
  p <- plot_heatmap(d, "DA stage (Keeney)", "Method") + (if (by_domain) facet_wrap(~domain, ncol = 3) else NULL) +
    labs(
      title = if (by_domain) "Method x DA stage, by domain" else "Method x DA stage (all domains)",
      subtitle = "PROVISIONAL (keyword labels): number of papers per cell", caption = plot_caption(labels)
    )
  p + theme(plot.subtitle = element_text(colour = "firebrick", face = "bold"))
}
