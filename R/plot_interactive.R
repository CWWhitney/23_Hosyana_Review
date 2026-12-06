#' Interactive method x stage heatmap
#'
#' Self-contained HTML with a domain dropdown.
#'
#' @inheritParams plot_method_stage
#' @param file Output HTML path.
#'
#' @return The plotly figure, invisibly.
#' @family matrix outputs
#' @export
plot_interactive <- function(ex, labels, file, codes = code_labels()) {
  ex <- ex |> mutate(method = set_levels(method, "METHOD", codes), stage = set_levels(stage, "STAGE", codes))
  dcodes <- filter(codes, dimension == "DOMAIN")
  doms <- c("All domains", dcodes$short, label_unclassified(), label_no_text())
  dids <- c(NA, dcodes$code_id, label_unclassified(), label_no_text())
  mk <- function(i) {
    e <- if (is.na(dids[i])) ex else filter(ex, domain == dids[i])
    count_cells(e, c("method", "stage")) |> tidyr::complete(method, stage, fill = list(n = 0L))
  }
  fig <- plotly::plot_ly()
  for (i in seq_along(doms)) {
    d <- mk(i)
    m <- stats::xtabs(n ~ method + stage, d)
    fig <- plotly::add_heatmap(fig,
      x = colnames(m), y = rownames(m), z = unclass(m)[], text = ifelse(unclass(m) < min_cell(), paste0(unclass(m), "*"), unclass(m)),
      texttemplate = "%{text}", hovertemplate = "%{y} / %{x}: %{z} papers<extra></extra>", colorscale = "Viridis", reversescale = TRUE,
      visible = i == 1, name = doms[i]
    )
  }
  btn <- lapply(seq_along(doms), function(i) list(label = doms[i], method = "update", args = list(list(visible = seq_along(doms) == i))))
  fig <- plotly::layout(fig,
    title = list(text = "PROVISIONAL: method x DA stage (keyword labels, unvalidated)"),
    updatemenus = list(list(buttons = btn, x = 0, y = 1.15)), yaxis = list(autorange = "reversed"),
    xaxis = list(side = "top"), margin = list(t = 110),
    annotations = list(list(text = plot_caption(labels), x = 0, y = -0.15, xref = "paper", yref = "paper", showarrow = FALSE, font = list(size = 10)))
  )
  htmlwidgets::saveWidget(fig, file, selfcontained = TRUE)
  invisible(fig)
}
