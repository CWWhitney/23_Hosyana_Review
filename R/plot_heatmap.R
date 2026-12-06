#' Heatmap of cell counts (used by the matrix plots)
#'
#' No-text papers only exist in the all-"(no text)" cell; mixed cells are
#' structurally empty and left blank.
#' @noRd
plot_heatmap <- function(d, xlab, ylab) {
  drop_impossible <- function(d) {
    k <- intersect(c("x", "y", "domain"), names(d))
    nt <- Reduce(`+`, lapply(k, function(v) as.character(d[[v]]) == label_no_text()))
    d[nt == 0 | nt == length(k), ]
  }
  d <- drop_impossible(d)
  d <- d |> mutate(low = n < min_cell(), lab = ifelse(low, paste0(n, "*"), as.character(n)))
  ggplot(d, aes(x, y, fill = ifelse(low, NA, n))) +
    geom_tile(colour = "white", linewidth = .3) +
    geom_text(aes(
      label = lab, fontface = ifelse(low, "italic", "plain"),
      colour = ifelse(low, "grey45", ifelse(n >= 60, "white", "black"))
    ), size = 2.4) +
    scale_colour_identity(guide = "none") +
    scale_fill_viridis_c(trans = "log10", option = "mako", direction = -1, na.value = "grey90", name = "Papers\n(log scale)") +
    scale_y_discrete(limits = rev) +
    labs(x = xlab, y = ylab) +
    theme_minimal(base_size = 9) +
    theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "right")
}
