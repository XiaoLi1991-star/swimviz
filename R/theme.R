#' Create a swimviz ggplot2 theme
#'
#' @param base_size Base font size.
#' @param font_family Base font family.
#' @param panel_grid One of `"x"`, `"y"`, `"both"`, or `"none"`.
#'
#' @return A ggplot2 theme.
#' @export
theme_swim <- function(base_size = 11, font_family = "", panel_grid = "x") {
  check_positive_number(base_size, "base_size")
  check_choice(panel_grid, c("x", "y", "both", "none"), "panel_grid")

  base <- ggplot2::theme_minimal(base_size = base_size, base_family = font_family) +
    ggplot2::theme(
      axis.title.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(color = "#334155", size = base_size * 0.78),
      axis.ticks.y = ggplot2::element_blank(),
      axis.title.x = ggplot2::element_text(color = "#243244", face = "bold", size = base_size * 0.95, margin = ggplot2::margin(t = 7)),
      axis.text.x = ggplot2::element_text(color = "#5E6B7A"),
      axis.ticks.x = ggplot2::element_line(color = "#AEB8C4", linewidth = 0.28),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#E5EAF0", linewidth = 0.32),
      panel.background = ggplot2::element_rect(fill = "#FFFFFF", color = NA),
      panel.border = ggplot2::element_rect(fill = NA, color = "#3B4654", linewidth = 0.28),
      plot.background = ggplot2::element_rect(fill = "#FFFFFF", color = NA),
      legend.position = "bottom",
      legend.justification = "left",
      legend.box = "horizontal",
      legend.box.just = "left",
      legend.margin = ggplot2::margin(t = 4, r = 0, b = 0, l = 4),
      legend.spacing.y = grid::unit(2, "pt"),
      legend.spacing.x = grid::unit(6, "pt"),
      legend.key = ggplot2::element_rect(fill = "#FFFFFF", color = NA),
      legend.text = ggplot2::element_text(color = "#334155", size = base_size * 0.84),
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(color = "#111827", face = "bold", size = base_size * 1.28, margin = ggplot2::margin(b = 4)),
      plot.subtitle = ggplot2::element_text(color = "#5E6B7A", size = base_size * 0.94, margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(color = "#7B8794", size = base_size * 0.76, hjust = 0, margin = ggplot2::margin(t = 8)),
      plot.margin = ggplot2::margin(12, 20, 14, 20)
    )

  if (panel_grid == "none") {
    base <- base + ggplot2::theme(panel.grid.major = ggplot2::element_blank())
  } else if (panel_grid == "x") {
    base <- base + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  } else if (panel_grid == "y") {
    base <- base + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
  }

  base
}
