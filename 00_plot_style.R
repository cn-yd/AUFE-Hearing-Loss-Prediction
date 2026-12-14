project_plot_palette <- c(
  "#4169A8",
  "#F47C74",
  "#E0A72E",
  "#76B7E5",
  "#8F70F0",
  "#D77A30",
  "#C44E52",
  "#5AAA62"
)

options(
  ggplot2.discrete.colour = project_plot_palette,
  ggplot2.discrete.fill = project_plot_palette
)

theme_minimal <- function(
  base_size = 11,
  base_family = "Microsoft YaHei",
  base_line_size = base_size / 22,
  base_rect_size = base_size / 22,
  ...
) {
  base <- ggplot2::theme_minimal(
    base_size = base_size,
    base_family = base_family,
    base_line_size = base_line_size,
    base_rect_size = base_rect_size,
    ...
  )

  base + ggplot2::theme(
    panel.background = ggplot2::element_rect(fill = "white", colour = NA),
    plot.background = ggplot2::element_rect(fill = "white", colour = NA),
    panel.grid.major = ggplot2::element_line(color = "#D9D9D9", linewidth = 0.35),
    panel.grid.minor = ggplot2::element_line(color = "#ECECEC", linewidth = 0.22),
    axis.line = ggplot2::element_line(color = "#404040", linewidth = 0.45),
    axis.ticks = ggplot2::element_line(color = "#404040", linewidth = 0.35),
    axis.title = ggplot2::element_text(color = "#222222"),
    axis.text = ggplot2::element_text(color = "#4A4A4A"),
    plot.title.position = "plot",
    plot.title = ggplot2::element_text(
      face = "bold",
      size = base_size + 1.5,
      color = "#111111",
      hjust = 0,
      margin = ggplot2::margin(b = 4)
    ),
    plot.subtitle = ggplot2::element_text(
      size = base_size - 0.2,
      color = "#333333",
      hjust = 0,
      margin = ggplot2::margin(b = 7)
    ),
    plot.caption = ggplot2::element_text(
      size = base_size - 2,
      color = "#666666",
      hjust = 0,
      margin = ggplot2::margin(t = 4)
    ),
    legend.position = "bottom",
    legend.justification = "center",
    legend.title = ggplot2::element_text(
      size = base_size - 1,
      face = "bold",
      color = "#222222"
    ),
    legend.text = ggplot2::element_text(size = base_size - 1, color = "#333333"),
    legend.key = ggplot2::element_rect(fill = "white", colour = NA),
    strip.background = ggplot2::element_rect(fill = "#F5F5F5", colour = "#D9D9D9"),
    strip.text = ggplot2::element_text(
      face = "bold",
      size = base_size - 1,
      color = "#222222"
    ),
    plot.margin = ggplot2::margin(6, 10, 6, 6)
  )
}
