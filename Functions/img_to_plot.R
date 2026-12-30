img_to_plot <- function(path, title = "") {
  img <- magick::image_read(path)

  ggplot2::ggplot() +
    ggplot2::annotation_custom(
      grid::rasterGrob(img, width = grid::unit(1, "npc"), height = grid::unit(1, "npc")),
      -Inf, Inf, -Inf, Inf
    ) +
    ggplot2::labs(title = title) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 10, hjust = 0.5, face = "bold")
    )
}
