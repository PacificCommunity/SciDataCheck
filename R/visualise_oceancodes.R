plot_oceancodes <- function(work_dir) {
  patchwork::wrap_plots(
    fishextract::plot_statistical_region("wx", shading = TRUE),
    fishextract::plot_statistical_region("nx", shading = TRUE),
    fishextract::plot_statistical_region("sx", shading = TRUE),
    fishextract::plot_statistical_region("wp", shading = TRUE),
    fishextract::plot_statistical_region("np", shading = TRUE),
    fishextract::plot_statistical_region("sp", shading = TRUE),
    fishextract::plot_statistical_region("ov", shading = TRUE)
  ) |>
    ggplot2::ggsave(
      filename = file.path(work_dir, "ace_0oceancodes.png"),
      height = 10,
      width = 15
    )
}
