ace_byspp <- function(year, primary_path, tolerance = 0.01) {
  gears <-
    read_dataset(year, "ace") |>
    dplyr::pull(gear_code) |>
    unique()

  ace_byspp_single <- function(
    gear = gear,
    save = TRUE
  ) {
    ace_summary <-
      read_dataset(year = year, type = "ace") |>
      dplyr::filter(gear_code == gear) |>
      dplyr::mutate(
        grouping = dplyr::case_when(
          ocean_code %in% c("NP", "SP") ~ "NP+SP",
          ocean_code %in% c("NX", "SX") ~ "NX+SX",
          .default = ocean_code
        )
      ) |>
      dplyr::mutate(
        grouping_order = case_when(
          grouping == "WP" ~ 1,
          grouping == "NP+SP" ~ 2,
          grouping == "WX" ~ 3,
          grouping == "NX+SX" ~ 4,
          grouping == "OV" ~ 5
        )
      ) |>
      tidyr::pivot_longer(c(retain_mt, discard_mt)) |>
      dplyr::filter(sum(value) > 0, .by = sp_code) |>
      dplyr::mutate(
        ocean_code = factor(ocean_code),
        name = factor(
          name,
          levels = c("retain_mt", "discard_mt")
        ),
        sp_code = forcats::fct_reorder(
          sp_code,
          value,
          .fun = sum,
          .desc = TRUE
        ),
        stack_order = as.integer(interaction(ocean_code, name))
      )

    ace_bygrouping_wide <-
      ace_summary |>
      summarise(sum_mt = sum(value), .by = c(sp_code, grouping)) |>
      pivot_wider(names_from = grouping, values_from = sum_mt)

    p <-
      ace_summary |>
      ggplot2::ggplot() +
      ggplot2::aes(
        y = forcats::fct_reorder(grouping, -grouping_order),
        x = value,
        fill = ocean_code,
        alpha = name,
        group = stack_order
      ) +
      ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE)) +
      ggplot2::geom_rect(
        aes(xmin = 0, xmax = pmax(`NX+SX`, WX), ymin = 2 - 0.5, ymax = 3 + 0.5),
        col = "red",
        linewidth = 2,
        fill = "transparent",
        data = filter(ace_bygrouping_wide, abs(WX - `NX+SX`) > WX * tolerance),
        inherit.aes = FALSE
      ) +
      ggplot2::geom_rect(
        aes(xmin = 0, xmax = pmax(`NP+SP`, WP), ymin = 4 - 0.5, ymax = 5 + 0.5),
        col = "red",
        linewidth = 2,
        fill = "transparent",
        data = filter(ace_bygrouping_wide, abs(WP - `NP+SP`) > WP * tolerance),
        inherit.aes = FALSE
      ) +
      ggplot2::facet_wrap(~sp_code, scales = "free_x", ncol = 4) +
      ggplot2::scale_alpha_manual(values = c(retain_mt = 1, discard_mt = 0.3)) +
      ggplot2::scale_x_continuous(
        labels = scales::label_number(scale_cut = scales::cut_short_scale())
      ) +
      ggplot2::labs(
        x = "Catch (mt)",
        y = NULL,
        title = NULL,
        alpha = NULL,
        fill = NULL
      ) +
      ggplot2::theme_bw(11) +
      ggplot2::theme(strip.text = ggplot2::element_text(size = 9)) +
      ggplot2::theme(legend.position = "bottom")

    if (save) {
      ggplot2::ggsave(
        filename = file.path(primary_path, glue::glue("ace_{gear}.png")),
        plot = p,
        height = 10,
        width = 12
      )
    }
  }

  purrr::walk(gears, \(g) ace_byspp_single(gear = g))
}
