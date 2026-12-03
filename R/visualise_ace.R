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
          ocean_code %in% c("WP", "OV") ~ "WP+OV",
          ocean_code %in% c("NX", "SX") ~ "NX+SX",
          .default = ocean_code
        )
      ) |>
      dplyr::mutate(
        grouping_order = case_when(
          grouping == "WX" ~ 1,
          grouping == "NX+SX" ~ 2,
          grouping == "WP+OV" ~ 3,
          grouping == "NP+SP" ~ 4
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
      # is WX = NX+SX?
      ggplot2::geom_rect(
        aes(
          xmin = 0,
          xmax = pmax(`NX+SX`, WX),
          ymin = 3 - 0.5,
          ymax = 4 + 0.5
        ),
        col = "blue",
        linewidth = 2,
        fill = "transparent",
        data = filter(ace_bygrouping_wide, abs(WX - `NX+SX`) > WX * tolerance),
        inherit.aes = FALSE
      ) +
      # is WX = WP + OV?
      ggplot2::geom_rect(
        aes(xmin = 0, xmax = pmax(`WP+OV`, WX), ymin = 2 - 0.5, ymax = 4 + 0.5),
        col = "yellow",
        linewidth = 2,
        fill = "transparent",
        data = filter(ace_bygrouping_wide, abs(WX - `WP+OV`) > WX * tolerance),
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


ace_byspp_byfleet <- function(
  year,
  primary_path,
  tolerance_percent = 0.01,
  tolerance_mt = 1
) {
  # WX = NX + SX
  # WX = WP + OV
  # NP + SP >= WX
  group_levels <- c("WX", "NX+SX", "WP+OV", "NP+SP")

  flag_rect <- function(data, other, ymin) {
    ggplot2::geom_rect(
      ggplot2::aes(
        xmin = 0,
        xmax = pmax(.data[[other]], WX),
        ymax = 4.5,
        ymin = ymin - 0.5
      ),
      data = dplyr::filter(
        data,
        abs(WX - .data[[other]]) > ((WX * tolerance_percent) + tolerance_mt)
      ),
      colour = "red",
      linewidth = 2,
      fill = "transparent",
      inherit.aes = FALSE
    )
  }

  ace_plot <- function(df) {
    ace_summary <- df |>
      tidyr::pivot_longer(c(retain_mt, discard_mt)) |>
      dplyr::filter(sum(value) > 0, .by = sp_code) |>
      dplyr::mutate(
        ocean_code = factor(ocean_code),
        name = factor(name, levels = c("retain_mt", "discard_mt")),
        sp_code = forcats::fct_reorder(
          sp_code,
          value,
          .fun = sum,
          .desc = TRUE
        ),
        stack_order = as.integer(interaction(ocean_code, name))
      )

    ace_wide <- ace_summary |>
      dplyr::summarise(sum_mt = sum(value), .by = c(sp_code, grouping)) |>
      tidyr::pivot_wider(names_from = grouping, values_from = sum_mt)

    ace_summary |>
      ggplot2::ggplot(ggplot2::aes(
        y = forcats::fct_reorder(grouping, -grouping_order),
        x = value,
        fill = ocean_code,
        alpha = name,
        group = stack_order
      )) +
      ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE)) +
      flag_rect(ace_wide, "NX+SX", 3) + # is WX = NX+SX?
      flag_rect(ace_wide, "WP+OV", 2) + # is WX = WP+OV?
      ggplot2::facet_wrap(~sp_code, scales = "free_x", ncol = 4) +
      ggplot2::scale_alpha_manual(values = c(retain_mt = 1, discard_mt = 0.3)) +
      ggplot2::scale_x_continuous(
        labels = scales::label_number(scale_cut = scales::cut_short_scale())
      ) +
      ggplot2::labs(x = "Catch (mt)", y = NULL, alpha = NULL, fill = NULL) +
      ggplot2::theme_bw(11) +
      ggplot2::theme(
        strip.text = ggplot2::element_text(size = 9),
        legend.position = "bottom"
      )
  }

  read_dataset(year = year, type = "ace") |>
    dplyr::mutate(
      grouping = dplyr::case_when(
        ocean_code %in% c("NP", "SP") ~ "NP+SP",
        ocean_code %in% c("WP", "OV") ~ "WP+OV",
        ocean_code %in% c("NX", "SX") ~ "NX+SX",
        .default = ocean_code
      ),
      grouping_order = match(grouping, group_levels)
    ) |>
    dplyr::group_nest(gear = gear_code, fleet = fleet_code) |>
    purrr::pwalk(\(gear, fleet, data) {
      ggplot2::ggsave(
        filename = file.path(
          primary_path,
          glue::glue("ace_{gear}__{fleet}.png")
        ),
        plot = ace_plot(data),
        height = 10,
        width = 12
      )
    })
}
