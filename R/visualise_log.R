read_log_files <- function(year, gear) {
  log_trip <- read_dataset(
    year = year,
    type = glue::glue("log_trip_{gear}")
  )

  log_activity <- read_dataset(
    year = year,
    type = glue::glue("log_activity_{gear}")
  )

  log_catch <- read_dataset(
    year = year,
    type = glue::glue("log_catch_{gear}")
  )

  log_trip |>
    left_join(log_activity) |>
    left_join(log_catch)
}


map_log_byfleet <- function(year, primary_path) {
  save_plot <- \(p, gear, fleet) {
    ggplot2::ggsave(
      filename = file.path(
        primary_path,
        glue::glue("log_{gear}__{fleet}.png")
      ),
      plot = p,
      height = 10,
      width = 12
    )
  }

  gears <- fs::dir_ls(
    glue::glue("{year}/submissions/"),
    regexp = "log_(trip|activity|catch)_[^/]+/[^/]+\\.csv$",
    recurse = TRUE,
    type = "file"
  ) |>
    (\(f) {
      tibble::tibble(
        path = f,
        type = stringr::str_extract(f, "log_(trip|activity|catch)_", group = 1),
        gear = stringr::str_extract(
          f,
          "log_(?:trip|activity|catch)_([^/]+)/",
          group = 1
        )
      )
    })() |>
    dplyr::filter(!startsWith(fs::path_file(path), "~$")) |>
    dplyr::filter(dplyr::n_distinct(type) == 3, .by = gear) |>
    dplyr::pull(gear) |>
    unique()

  purrr::walk(gears, \(gear) {
    read_log_files(year = year, gear = gear) |>
      dplyr::group_nest(
        fleet = tidyr::replace_na(as.character(fleet_code), "NA")
      ) |>
      purrr::pwalk(\(fleet, data) {
        # save_plot(
        #   fishextract::plot_pacific() +
        #     geom_point(
        #       aes(longitude, latitude),
        #       data = data,
        #       pch = 21,
        #       alpha = 0.2
        #     ),
        #   gear,
        #   fleet
        # )
        save_plot(
          fishextract::plot_pacific() +
            geom_path(
              aes(longitude %% 360, latitude, group = trip_id),
              data = data |> arrange(departure_datetime),
              alpha = 0.2
            ),
          gear,
          fleet
        )
      })
  })
}
