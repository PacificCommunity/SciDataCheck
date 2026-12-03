# plot_agg <- function(year, primary_path) {
#   agg_gears <-
#     fs::dir_ls(
#       path = glue::glue("{year}/submissions/"),
#       regexp = "agg_catch"
#     ) |>
#     list.files(full.names = TRUE) |>
#     stringr::str_extract("(?<=agg_catch_)[a-zA-Z]{2}")

#   agg_plot1_single <- function(
#     gear = gear,
#     save = TRUE
#   ) {
#     p <-
#       read_dataset(year = year, type = glue::glue("agg_catch_{gear}")) |>
#       ggplot2::ggplot() +
#       {
#         if (gear == "ll") {
#           list(
#             ggplot2::aes(x = sp_n, y = sp_mt, col = as.factor(is_discarded)),
#             ggplot2::geom_point(),
#             ggplot2::labs(
#               x = "Catch (numbers)",
#               y = "Catch (mt)"
#             )
#           )
#         } else {
#           list(
#             ggplot2::aes(x = log(sp_mt), col = as.factor(is_discarded)),
#             ggplot2::geom_density(),
#             ggplot2::labs(
#               x = "Catch (mt), Log-scale"
#             )
#           )
#         }
#       } +
#       ggplot2::facet_wrap(~sp_code, scales = "free", ncol = 4) +
#       ggplot2::scale_x_continuous(
#         labels = scales::label_number(scale_cut = scales::cut_short_scale())
#       ) +
#       ggplot2::theme_bw(11) +
#       ggplot2::theme(strip.text = ggplot2::element_text(size = 9)) +
#       ggplot2::theme(legend.position = "bottom")

#     if (save) {
#       ggplot2::ggsave(
#         filename = file.path(primary_path, glue::glue("agg_catch_{gear}.png")),
#         plot = p,
#         height = 10,
#         width = 12
#       )
#     }
#   }

#   purrr::walk(agg_gears, \(g) agg_plot1_single(gear = g))
# }

read_agg_files <- function(year, gear) {
  agg_effort <- read_dataset(
    year = year,
    type = glue::glue("agg_effort_{gear}")
  )

  agg_catch <- read_dataset(
    year = year,
    type = glue::glue("agg_catch_{gear}")
  )

  agg_effort |>
    left_join(agg_catch)
}


map_agg_byfleet <- function(year, primary_path) {
  effort_cols <- c("days", "sets", "hhooks")

  # CSV column names differ from the fishextract column names
  lookup <- c(
    FLAG_CODE = "flag_code",
    FLEET_CODE = "fleet_code",
    SP_CODE = "sp_code",
    latd = "latitude",
    lond = "longitude",
    sum_catch_mt = "sp_mt",
    days = "days_n",
    sets = "sets_n"
  )

  save_plot <- \(p, type, gear, fleet) {
    ggplot2::ggsave(
      filename = file.path(
        primary_path,
        glue::glue("agg_{type}_{gear}__{fleet}.png")
      ),
      plot = p,
      height = 10,
      width = 12
    )
  }

  clean_gear <- \(gear) {
    read_agg_files(year, gear) |>
      dplyr::mutate(
        GEAR_CODE = gear,
        hhooks = if ("hundred_hooks_n" %in% names(pick(everything()))) {
          hundred_hooks_n * 100
        }
      ) |>
      dplyr::rename(dplyr::any_of(lookup)) |>
      dplyr::select(
        FLAG_CODE,
        FLEET_CODE,
        SP_CODE,
        GEAR_CODE,
        year,
        month,
        latd,
        lond,
        sum_catch_mt,
        dplyr::any_of(effort_cols)
      )
  }

  gears <- fs::dir_ls(
    glue::glue("{year}/submissions/"),
    regexp = "agg_(catch|effort)_[^/]+/[^/]+\\.csv$",
    recurse = TRUE,
    type = "file"
  ) |>
    (\(f) {
      tibble::tibble(
        path = f,
        type = stringr::str_extract(f, "agg_(catch|effort)_", group = 1),
        gear = stringr::str_extract(
          f,
          "agg_(?:catch|effort)_([^/]+)/",
          group = 1
        )
      )
    })() |>
    dplyr::filter(!startsWith(fs::path_file(path), "~$")) |>
    dplyr::filter(dplyr::n_distinct(type) == 2, .by = gear) |>
    dplyr::pull(gear) |>
    unique()

  purrr::walk(gears, \(gear) {
    clean_gear(gear) |>
      dplyr::group_nest(
        fleet = tidyr::replace_na(as.character(FLEET_CODE), "NA")
      ) |>
      purrr::pwalk(\(fleet, data) {
        save_plot(
          fishextract::plot_aggregate(
            data,
            var = "days",
            cell_size = if_else(gear == "L", 5, 1)
          ),
          "effort",
          gear,
          fleet
        )
        save_plot(
          fishextract::plot_aggregate(
            data,
            cell_size = if_else(gear == "L", 5, 1)
          ),
          "catch",
          gear,
          fleet
        )
      })
  })
}
