typology_stacked_bars <- function(
  out_dir = NULL,
  n_prov_destiny = NULL,
  benchmark_years = seq(1860, 2020, by = 20)
) {
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  indicators <- create_typo_ts_plot(
    n_prov_destiny = n_prov_destiny,
    benchmark_years = benchmark_years,
    out_dir = out_dir
  )

  typologies_df <- indicators |>
    dplyr::group_by(year, province_name) |>
    dplyr::summarise(
      Typology = dplyr::first(Typology_base),
      .groups = "drop"
    )

  soil_inputs <- n_prov_destiny |>
    dplyr::filter(
      origin %in%
        c("Deposition", "Fixation", "Synthetic"),
      destiny %in% c("Cropland", "semi_natural_agroecosystems")
    )

  import_inputs <- n_prov_destiny |>
    dplyr::filter(
      origin == "Outside",
      destiny %in%
        c(
          "livestock_mono",
          "livestock_rum",
          "population_food",
          # population_food_inedible is the remainder
          # .split_food_inedible_loss() (n_prov_destiny.R) split out of
          # population_food -- it still entered the system as an import.
          "population_food_inedible",
          "population_other_uses"
        )
    )

  n_inputs <- dplyr::bind_rows(soil_inputs, import_inputs) |>
    dplyr::group_by(year, province_name) |>
    dplyr::summarise(
      Total_N_input = sum(mg_n, na.rm = TRUE),
      .groups = "drop"
    )

  df_total <- n_inputs |>
    dplyr::left_join(typologies_df, by = c("year", "province_name")) |>
    dplyr::group_by(year, Typology) |>
    dplyr::summarise(
      Total_N_input = sum(Total_N_input, na.rm = TRUE) / 1000,
      .groups = "drop"
    )

  typology_colors <- c(
    "Semi-natural agroecosystems" = "#66a61e",
    "Specialized cropping systems (intensive)" = "#F7DD5A",
    "Specialized cropping systems (extensive)" = "#FFF7C2",
    "Specialized livestock systems (intensive)" = "#b3001b",
    "Specialized livestock systems (extensive)" = "#C94F6B",
    "Connected crop-livestock systems (intensive)" = "#7A4F20",
    "Connected crop-livestock systems (extensive)" = "#AF814B",
    "Disconnected crop-livestock systems (intensive)" = "#E67E00",
    "Disconnected crop-livestock systems (extensive)" = "#F6A640"
  )

  typology_order <- c(
    "Specialized cropping systems (intensive)",
    "Specialized cropping systems (extensive)",
    "Specialized livestock systems (intensive)",
    "Specialized livestock systems (extensive)",
    "Disconnected crop-livestock systems (intensive)",
    "Disconnected crop-livestock systems (extensive)",
    "Connected crop-livestock systems (intensive)",
    "Connected crop-livestock systems (extensive)",
    "Semi-natural agroecosystems"
  )

  # Legend follows the historical trajectory (green to red), independent of
  # the stacking order of the bars.
  legend_order <- c(
    "Semi-natural agroecosystems",
    "Connected crop-livestock systems (extensive)",
    "Connected crop-livestock systems (intensive)",
    "Disconnected crop-livestock systems (extensive)",
    "Disconnected crop-livestock systems (intensive)",
    "Specialized cropping systems (extensive)",
    "Specialized cropping systems (intensive)",
    "Specialized livestock systems (extensive)",
    "Specialized livestock systems (intensive)"
  )

  df_total$Typology <- factor(
    df_total$Typology,
    levels = typology_order
  )

  year_breaks <- df_total$year |>
    unique() |>
    sort()
  year_breaks <- year_breaks[year_breaks %% 20 == 0]

  p_total <- ggplot2::ggplot(
    df_total,
    ggplot2::aes(
      x = factor(year),
      y = Total_N_input,
      fill = Typology
    )
  ) +
    ggplot2::geom_bar(stat = "identity") +
    ggplot2::scale_x_discrete(breaks = year_breaks) +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.05))
    ) +
    ggplot2::scale_fill_manual(
      values = typology_colors,
      breaks = legend_order
    ) +
    ggplot2::labs(
      title = "Total N inputs by typology",
      x = NULL,
      y = "Gg N",
      fill = "Typology"
    ) +
    ggplot2::theme_minimal() +
    .stacked_bar_theme() +
    ggplot2::theme(
      axis.text = ggplot2::element_text(size = 13),
      axis.title.y = ggplot2::element_text(size = 15),
      plot.title = ggplot2::element_text(
        size = 17,
        hjust = 0.03,
        margin = ggplot2::margin(t = 10, b = 10)
      )
    )

  df_pct <- n_inputs |>
    dplyr::left_join(typologies_df, by = c("year", "province_name")) |>
    dplyr::group_by(year, Typology) |>
    dplyr::summarise(
      Total_N_input = sum(Total_N_input, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(year) |>
    dplyr::mutate(
      Total_all = sum(Total_N_input, na.rm = TRUE),
      Percent_N_input = Total_N_input / Total_all * 100
    ) |>
    dplyr::ungroup()

  df_pct$Typology <- factor(
    df_pct$Typology,
    levels = typology_order
  )

  year_breaks_pct <- df_pct$year |>
    unique() |>
    sort()
  year_breaks_pct <- year_breaks_pct[year_breaks_pct %% 20 == 0]

  p_pct <- ggplot2::ggplot(
    df_pct,
    ggplot2::aes(
      x = factor(year),
      y = Percent_N_input,
      fill = Typology
    )
  ) +
    ggplot2::geom_bar(stat = "identity") +
    ggplot2::scale_x_discrete(breaks = year_breaks_pct) +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.05))
    ) +
    ggplot2::scale_fill_manual(
      values = typology_colors,
      breaks = legend_order
    ) +
    ggplot2::labs(
      title = "Nitrogen inputs by typology (%)",
      x = "Year",
      y = "Share of total N input (%)",
      fill = "Typology"
    ) +
    ggplot2::theme_minimal() +
    .stacked_bar_theme()

  print(p_total)
  if (!is.null(out_dir)) {
    ggplot2::ggsave(
      file.path(out_dir, "stacked_typologies_total_new.png"),
      plot = p_total,
      width = 12,
      height = 6,
      dpi = 300
    )
  }
  print(p_pct)
  if (!is.null(out_dir)) {
    ggplot2::ggsave(
      file.path(out_dir, "stacked_typologies_pct_new.png"),
      plot = p_pct,
      width = 12,
      height = 6,
      dpi = 300
    )
  }

  list(total = df_total, pct = df_pct, p_total = p_total, p_pct = p_pct)
}

typology_area_stacked_bars <- function(out_dir = NULL, n_prov_destiny = NULL) {
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  indicators <- create_typo_ts_plot(n_prov_destiny = n_prov_destiny)
  npp_ygpit <- whep_read_file("npp_ygpit")

  typologies_df <- indicators |>
    dplyr::summarise(
      Typology = dplyr::first(Typology_base),
      .by = c(year, province_name)
    )

  colors <- c(
    "Specialized cropping systems (intensive)" = "#F7DD5A",
    "Specialized cropping systems (extensive)" = "#FFF7C2",
    "Specialized livestock systems (intensive)" = "#b3001b",
    "Specialized livestock systems (extensive)" = "#C94F6B",
    "Disconnected crop-livestock systems (intensive)" = "#E67E00",
    "Disconnected crop-livestock systems (extensive)" = "#F6A640",
    "Connected crop-livestock systems (intensive)" = "#7A4F20",
    "Connected crop-livestock systems (extensive)" = "#AF814B",
    "Semi-natural agroecosystems" = "#66a61e"
  )

  df <- .build_area_totals(.sum_area_by_prov(npp_ygpit), typologies_df, colors)

  year_breaks <- df$Year |>
    unique() |>
    sort()
  year_breaks <- year_breaks[year_breaks %% 20 == 0]

  p_total <- .plot_area_stacked(
    df,
    year_breaks,
    "Mha",
    "Total area by typology",
    "Total area (Mha)",
    colors
  )
  p_pct <- .plot_area_stacked(
    df,
    year_breaks,
    "Percent_ha",
    "Land area by typology (%)",
    "Share of total area (%)",
    colors
  )

  print(p_total)
  if (!is.null(out_dir)) {
    ggplot2::ggsave(
      file.path(out_dir, "stacked_typologies_area_new.png"),
      plot = p_total,
      width = 12,
      height = 6,
      dpi = 300
    )
  }
  print(p_pct)
  if (!is.null(out_dir)) {
    ggplot2::ggsave(
      file.path(out_dir, "stacked_typologies_area_pct_new.png"),
      plot = p_pct,
      width = 12,
      height = 6,
      dpi = 300
    )
  }

  list(df = df, p_total = p_total, p_pct = p_pct)
}


.stacked_bar_theme <- function() {
  ggplot2::theme(
    axis.line = ggplot2::element_line(color = "grey70", linewidth = 0.4),
    axis.ticks = ggplot2::element_line(color = "grey70", linewidth = 0.4),
    axis.ticks.length = ggplot2::unit(3, "pt"),
    axis.text.x = ggplot2::element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      margin = ggplot2::margin(t = 1)
    )
  )
}

.sum_area_by_prov <- function(npp_ygpit, land_uses = NULL) {
  if (!is.null(land_uses)) {
    npp_ygpit <- npp_ygpit |> dplyr::filter(LandUse %in% land_uses)
  }
  npp_ygpit |>
    dplyr::summarise(
      Area_ha = sum(Area_ygpit_ha, na.rm = TRUE),
      .by = c(Year, Province_name)
    )
}

.build_area_totals <- function(area_by_prov, typologies_df, colors) {
  area_by_prov |>
    dplyr::left_join(
      typologies_df,
      by = c("Year" = "year", "Province_name" = "province_name")
    ) |>
    dplyr::mutate(Typology = factor(Typology, levels = names(colors))) |>
    dplyr::summarise(
      Total_ha = sum(Area_ha, na.rm = TRUE),
      .by = c(Year, Typology)
    ) |>
    dplyr::arrange(Year, Typology) |>
    dplyr::mutate(
      Mha = Total_ha / 1e6,
      Percent_ha = Total_ha / sum(Total_ha) * 100,
      .by = Year
    )
}

.plot_area_stacked <- function(df, year_breaks, y_var, title, y_label, colors) {
  ggplot2::ggplot(
    df,
    ggplot2::aes(x = factor(Year), y = .data[[y_var]], fill = Typology)
  ) +
    ggplot2::geom_bar(stat = "identity") +
    ggplot2::scale_x_discrete(breaks = year_breaks) +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.05))
    ) +
    ggplot2::scale_fill_manual(values = colors) +
    ggplot2::labs(title = title, x = "Year", y = y_label, fill = "Typology") +
    ggplot2::theme_minimal() +
    .stacked_bar_theme()
}
