create_typo_ts_plot <- function(
  n_prov_destiny = NULL,
  shapefile_path = NULL,
  benchmark_years = seq(1860, 2020, by = 20),
  ncols = NULL,
  out_dir = NULL
) {
  if (!is.null(shapefile_path)) {
    shapefile_path <- .provinces_shapefile(shapefile_path)
  }
  rlang::check_installed(
    c("sf", "ggplot2", "ggpattern", "patchwork"),
    "to draw the Spanish typologies time-series plot."
  )
  if (is.null(shapefile_path)) {
    shapefile_path <- .provinces_shapefile(NULL)
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }

  livestock_prod_ygps <- whep_read_file("stock_prod_ygps")
  npp_ygpit <- whep_read_file("npp_ygpit")

  lu_mapping <- tibble::tribble(
    ~Animal_class,   ~LU_head,
    "Dairy_cows", 1, "Cattle", 0.8, "Sheep_goats", 0.1, "Equines", 0.8,
    "Pigs", 0.3, "Hogs", 0.5, "Broilers", 0.007, "Hens", 0.014,
    "Other_birds", 0.03, "Turkeys", 0.03, "Ducks", 0.01, "Geese", 0.02,
    "Ostriches", 0.35, "Small_birds", 0.001, "Rabbits", 0.02, "Bees", 0.01
  )

  livestockcat_to_class <- tibble::tribble(
    ~Livestock_cat, ~Animal_class,
    "Cattle_milk", "Dairy_cows",
    "Cattle_meat", "Cattle",
    "Sheep", "Sheep_goats",
    "Goats", "Sheep_goats",
    "Donkeys_mules", "Equines",
    "Horses", "Equines",
    "Pigs", "Pigs",
    "Hogs", "Hogs",
    "Poultry", "Hens",
    "Rabbits", "Rabbits",
    "Bees", "Bees"
  )

  lu_df <- .calculate_lu_total(
    livestock_prod_ygps,
    livestockcat_to_class,
    lu_mapping
  )

  area_df <- npp_ygpit |>
    dplyr::group_by(Year, Province_name) |>
    dplyr::summarise(Area_ha = sum(Area_ygpit_ha), .groups = "drop")

  livestock_density_df <- lu_df |>
    dplyr::left_join(area_df, by = c("Year", "Province_name")) |>
    dplyr::mutate(
      Area_ha = dplyr::na_if(Area_ha, 0),
      Livestock_density = LU_total / Area_ha
    )

  productivity_df <- npp_ygpit |>
    dplyr::filter(LandUse == "Cropland") |>
    dplyr::group_by(Year, Province_name) |>
    dplyr::summarise(
      Prod_MgN_total = sum(Prod_MgN),
      Area_ha_crops = sum(Area_ygpit_ha),
      .groups = "drop"
    ) |>
    dplyr::mutate(crop_productivity = Prod_MgN_total / Area_ha_crops * 1000)

  n_agg <- n_prov_destiny |>
    dplyr::group_by(year, province_name, origin, destiny, box) |>
    dplyr::summarise(mg_n = sum(mg_n), .groups = "drop")

  indicators <- n_agg |>
    dplyr::group_by(year, province_name) |>
    dplyr::summarise(
      production_crops = sum(mg_n[origin == "Cropland"]),
      production_seminatural = sum(mg_n[
        origin == "semi_natural_agroecosystems"
      ]),
      animal_ingestion = sum(mg_n[
        destiny %in% c("livestock_mono", "livestock_rum")
      ]),
      # pop_consumption is deliberately edible-basis only (unlike
      # production_total below): it represents what the population actually
      # eats, matching {CROPS_TO_POP}/{LIVESTOCK_TO_HUMAN} in the GRAFS plot,
      # not total field/system throughput.
      pop_consumption = sum(mg_n[destiny == "population_food"]),
      production_total = sum(mg_n[
        origin %in%
          c("Cropland", "Livestock", "semi_natural_agroecosystems") &
          destiny %in%
            c(
              "population_food",
              "population_food_inedible",
              "population_other_uses",
              "livestock_mono",
              "livestock_rum",
              "aquaculture",
              "export"
            )
      ]),
      imported_feed_share = sum(mg_n[
        origin == "Outside" &
          destiny %in% c("livestock_mono", "livestock_rum")
      ]) /
        sum(mg_n[
          origin %in%
            c("Cropland", "semi_natural_agroecosystems", "Outside") &
            destiny %in% c("livestock_mono", "livestock_rum")
        ]),
      local_feed_share = sum(mg_n[
        origin %in%
          c("Cropland", "semi_natural_agroecosystems") &
          destiny %in% c("livestock_mono", "livestock_rum")
      ]) /
        sum(mg_n[
          origin %in%
            c("Cropland", "semi_natural_agroecosystems", "Outside") &
            destiny %in% c("livestock_mono", "livestock_rum")
        ]),
      feed_from_seminatural_share = sum(mg_n[
        origin == "semi_natural_agroecosystems" &
          destiny %in% c("livestock_mono", "livestock_rum")
      ]) /
        sum(mg_n[
          origin %in%
            c("Cropland", "semi_natural_agroecosystems", "Outside") &
            destiny %in% c("livestock_mono", "livestock_rum")
        ]),
      Manure_share = sum(mg_n[
        origin == "Livestock" &
          destiny %in% c("Cropland", "semi_natural_agroecosystems")
      ]) /
        sum(mg_n[
          origin %in%
            c("Livestock", "Synthetic", "Fixation", "Deposition") &
            destiny %in% c("Cropland", "semi_natural_agroecosystems")
        ]),
      synthetic_share = sum(mg_n[
        origin == "Synthetic" & destiny == "Cropland"
      ]) /
        sum(mg_n[
          origin %in%
            c("Synthetic", "Livestock", "Fixation", "Deposition", "People") &
            destiny == "Cropland"
        ]),
      .groups = "drop"
    ) |>
    tidyr::replace_na(list(
      imported_feed_share = 0,
      local_feed_share = 0,
      feed_from_seminatural_share = 0,
      Manure_share = 0,
      synthetic_share = 0
    ))

  indicators <- indicators |>
    dplyr::left_join(
      livestock_density_df,
      by = c("year" = "Year", "province_name" = "Province_name")
    ) |>
    dplyr::left_join(
      productivity_df,
      by = c("year" = "Year", "province_name" = "Province_name")
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::where(is.numeric),
      ~ tidyr::replace_na(., 0)
    ))

  indicators <- indicators |>
    .classify_typology_base(.typology_thresholds()) |>
    dplyr::mutate(
      Typology = dplyr::case_when(
        pop_consumption > production_total ~ "Urban systems",
        TRUE ~ Typology_base
      )
    )

  sf_provinces <- .read_spain_provinces(shapefile_path) |>
    .clean_spain_provinces()

  typology_colors <- .spain_typology_colors()

  typology_levels <- c(
    "Specialized cropping systems (intensive)",
    "Specialized livestock systems (intensive)",
    "Disconnected crop-livestock systems (intensive)",
    "Connected crop-livestock systems (intensive)",
    "Semi-natural agroecosystems",
    "Specialized cropping systems (extensive)",
    "Specialized livestock systems (extensive)",
    "Disconnected crop-livestock systems (extensive)",
    "Connected crop-livestock systems (extensive)",
    "Urban systems"
  )

  if (is.null(ncols)) {
    ncols <- ceiling(sqrt(length(benchmark_years)))
  }
  n_rows <- ceiling(length(benchmark_years) / ncols)

  map_list <- list()

  for (yr in benchmark_years) {
    df_yr <- indicators |>
      dplyr::filter(year == yr) |>
      dplyr::mutate(
        pattern_type = ifelse(Typology == "Urban systems", "stripe", "none"),
        pattern_fill = "Urban systems"
      )

    typology_map <- sf_provinces |>
      dplyr::inner_join(df_yr, by = c("name_clean" = "province_name"))

    p <- ggplot2::ggplot(typology_map) +
      ggpattern::geom_sf_pattern(
        ggplot2::aes(
          fill = Typology_base,
          pattern = pattern_type,
          pattern_fill = pattern_fill
        ),
        color = "black",
        pattern_angle = 45,
        pattern_density = 0.5,
        pattern_spacing = 0.05
      ) +
      ggplot2::scale_fill_manual(
        values = typology_colors[names(typology_colors) != "Urban systems"],
        drop = TRUE
      ) +
      ggpattern::scale_pattern_fill_manual(
        values = c("Urban systems" = typology_colors["Urban systems"]),
        na.value = NA
      ) +
      ggplot2::labs(title = paste("Year", yr)) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        legend.position = "none",
        plot.title = ggplot2::element_text(size = 30, face = "bold")
      )

    map_list[[as.character(yr)]] <- p
  }

  legend_ncols <- 5
  row_height <- 2.0
  col_width <- 3.8
  n_items <- length(typology_levels)
  n_legend_rows <- ceiling(n_items / legend_ncols)

  pw <- ncols * 4.5
  ph <- n_rows * 3.5 + 4
  leg_h <- ph * 1.8 / (n_rows * 3 + 1.8)
  x_range <- legend_ncols * col_width
  y_range <- (n_legend_rows - 1) * row_height + 2.0
  sq_height_y <- 1.2
  sq_size <- sq_height_y * (leg_h / y_range) / (pw / x_range)

  legend_df <- tibble::tibble(
    Typology = typology_levels,
    Color = unname(typology_colors[typology_levels]),
    is_urban = typology_levels == "Urban systems",
    item_idx = seq_len(n_items) - 1
  )
  legend_df$Label <- stringr::str_replace(
    legend_df$Typology,
    " systems \\(",
    "\nsystems ("
  )
  legend_df$col <- legend_df$item_idx %% legend_ncols
  legend_df$row <- legend_df$item_idx %/% legend_ncols
  legend_df$sq_xmin <- legend_df$col * col_width
  legend_df$sq_xmax <- legend_df$col * col_width + sq_size
  legend_df$sq_ymin <- -legend_df$row * row_height - sq_height_y / 2
  legend_df$sq_ymax <- -legend_df$row * row_height + sq_height_y / 2
  legend_df$label_x <- legend_df$col * col_width + sq_size + 0.12
  legend_df$label_y <- -legend_df$row * row_height

  urban_row <- legend_df[legend_df$is_urban, ]
  xs <- seq(urban_row$sq_xmin, urban_row$sq_xmax, length.out = 8)
  stripe_lines <- tibble::tibble(
    x = xs,
    xend = xs,
    y = rep(urban_row$sq_ymin, 8),
    yend = rep(urban_row$sq_ymax, 8)
  )

  legend_plot <- ggplot2::ggplot(legend_df) +
    ggplot2::geom_rect(
      ggplot2::aes(
        xmin = sq_xmin,
        xmax = sq_xmax,
        ymin = sq_ymin,
        ymax = sq_ymax,
        fill = ifelse(is_urban, "white", Color)
      ),
      color = "black",
      linewidth = 0.3
    ) +
    ggplot2::geom_segment(
      data = stripe_lines,
      ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
      color = "#6A5ACD",
      linewidth = 0.28
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = label_x, y = label_y, label = Label),
      hjust = 0,
      vjust = 0.5,
      size = 9,
      lineheight = 0.9
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(
      limits = c(0, legend_ncols * col_width),
      expand = c(0.01, 0)
    ) +
    ggplot2::scale_y_continuous(
      limits = c(-(n_legend_rows - 1) * row_height - 1.0, 1.0),
      expand = c(0, 0)
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.margin = ggplot2::margin(5, 5, 5, 5))

  combined <- patchwork::wrap_plots(map_list, ncol = ncols)

  final_plot <- patchwork::wrap_plots(
    combined,
    legend_plot,
    ncol = 1,
    heights = c(n_rows * 3, 1.8)
  ) +
    patchwork::plot_annotation(
      title = paste0(
        "Typologies in Spain (",
        min(benchmark_years),
        "-",
        max(benchmark_years),
        ")"
      ),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(
          size = 32,
          face = "bold",
          margin = ggplot2::margin(t = 0, b = 20)
        )
      )
    )

  grid::grid.newpage()
  print(final_plot)

  plot_width <- ncols * 4.5
  plot_height <- n_rows * 3.5 + 4

  if (!is.null(out_dir)) {
    if (!dir.exists(out_dir)) {
      dir.create(out_dir, recursive = TRUE)
    }
    ggplot2::ggsave(
      filename = file.path(out_dir, "typologies_spain.png"),
      plot = final_plot,
      width = plot_width,
      height = plot_height,
      dpi = 300
    )
  }

  indicators
}
