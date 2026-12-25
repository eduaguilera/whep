#' Plot four N indicators as time series per typology
#'
#' @description Creates a four-panel figure showing the temporal evolution of
#'   external N dependency, Finn Cycling Index, pollution (soil + livestock
#'   surplus per ha), and intensification (synthetic + feed imports per ha)
#'   as mean lines per typology with interquartile ribbons.
#'
#' @param finn_data Pre-computed tibble from [create_finn_indicator()].
#'   If `NULL`, computed automatically (slow).
#' @param n_prov_destiny Nitrogen flows tibble from [create_n_prov_destiny()].
#'   If `NULL`, loaded automatically.
#' @param area_df Total agricultural area per year and province (cropland
#'   plus the semi-natural land uses dehesa, high/low forest,
#'   pasture-shrubland and other -- see `.semi_natural_landuse_cats()`), with
#'   columns `year`, `province_name` and `area_ha`. If `NULL`, read from the
#'   `npp_ygpit` pin.
#' @param typo_df Typology assignment per year and province, with columns
#'   `year`, `province_name` and `Typology_base`. If `NULL`, derived from
#'   `create_typo_ts_plot()`.
#'
#' @return A patchwork ggplot object.
#' @export
#'
#' @examples
#' if (
#'   requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("patchwork", quietly = TRUE)
#' ) {
#'   # Two provinces at two dates is enough to exercise the four panels; the
#'   # real figure spans 50 provinces and 1860-2023.
#'   flows <- tibble::tribble(
#'     ~year, ~province_name, ~box, ~origin, ~destiny, ~mg_n,
#'     1960, "A", "Cropland", "Synthetic", "Cropland", 900,
#'     1960, "A", "Cropland", "Outside", "livestock_mono", 300,
#'     1960, "A", "Cropland", "Cropland", "population_food", 500,
#'     1960, "B", "Cropland", "Synthetic", "Cropland", 400,
#'     1960, "B", "Cropland", "Outside", "livestock_mono", 100,
#'     2000, "A", "Cropland", "Synthetic", "Cropland", 2600,
#'     2000, "A", "Cropland", "Outside", "livestock_mono", 1800,
#'     2000, "A", "Cropland", "Cropland", "population_food", 700,
#'     2000, "B", "Cropland", "Synthetic", "Cropland", 900,
#'     2000, "B", "Cropland", "Outside", "livestock_mono", 500
#'   )
#'   area_df <- tibble::tribble(
#'     ~year, ~province_name, ~area_ha,
#'     1960, "A", 10000,
#'     1960, "B", 8000,
#'     2000, "A", 9000,
#'     2000, "B", 7000
#'   )
#'   typo_df <- tibble::tribble(
#'     ~year, ~province_name, ~Typology_base,
#'     1960, "A", "Specialized cropping systems",
#'     1960, "B", "Semi-natural agroecosystems",
#'     2000, "A", "Specialized cropping systems",
#'     2000, "B", "Semi-natural agroecosystems"
#'   )
#'   finn_data <- tibble::tribble(
#'     ~year, ~province_name, ~finn_index,
#'     1960, "A", 0.12,
#'     1960, "B", 0.18,
#'     2000, "A", 0.07,
#'     2000, "B", 0.09
#'   )
#'   panel <- plot_typology_indicators_panel(
#'     finn_data = finn_data,
#'     n_prov_destiny = flows,
#'     area_df = area_df,
#'     typo_df = typo_df
#'   )
#' }
plot_typology_indicators_panel <- function(
  finn_data = NULL,
  n_prov_destiny = NULL,
  area_df = NULL,
  typo_df = NULL
) {
  rlang::check_installed(
    c("ggplot2", "patchwork"),
    "to draw the typology indicator panels."
  )
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  if (is.null(finn_data)) {
    finn_data <- create_finn_indicator(n_prov_destiny)
  }

  flows <- n_prov_destiny
  area_df <- area_df %||% .panel_area_df()
  typo_df <- typo_df %||% .panel_typology_df()
  colors <- .finn_typology_colors()
  periods <- c(1860, 1925, 1960, 2013)

  p_ext <- .panel_ext_dep(flows, area_df, typo_df, colors, periods)
  p_fci <- .panel_fci(finn_data, typo_df, colors, periods)
  p_pol <- .panel_pollution(flows, area_df, typo_df, colors, periods)
  p_int <- .panel_intensification(flows, area_df, typo_df, colors, periods)

  .wrap_two_by_two(list(p_ext, p_fci, p_pol, p_int))
}


#' Plot four N indicators as period comparisons per typology
#'
#' @description Creates a four-panel figure comparing external N dependency,
#'   Finn Cycling Index, pollution (soil + livestock surplus per ha), and
#'   intensification (synthetic + feed imports per ha) across four reference
#'   periods (1860-1870, 1925-1935, 1960-1970, 2013-2023), analogous to the
#'   periods panel from [plot_finn_circularity()]. Each panel facets by
#'   typology and adds a "Spain (national)" facet computed from the national
#'   GRAFS dataset ([create_n_nat_destiny()]), shown as a single black point
#'   per period since there is only one national observation per period.
#'
#' @param finn_data Pre-computed tibble from [create_finn_indicator()].
#'   If `NULL`, computed automatically (slow).
#' @param n_prov_destiny Nitrogen flows tibble from [create_n_prov_destiny()].
#'   If `NULL`, loaded automatically.
#' @param n_nat_destiny National nitrogen flows tibble from
#'   [create_n_nat_destiny()]. If `NULL`, computed automatically (slow).
#' @param panel_data Named list overriding the two frames otherwise read from
#'   pins: `area_df` -- total agricultural area (cropland plus semi-natural
#'   land uses), with columns `year`, `province_name`, `area_ha` -- and
#'   `typo_df` (`year`, `province_name`, `Typology_base`). Missing elements
#'   are loaded automatically.
#'
#' @return A patchwork ggplot object.
#' @export
#'
#' @examples
#' if (
#'   requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("patchwork", quietly = TRUE)
#' ) {
#'   # The four reference periods are 1860-1870, 1925-1935, 1960-1970 and
#'   # 2013-2023, so an example needs at least one year inside two of them.
#'   flows <- tibble::tribble(
#'     ~year, ~province_name, ~box, ~origin, ~destiny, ~mg_n,
#'     1865, "A", "Cropland", "Synthetic", "Cropland", 900,
#'     1865, "A", "Cropland", "Outside", "livestock_mono", 300,
#'     1865, "B", "Cropland", "Synthetic", "Cropland", 400,
#'     1965, "A", "Cropland", "Synthetic", "Cropland", 2600,
#'     1965, "A", "Cropland", "Outside", "livestock_mono", 1800,
#'     1965, "B", "Cropland", "Synthetic", "Cropland", 900
#'   )
#'   panel_data <- list(
#'     area_df = tibble::tribble(
#'       ~year, ~province_name, ~area_ha,
#'       1865, "A", 10000,
#'       1865, "B", 8000,
#'       1965, "A", 9000,
#'       1965, "B", 7000
#'     ),
#'     typo_df = tibble::tribble(
#'       ~year, ~province_name, ~Typology_base,
#'       1865, "A", "Specialized cropping systems",
#'       1865, "B", "Semi-natural agroecosystems",
#'       1965, "A", "Specialized cropping systems",
#'       1965, "B", "Semi-natural agroecosystems"
#'     )
#'   )
#'   finn_data <- tibble::tribble(
#'     ~year, ~province_name, ~finn_index,
#'     1865, "A", 0.12,
#'     1865, "B", 0.18,
#'     1965, "A", 0.07,
#'     1965, "B", 0.09
#'   )
#'   panel <- plot_typology_periods_panel(
#'     finn_data = finn_data,
#'     n_prov_destiny = flows,
#'     n_nat_destiny = flows,
#'     panel_data = panel_data
#'   )
#' }
plot_typology_periods_panel <- function(
  finn_data = NULL,
  n_prov_destiny = NULL,
  n_nat_destiny = NULL,
  panel_data = NULL
) {
  rlang::check_installed(
    c("ggplot2", "patchwork"),
    "to draw the typology indicator panels."
  )
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  if (is.null(finn_data)) {
    finn_data <- create_finn_indicator(n_prov_destiny)
  }
  if (is.null(n_nat_destiny)) {
    n_nat_destiny <- create_n_nat_destiny()
  }

  panel_data <- panel_data %||% list()
  flows <- n_prov_destiny
  area_df <- panel_data$area_df %||% .panel_area_df()
  typo_df <- panel_data$typo_df %||% .panel_typology_df()
  colors <- .finn_typology_colors()
  national <- .panel_national_context(n_nat_destiny, area_df)

  p_ext <- .panel_ext_dep_periods(
    flows,
    typo_df,
    colors,
    list(top_row = TRUE, national = national)
  )
  p_fci <- .panel_fci_periods(
    finn_data,
    typo_df,
    colors,
    list(top_row = TRUE, national = national)
  )
  p_pol <- .panel_pollution_periods(
    flows,
    area_df,
    typo_df,
    colors,
    list(top_row = FALSE, national = national)
  )
  p_int <- .panel_intensification_periods(
    flows,
    area_df,
    typo_df,
    colors,
    list(top_row = FALSE, national = national)
  )

  .panel_periods_cross(p_ext, p_fci, p_pol, p_int)
}


# --- Private helpers: data preparation ---------------------------------------

# Total agricultural area (cropland plus semi-natural land uses) per year
# and province -- matches the denominator of the N-productivity indicator
# (.calc_n_productivity_prov(), intens_ts_plot()) rather than cropland alone,
# so a province where semi-natural agroecosystems dominate does not get its
# per-hectare N surplus/intensification inflated by a small cropland-only
# denominator. The filter is explicit (rather than summing every LandUse row
# unfiltered) so a future npp_ygpit vintage that adds a non-agricultural
# LandUse category does not silently widen this denominator.
.panel_area_df <- function() {
  raw <- whep_read_file("npp_ygpit")
  nms <- names(raw)
  low <- tolower(nms)
  lu_col <- nms[match("landuse", low)]
  yr_col <- nms[match("year", low)]
  pr_col <- nms[match("province_name", low)]
  ar_col <- nms[match("area_ygpit_ha", low)]
  valid_lu <- c("Cropland", .semi_natural_landuse_cats())
  keep <- which(raw[[lu_col]] %in% valid_lu)
  dt <- data.table::setDT(list(
    year = raw[[yr_col]][keep],
    province_name = raw[[pr_col]][keep],
    area_ha = raw[[ar_col]][keep]
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "province_name"),
    .SDcols = "area_ha"
  ]
  if (nrow(agg) > 0L) {
    data.table::setorderv(agg, c("year", "province_name"))
  }
  .typo_dt_to_tbl(agg, raw)
}

.panel_typology_df <- function() {
  create_typo_ts_plot() |>
    dplyr::select(year, province_name, Typology_base) |>
    dplyr::mutate(
      Typology_base = stringr::str_remove(
        Typology_base,
        " \\(intensive\\)| \\(extensive\\)"
      )
    )
}

.national_area_df <- function(area_df) {
  agg <- .typo_sum_by(
    area_df,
    by_cols = "year",
    sum_cols = "area_ha"
  )
  agg[["province_name"]] <- rep.int("Spain", nrow(agg))
  whep_carry_access(agg, area_df)
}

.panel_national_context <- function(n_nat_destiny, area_df) {
  nat_flows <- n_nat_destiny
  list(
    flows = nat_flows,
    area_df = .national_area_df(area_df),
    finn = create_finn_indicator(nat_flows)
  )
}

.panel_inner_join_typo <- function(df, typo_df) {
  by_cols <- c("year", "province_name")
  x_dt <- .typo_slice_dt(df, c(by_cols, "value"))
  y_dt <- .typo_slice_dt(typo_df, c(by_cols, "Typology_base"))
  if (
    typeof(x_dt[["year"]]) != typeof(y_dt[["year"]]) &&
      is.numeric(x_dt[["year"]]) &&
      is.numeric(y_dt[["year"]])
  ) {
    data.table::set(x_dt, j = "year", value = as.double(x_dt[["year"]]))
    data.table::set(y_dt, j = "year", value = as.double(y_dt[["year"]]))
  }
  joined <- y_dt[x_dt, on = by_cols, nomatch = NULL, allow.cartesian = TRUE]
  keep <- !is.na(joined[["value"]]) & !is.na(joined[["Typology_base"]])
  joined[keep, ]
}

.panel_typo_summary <- function(df, typo_df) {
  dt <- .panel_inner_join_typo(df, typo_df)
  if (nrow(dt) == 0L) {
    empty <- tibble::tibble(
      year = df[["year"]][0L],
      Typology_base = typo_df[["Typology_base"]][0L],
      mean_val = double(0L),
      q25 = stats::setNames(double(0L), character(0L)),
      q75 = stats::setNames(double(0L), character(0L))
    )
    return(whep_carry_access(empty, df, typo_df))
  }

  data.table::set(dt, j = "value", value = as.double(dt[["value"]]))
  data.table::setorderv(dt, c("year", "Typology_base", "value"))
  grp <- dt[,
    list(n = .N, mean_val = mean(value)),
    by = c("year", "Typology_base")
  ]
  v <- dt[["value"]]
  ends <- cumsum(grp[["n"]])
  starts <- ends - grp[["n"]] + 1L
  nm1 <- grp[["n"]] - 1L
  n_grp <- nrow(grp)

  q25 <- .panel_sorted_quantile(v, starts, nm1, 0.25)
  names(q25) <- rep.int("25%", n_grp)
  q75 <- .panel_sorted_quantile(v, starts, nm1, 0.75)
  names(q75) <- rep.int("75%", n_grp)

  out <- tibble::new_tibble(
    list(
      year = grp[["year"]],
      Typology_base = grp[["Typology_base"]],
      mean_val = grp[["mean_val"]],
      q25 = q25,
      q75 = q75
    ),
    nrow = n_grp
  )
  whep_carry_access(out, df, typo_df)
}

.panel_sorted_quantile <- function(v, starts, nm1, prob) {
  h <- nm1 * prob
  lo <- as.integer(floor(h))
  hi <- as.integer(ceiling(h))
  frac <- h - lo
  v_lo <- v[starts + lo]
  v_hi <- v[starts + hi]
  diff_mask <- frac > 0 & v_hi != v_lo
  q <- v_lo
  if (any(diff_mask)) {
    f <- frac[diff_mask]
    q[diff_mask] <- (1 - f) * v_lo[diff_mask] + f * v_hi[diff_mask]
  }
  q
}

.panel_ts_plot <- function(
  summary_df,
  ylab,
  colors,
  periods,
  pct_axis = FALSE,
  ylim = NULL
) {
  p <- ggplot2::ggplot(
    summary_df,
    ggplot2::aes(
      x = year,
      y = mean_val,
      color = Typology_base,
      fill = Typology_base
    )
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = q25, ymax = q75),
      alpha = 0.12,
      color = NA
    ) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_vline(
      xintercept = periods,
      linetype = "dashed",
      color = "grey60",
      linewidth = 0.35
    ) +
    ggplot2::scale_color_manual(values = colors, name = "Typology") +
    ggplot2::scale_fill_manual(values = colors, name = "Typology") +
    ggplot2::scale_x_continuous(breaks = seq(1860, 2020, by = 20)) +
    ggplot2::labs(x = NULL, y = ylab) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))

  if (pct_axis) {
    p <- p +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent(accuracy = 1),
        limits = c(0, 1)
      )
  } else if (!is.null(ylim)) {
    p <- p + ggplot2::scale_y_continuous(limits = ylim)
  }
  p
}

.panel_periods_plot <- function(df, typo_df, colors, ylab, opts = list()) {
  opts <- utils::modifyList(
    list(pct_axis = FALSE, top_row = TRUE, spain_values = NULL, ylim = NULL),
    opts
  )
  ranges <- .fci_period_ranges()
  typo_order <- .fci_typology_order()
  if (!is.null(opts$spain_values)) {
    typo_order <- c(typo_order, "Spain (national)")
  }

  joined <- .panel_inner_join_typo(df, typo_df) |>
    tibble::as_tibble() |>
    .assign_period_label()
  p_dt <- data.table::setDT(as.list(joined)[c(
    "province_name",
    "Typology_base",
    "period_label",
    "value"
  )])
  p_agg <- p_dt[,
    lapply(.SD, mean, na.rm = TRUE),
    by = c("province_name", "Typology_base", "period_label"),
    .SDcols = "value"
  ]
  if (nrow(p_agg) > 0L) {
    data.table::setorderv(
      p_agg,
      c("province_name", "Typology_base", "period_label")
    )
  }
  province_means <- whep_carry_access(
    tibble::new_tibble(
      list(
        province_name = p_agg[["province_name"]],
        Typology_base = factor(p_agg[["Typology_base"]], levels = typo_order),
        period_label = factor(
          p_agg[["period_label"]],
          levels = ranges$period_label
        ),
        value = p_agg[["value"]]
      ),
      nrow = nrow(p_agg)
    ),
    df,
    typo_df
  )

  spain_means <- .spain_period_means(opts$spain_values, ranges, typo_order)
  .panel_periods_geom(province_means, spain_means, colors, ylab, opts)
}

# Aggregates the national indicator series to a single mean value per
# reference period, matched to the "Spain (national)" facet level so it
# lines up with the provincial typology facets.
.spain_period_means <- function(spain_values, ranges, typo_order) {
  if (is.null(spain_values)) {
    return(NULL)
  }
  spain_values |>
    dplyr::filter(!is.na(value)) |>
    .assign_period_label() |>
    dplyr::group_by(period_label) |>
    dplyr::summarise(value = mean(value, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      period_label = factor(period_label, levels = ranges$period_label),
      Typology_base = factor("Spain (national)", levels = typo_order)
    )
}

.panel_periods_geom <- function(
  province_means,
  spain_means,
  colors,
  ylab,
  opts
) {
  has_facet_data <- nrow(province_means) > 0L ||
    (!is.null(spain_means) && nrow(spain_means) > 0L)

  p <- ggplot2::ggplot(
    province_means,
    ggplot2::aes(x = period_label, y = value, color = Typology_base)
  ) +
    ggplot2::geom_boxplot(
      fill = NA,
      outlier.shape = NA,
      linewidth = 0.5
    ) +
    ggplot2::geom_jitter(width = 0.15, size = 1.2, alpha = 0.55) +
    ggplot2::facet_wrap(
      ~Typology_base,
      nrow = 1,
      drop = has_facet_data,
      labeller = ggplot2::label_wrap_gen(width = 18)
    ) +
    ggplot2::scale_color_manual(values = colors, limits = names(colors)) +
    ggplot2::labs(x = NULL, y = ylab) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "none",
      strip.text = ggplot2::element_text(
        size = 9,
        margin = ggplot2::margin(t = 4, b = 4)
      ),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      plot.margin = ggplot2::margin(t = 8, r = 4, b = 4, l = 4)
    )

  if (!is.null(spain_means)) {
    p <- p +
      ggplot2::geom_point(
        data = spain_means,
        mapping = ggplot2::aes(x = period_label, y = value),
        inherit.aes = FALSE,
        color = "black",
        shape = 18,
        size = 3
      )
  }

  if (opts$pct_axis) {
    p <- p +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent(accuracy = 1),
        limits = c(0, 1)
      )
  } else if (!is.null(opts$ylim)) {
    p <- p + ggplot2::scale_y_continuous(limits = opts$ylim)
  }
  .panel_periods_row_theme(p, opts$top_row)
}

# Top-row panels keep the typology strip and drop the x-axis (period)
# labels; bottom-row panels do the opposite. This avoids repeating the
# same typology names and period labels in all four combined panels.
.panel_periods_row_theme <- function(p, top_row) {
  if (top_row) {
    p +
      ggplot2::theme(
        axis.text.x = ggplot2::element_blank(),
        axis.ticks.x = ggplot2::element_blank()
      )
  } else {
    p +
      ggplot2::theme(
        strip.text = ggplot2::element_blank(),
        strip.background = ggplot2::element_blank()
      )
  }
}

.panel_divider <- function() {
  ggplot2::ggplot() +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "grey40", color = NA)
    )
}

# Composes four ggplots into a 2x2 grid with a shared bottom legend.
#
# Deliberately avoids patchwork's `+`, `/` and `&` operators on plain ggplot
# objects: those are exported methods that only take effect once patchwork is
# *attached*, so `p_a + p_b` fails with "Can't add `p_b` to a <ggplot> object"
# for anyone who has not run library(patchwork). patchwork is a Suggests, and
# whep never attaches it. wrap_plots() is a plain namespaced call, and the
# per-panel theme is applied with ggplot2's own `+`.
.wrap_two_by_two <- function(panels) {
  panels |>
    purrr::map(~ .x + ggplot2::theme(legend.position = "bottom")) |>
    patchwork::wrap_plots(nrow = 2, guides = "collect") +
    patchwork::plot_annotation(caption = .typology_facet_caption())
}

.panel_periods_cross <- function(p_tl, p_tr, p_bl, p_br) {
  divider <- .panel_divider()
  design <- "
    AAAVBBB
    AAAVBBB
    AAAVBBB
    LLLVRRR
    CCCVDDD
    CCCVDDD
    CCCVDDD
  "
  patchwork::wrap_plots(
    A = p_tl,
    B = p_tr,
    C = p_bl,
    D = p_br,
    V = divider,
    L = divider,
    R = divider,
    design = design,
    widths = c(1, 1, 1, 0.015, 1, 1, 1),
    heights = c(1, 1, 1, 0.015, 1, 1, 1)
  ) +
    patchwork::plot_annotation(caption = .typology_facet_caption())
}

# Each facet is the province-year's dominant typology, from the
# .classify_typology_base() decision tree in typologies_spain.R.
.typology_facet_caption <- function() {
  "Facets show each province-year's dominant typology."
}


# --- Private helpers: indicator computation ----------------------------------

# population_food_inedible is the remainder .split_food_inedible_loss()
# (n_prov_destiny.R) split out of population_food; it left the producing
# system exactly like the edible fraction did, so every destiny list below
# that includes population_food includes it too.
.ext_dep_values <- function(flows) {
  orig <- flows[["origin"]]
  dest <- flows[["destiny"]]
  d_land <- dest %in% c("Cropland", "semi_natural_agroecosystems")
  d_use <- dest %in%
    c(
      "livestock_rum",
      "livestock_mono",
      "population_food",
      "population_food_inedible",
      "population_other_uses"
    )
  is_ext <- (orig %in% c("Synthetic", "Fixation", "Deposition") & d_land) |
    (!is.na(orig) & orig == "Outside" & d_use)
  is_int <- (orig %in% c("Livestock", "People") & d_land) |
    (orig %in% c("Cropland", "semi_natural_agroecosystems") & d_use)

  keep <- which(is_ext | is_int)
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      year = double(0L),
      province_name = flows[["province_name"]][0L],
      ext_mg = double(0L),
      int_mg = double(0L),
      value = double(0L)
    )
    return(whep_carry_access(empty, flows))
  }

  mgn <- as.double(flows[["mg_n"]][keep])
  ke <- is_ext[keep]
  ki <- is_int[keep]
  dt <- data.table::setDT(list(
    year = flows[["year"]][keep],
    province_name = flows[["province_name"]][keep],
    ext_mg = data.table::fifelse(ke, mgn, NA_real_),
    int_mg = data.table::fifelse(ki, mgn, NA_real_),
    n_ext = as.integer(ke)
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("year", "province_name"),
    .SDcols = c("ext_mg", "int_mg", "n_ext")
  ]
  val <- agg[["ext_mg"]] / (agg[["ext_mg"]] + agg[["int_mg"]])
  ok <- is.finite(val)
  agg <- agg[ok, ]
  val <- val[ok]
  if (nrow(agg) > 0L) {
    data.table::set(
      agg,
      j = "int_only",
      value = as.integer(agg[["n_ext"]] == 0L)
    )
    data.table::set(agg, j = "value", value = val)
    data.table::setorderv(agg, c("int_only", "year", "province_name"))
  } else {
    data.table::set(agg, j = "value", value = double(0L))
  }
  out <- tibble::new_tibble(
    list(
      year = as.numeric(agg[["year"]]),
      province_name = agg[["province_name"]],
      ext_mg = agg[["ext_mg"]],
      int_mg = agg[["int_mg"]],
      value = agg[["value"]]
    ),
    nrow = nrow(agg)
  )
  whep_carry_access(out, flows)
}

.panel_ext_dep <- function(flows, area_df, typo_df, colors, periods) {
  summary_df <- .panel_typo_summary(.ext_dep_values(flows), typo_df)
  .panel_ts_plot(
    summary_df,
    "External N dependency",
    colors,
    periods,
    pct_axis = TRUE
  )
}

.panel_ext_dep_periods <- function(flows, typo_df, colors, opts = list()) {
  opts <- utils::modifyList(list(top_row = TRUE, national = NULL), opts)
  spain_values <- if (is.null(opts$national)) {
    NULL
  } else {
    .ext_dep_values(opts$national$flows)
  }
  .panel_periods_plot(
    .ext_dep_values(flows),
    typo_df,
    colors,
    "External N dependency",
    list(pct_axis = TRUE, top_row = opts$top_row, spain_values = spain_values)
  )
}

.fci_values <- function(finn_data) {
  finn_data |>
    dplyr::mutate(year = as.numeric(year), value = finn_index)
}

.panel_fci <- function(finn_data, typo_df, colors, periods) {
  summary_df <- .panel_typo_summary(.fci_values(finn_data), typo_df)
  .panel_ts_plot(summary_df, "Finn Cycling Index", colors, periods)
}

.panel_fci_periods <- function(finn_data, typo_df, colors, opts = list()) {
  opts <- utils::modifyList(list(top_row = TRUE, national = NULL), opts)
  spain_values <- if (is.null(opts$national)) {
    NULL
  } else {
    .fci_values(opts$national$finn)
  }
  .panel_periods_plot(
    .fci_values(finn_data),
    typo_df,
    colors,
    "Finn Cycling Index",
    list(top_row = opts$top_row, spain_values = spain_values)
  )
}

.pollution_values <- function(flows, area_df) {
  orig <- flows[["origin"]]
  dest <- flows[["destiny"]]

  is_si <- orig %in%
    c("Synthetic", "Fixation", "Deposition", "Livestock", "People") &
    !is.na(dest) &
    dest == "Cropland"
  is_so <- !is.na(orig) &
    orig == "Cropland" &
    dest %in%
      c(
        "population_food",
        "population_food_inedible",
        "population_other_uses",
        "livestock_rum",
        "livestock_mono",
        "export"
      )
  is_li <- dest %in%
    c("livestock_rum", "livestock_mono") &
    !is.na(orig) &
    orig != "Livestock"
  is_lo <- !is.na(orig) &
    orig == "Livestock" &
    dest %in%
      c(
        "Cropland",
        "semi_natural_agroecosystems",
        "population_food",
        "population_food_inedible",
        "population_other_uses",
        "export"
      )

  keep <- which(is_si | is_so | is_li | is_lo)
  if (length(keep) > 0L) {
    mgn <- as.double(flows[["mg_n"]][keep])
    k_si <- is_si[keep]
    k_so <- is_so[keep]
    k_li <- is_li[keep]
    k_lo <- is_lo[keep]
    f_dt <- data.table::setDT(list(
      year = flows[["year"]][keep],
      province_name = flows[["province_name"]][keep],
      soil_in = data.table::fifelse(k_si, mgn, NA_real_),
      soil_out = data.table::fifelse(k_so, mgn, NA_real_),
      lv_in = data.table::fifelse(k_li, mgn, NA_real_),
      lv_out = data.table::fifelse(k_lo, mgn, NA_real_),
      n_si = as.integer(k_si),
      n_so = as.integer(k_so),
      n_li = as.integer(k_li),
      n_lo = as.integer(k_lo)
    ))
    f_agg <- f_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("year", "province_name"),
      .SDcols = c(
        "soil_in",
        "soil_out",
        "lv_in",
        "lv_out",
        "n_si",
        "n_so",
        "n_li",
        "n_lo"
      )
    ]
    prio <- data.table::fcase(
      f_agg[["n_si"]] > 0L ,
      1L                   ,
      f_agg[["n_so"]] > 0L ,
      2L                   ,
      f_agg[["n_li"]] > 0L ,
      3L                   ,
      default = 4L
    )
    data.table::set(f_agg, j = "prio", value = prio)
  } else {
    f_agg <- data.table::data.table(
      year = flows[["year"]][0L],
      province_name = flows[["province_name"]][0L],
      soil_in = double(0L),
      soil_out = double(0L),
      lv_in = double(0L),
      lv_out = double(0L),
      prio = integer(0L)
    )
  }

  a_dt <- .typo_slice_dt(area_df, c("year", "province_name", "area_ha"))
  data.table::set(a_dt, j = "area_ord", value = seq_len(nrow(a_dt)))
  f_join <- f_agg[,
    c(
      "year",
      "province_name",
      "soil_in",
      "soil_out",
      "lv_in",
      "lv_out",
      "prio"
    ),
    with = FALSE
  ]
  merged <- .typo_dt_left_join(a_dt, f_join, c("year", "province_name"))

  for (col in c("soil_in", "soil_out", "lv_in", "lv_out")) {
    v <- merged[[col]]
    na_m <- is.na(v)
    if (any(na_m)) {
      v[na_m] <- 0
      data.table::set(merged, j = col, value = v)
    }
  }
  pr <- merged[["prio"]]
  pr[is.na(pr)] <- 5L
  data.table::set(merged, j = "prio", value = pr)

  surplus_mg <- (merged[["soil_in"]] - merged[["soil_out"]]) +
    (merged[["lv_in"]] - merged[["lv_out"]])
  val <- surplus_mg * 1000 / merged[["area_ha"]]
  ok <- is.finite(val)
  merged <- merged[ok, ]
  surplus_mg <- surplus_mg[ok]
  val <- val[ok]

  if (nrow(merged) > 0L) {
    data.table::set(merged, j = "surplus_mg", value = surplus_mg)
    data.table::set(merged, j = "value", value = val)
    is_flow <- merged[["prio"]] < 5L
    data.table::set(
      merged,
      j = "ord_yr",
      value = data.table::fifelse(is_flow, as.double(merged[["year"]]), 0)
    )
    data.table::set(
      merged,
      j = "ord_pr",
      value = data.table::fifelse(is_flow, merged[["province_name"]], "")
    )
    data.table::setorderv(
      merged,
      c("prio", "ord_yr", "ord_pr", "area_ord")
    )
  } else {
    data.table::set(merged, j = "surplus_mg", value = double(0L))
    data.table::set(merged, j = "value", value = double(0L))
  }

  out <- tibble::new_tibble(
    list(
      year = as.numeric(merged[["year"]]),
      province_name = merged[["province_name"]],
      soil_in = merged[["soil_in"]],
      soil_out = merged[["soil_out"]],
      lv_in = merged[["lv_in"]],
      lv_out = merged[["lv_out"]],
      area_ha = merged[["area_ha"]],
      surplus_mg = merged[["surplus_mg"]],
      value = merged[["value"]]
    ),
    nrow = nrow(merged)
  )
  whep_carry_access(out, flows, area_df)
}

.panel_pollution <- function(flows, area_df, typo_df, colors, periods) {
  summary_df <- .panel_typo_summary(
    .pollution_values(flows, area_df),
    typo_df
  )
  .panel_ts_plot(
    summary_df,
    "N surplus (kg N / ha)",
    colors,
    periods,
    ylim = c(0, 60)
  )
}

.panel_pollution_periods <- function(
  flows,
  area_df,
  typo_df,
  colors,
  opts = list()
) {
  opts <- utils::modifyList(list(top_row = TRUE, national = NULL), opts)
  spain_values <- if (is.null(opts$national)) {
    NULL
  } else {
    .pollution_values(opts$national$flows, opts$national$area_df)
  }
  .panel_periods_plot(
    .pollution_values(flows, area_df),
    typo_df,
    colors,
    "N surplus (kg N / ha)",
    list(
      top_row = opts$top_row,
      spain_values = spain_values,
      ylim = c(0, 60)
    )
  )
}

.intensification_values <- function(flows, area_df) {
  orig <- flows[["origin"]]
  dest <- flows[["destiny"]]
  keep <- which(
    (!is.na(orig) &
      orig == "Synthetic" &
      dest %in% c("Cropland", "semi_natural_agroecosystems")) |
      (!is.na(orig) &
        orig == "Outside" &
        dest %in% c("livestock_rum", "livestock_mono"))
  )
  by_cols <- c("year", "province_name")
  dt <- .typo_slice_dt(flows, c(by_cols, "mg_n"), keep = keep)
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = by_cols,
    .SDcols = "mg_n"
  ]
  data.table::setnames(agg, "mg_n", "intens_mg")
  if (nrow(agg) > 0L) {
    data.table::setorderv(agg, by_cols)
  }
  a_dt <- .typo_slice_dt(area_df, c(by_cols, "area_ha"))
  joined <- .typo_dt_left_join(agg, a_dt, by_cols)
  val <- joined[["intens_mg"]] * 1000 / joined[["area_ha"]]
  ok <- is.finite(val)
  joined <- joined[ok, ]
  out <- tibble::new_tibble(
    list(
      year = as.numeric(joined[["year"]]),
      province_name = joined[["province_name"]],
      intens_mg = joined[["intens_mg"]],
      area_ha = joined[["area_ha"]],
      value = val[ok]
    ),
    nrow = nrow(joined)
  )
  whep_carry_access(out, flows, area_df)
}

.panel_intensification <- function(flows, area_df, typo_df, colors, periods) {
  summary_df <- .panel_typo_summary(
    .intensification_values(flows, area_df),
    typo_df
  )
  .panel_ts_plot(
    summary_df,
    "Synthetic + feed imports (kg N / ha)",
    colors,
    periods,
    ylim = c(0, 60)
  )
}

.panel_intensification_periods <- function(
  flows,
  area_df,
  typo_df,
  colors,
  opts = list()
) {
  opts <- utils::modifyList(list(top_row = TRUE, national = NULL), opts)
  spain_values <- if (is.null(opts$national)) {
    NULL
  } else {
    .intensification_values(opts$national$flows, opts$national$area_df)
  }
  .panel_periods_plot(
    .intensification_values(flows, area_df),
    typo_df,
    colors,
    "Synthetic + feed imports (kg N / ha)",
    list(
      top_row = opts$top_row,
      spain_values = spain_values,
      ylim = c(0, 60)
    )
  )
}
