#' Calculate Finn Cycling Index for each province and year
#'
#' @description Calculates the Finn Cycling Index (FCI) for the GRAFS nitrogen
#'   flow network following Finn (1976) and Allesina & Ulanowicz (2004). The
#'   index measures the fraction of total system throughput that is cycled
#'   through internal compartments (Cropland, semi-natural agroecosystems,
#'   Livestock, and People).
#'
#' @param n_prov_destiny Nitrogen flows tibble from [create_n_prov_destiny()].
#'   If `NULL`, loaded automatically.
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A tibble with columns `year`, `province_name`, and `finn_index`.
#' @export
#'
#' @examples
#' create_finn_indicator(example = TRUE)
create_finn_indicator <- function(n_prov_destiny = NULL, example = FALSE) {
  if (example) {
    return(.example_finn_indicator())
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  .finn_validate_input(n_prov_destiny)

  mapping <- .finn_mapping()
  .finn_compute_all(n_prov_destiny, mapping)
}


#' Plot Finn Cycling Index evolution and period comparison
#'
#' @description Creates three panels: (a) temporal evolution of mean FCI per
#'   typology with interquartile ribbon; (b) FCI distribution at four key
#'   periods as boxplots; (c) net change in mean FCI from first to last period.
#'
#' @param periods Integer vector of years to mark as dashed reference lines
#'   on the `evolution` panel. The `periods` and `change` panels always
#'   compare the four fixed historical eras (1860-1870, 1925-1935,
#'   1960-1970, 2013-2023) regardless of this argument.
#' @param finn_data Pre-computed tibble from [create_finn_indicator()].
#'   If `NULL`, computed automatically (slow).
#' @param n_prov_destiny Passed to [create_finn_indicator()] when
#'   `finn_data` is `NULL`.
#' @param typologies Typology assignment per year and province, with columns
#'   `year`, `province_name` and `Typology_base`. If `NULL`, derived from
#'   `create_typo_ts_plot()`.
#'
#' @return A named list with ggplot objects `evolution`, `periods`, `change`.
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   # `periods` must name years present in the data.
#'   finn_data <- tibble::tribble(
#'     ~year, ~province_name, ~finn_index,
#'     1960, "A", 0.12,
#'     1960, "B", 0.18,
#'     2000, "A", 0.07,
#'     2000, "B", 0.09
#'   )
#'   typologies <- tibble::tribble(
#'     ~year, ~province_name, ~Typology_base,
#'     1960, "A", "Specialized cropping systems (intensive)",
#'     1960, "B", "Semi-natural agroecosystems",
#'     2000, "A", "Specialized cropping systems (intensive)",
#'     2000, "B", "Semi-natural agroecosystems"
#'   )
#'   plots <- plot_finn_circularity(
#'     periods = c(1960, 2000),
#'     finn_data = finn_data,
#'     typologies = typologies
#'   )
#' }
plot_finn_circularity <- function(
  periods = c(1860, 1925, 1960, 2013),
  finn_data = NULL,
  n_prov_destiny = NULL,
  typologies = NULL
) {
  rlang::check_installed("ggplot2", "to draw the Finn Cycling Index plots.")
  if (is.null(finn_data)) {
    finn_data <- create_finn_indicator(n_prov_destiny)
  }
  typologies <- (typologies %||% create_typo_ts_plot()) |>
    dplyr::select(year, province_name, Typology_base)
  fci_df <- finn_data |>
    dplyr::mutate(year = as.numeric(year)) |>
    dplyr::inner_join(typologies, by = c("year", "province_name")) |>
    dplyr::filter(!is.na(finn_index), !is.na(Typology_base)) |>
    dplyr::mutate(
      Typology_base = stringr::str_remove(
        Typology_base,
        " \\(intensive\\)| \\(extensive\\)"
      )
    )
  list(
    evolution = .plot_fci_evolution(fci_df, periods),
    periods = .plot_fci_periods(fci_df),
    change = .plot_fci_change(fci_df)
  )
}


# --- Private helpers: FCI calculation ----------------------------------------

.finn_validate_input <- function(n_prov_destiny) {
  if (!is.data.frame(n_prov_destiny)) {
    cli::cli_abort(
      "{.arg n_prov_destiny} must be a data frame or tibble, not
       {.obj_type_friendly {n_prov_destiny}}.",
      class = "whep_finn_invalid_input"
    )
  }
  req_cols <- c("year", "province_name", "origin", "destiny", "mg_n")
  missing_cols <- req_cols[!rlang::has_name(n_prov_destiny, req_cols)]
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg n_prov_destiny} is missing required column{?s}:
       {.field {missing_cols}}.",
      class = "whep_finn_missing_cols"
    )
  }
  invisible(n_prov_destiny)
}

.finn_mapping <- function() {
  list(
    compartments = c(
      "Cropland",
      "semi_natural_agroecosystems",
      "Livestock",
      "People"
    ),
    external_inputs = c(
      "Outside",
      "Synthetic",
      "Fixation",
      "Deposition",
      "Fish",
      "Agro-industry"
    ),
    destiny_to_comp = tibble::tribble(
      ~destiny,                       ~to_comp,
      "Cropland",                     "Cropland",
      "semi_natural_agroecosystems",  "semi_natural_agroecosystems",
      "livestock_rum",                "Livestock",
      "livestock_mono",               "Livestock",
      "population_food",              "People",
      # population_food_inedible is the remainder .split_food_inedible_loss()
      # (n_prov_destiny.R) split out of population_food -- it still reached
      # the population compartment before being discarded, so it maps here
      # too.
      "population_food_inedible",     "People",
      "population_other_uses",        "People"
    )
  )
}

.finn_compute_all <- function(n_prov_destiny, mapping) {
  yr <- .subset2(n_prov_destiny, "year")
  pr <- .subset2(n_prov_destiny, "province_name")
  if (length(yr) == 0L) {
    out <- tibble::new_tibble(
      list(
        year = yr[0L],
        province_name = pr[0L],
        finn_index = numeric(0L)
      ),
      nrow = 0L
    )
    return(whep_carry_access(out, n_prov_destiny))
  }

  key_dt <- data.table::setDT(list(year = yr, province_name = pr))
  grp_keys <- unique(key_dt)
  data.table::setorderv(grp_keys, c("year", "province_name"), na.last = TRUE)
  n_g <- nrow(grp_keys)
  gid <- grp_keys[key_dt, on = c("year", "province_name"), which = TRUE]

  comps <- mapping$compartments
  n_c <- length(comps)
  n_c2 <- n_c * n_c
  dest_tbl <- mapping$destiny_to_comp
  dest_to_id <- data.table::chmatch(dest_tbl$to_comp, comps)

  orig <- as.character(.subset2(n_prov_destiny, "origin"))
  dest <- as.character(.subset2(n_prov_destiny, "destiny"))
  mgn <- as.numeric(.subset2(n_prov_destiny, "mg_n"))

  to_id <- dest_to_id[data.table::chmatch(dest, dest_tbl$destiny)]
  from_id <- data.table::chmatch(orig, comps)
  is_ext <- data.table::chmatch(orig, mapping$external_inputs, nomatch = 0L) >
    0L

  f_mat <- matrix(0, nrow = n_c2, ncol = n_g)
  z_mat <- matrix(0, nrow = n_c, ncol = n_g)

  int_ok <- !is.na(from_id) & !is.na(to_id)
  if (any(int_ok)) {
    int_dt <- data.table::setDT(list(
      gid = gid[int_ok],
      slot = from_id[int_ok] + (to_id[int_ok] - 1L) * n_c,
      mg_n = mgn[int_ok]
    ))
    int_agg <- int_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("gid", "slot"),
      .SDcols = "mg_n"
    ]
    f_mat[int_agg[["slot"]] + (int_agg[["gid"]] - 1L) * n_c2] <-
      int_agg[["mg_n"]]
  }

  ext_ok <- is_ext & !is.na(to_id)
  if (any(ext_ok)) {
    ext_dt <- data.table::setDT(list(
      gid = gid[ext_ok],
      slot = to_id[ext_ok],
      mg_n = mgn[ext_ok]
    ))
    ext_agg <- ext_dt[,
      lapply(.SD, sum, na.rm = TRUE),
      by = c("gid", "slot"),
      .SDcols = "mg_n"
    ]
    z_mat[ext_agg[["slot"]] + (ext_agg[["gid"]] - 1L) * n_c] <-
      ext_agg[["mg_n"]]
  }

  inflow <- matrix(0, nrow = n_c, ncol = n_g)
  for (j in seq_len(n_c)) {
    rows_j <- seq.int((j - 1L) * n_c + 1L, j * n_c)
    inflow[j, ] <- colSums(f_mat[rows_j, , drop = FALSE])
  }
  th_mat <- z_mat + inflow

  fci <- rep(NA_real_, n_g)
  valid <- which(colSums(!is.na(th_mat) & th_mat > 0) == n_c)
  if (length(valid) > 0L) {
    has_int <- colSums(f_mat[, valid, drop = FALSE] != 0) > 0L
    if (any(!has_int)) {
      fci[valid[!has_int]] <- 0
    }
    cyc_g <- valid[has_int]
    if (length(cyc_g) > 0L) {
      eye <- diag(n_c)
      for (g in cyc_g) {
        th_g <- th_mat[, g]
        m_g <- matrix(f_mat[, g], nrow = n_c, ncol = n_c)
        fci[[g]] <- .finn_from_struct(m_g / rep(th_g, each = n_c), th_g, eye)
      }
    }
  }

  out <- tibble::new_tibble(
    list(
      year = grp_keys[["year"]],
      province_name = grp_keys[["province_name"]],
      finn_index = fci
    ),
    nrow = n_g
  )
  whep_carry_access(out, n_prov_destiny)
}

.finn_from_struct <- function(struct_matrix, throughflow, eye) {
  tryCatch(
    {
      d <- diag(solve(eye - struct_matrix))
      if (any(d <= 0)) {
        return(NA_real_)
      }
      sum(throughflow * (1 - 1 / d)) / sum(throughflow)
    },
    error = function(e) NA_real_
  )
}

.finn_for_group <- function(df, keys, mapping) {
  comps <- mapping$compartments

  flows <- df |>
    dplyr::left_join(mapping$destiny_to_comp, by = "destiny") |>
    dplyr::mutate(
      from_comp = dplyr::if_else(origin %in% comps, origin, NA_character_)
    )

  flow_matrix <- .finn_flow_matrix(
    dplyr::filter(flows, !is.na(from_comp), !is.na(to_comp)),
    comps
  )
  z <- .finn_input_vector(
    dplyr::filter(flows, origin %in% mapping$external_inputs, !is.na(to_comp)),
    comps
  )

  tibble::tibble(
    year = keys$year,
    province_name = keys$province_name,
    finn_index = .calculate_finn(flow_matrix, z)
  )
}

# Builds an n x n flow matrix where entry [i, j] is the flow from
# compartment i to j.
.finn_flow_matrix <- function(internal_flows, compartments) {
  n <- length(compartments)
  flow_matrix <- matrix(0, n, n, dimnames = list(compartments, compartments))
  if (nrow(internal_flows) == 0) {
    return(flow_matrix)
  }

  agg <- internal_flows |>
    dplyr::group_by(from_comp, to_comp) |>
    dplyr::summarise(mg_n = sum(mg_n, na.rm = TRUE), .groups = "drop")

  # Indexed as [from, to] via an explicit row/column matrix. Computing a
  # column-major linear index by hand transposes the matrix, which silently
  # turns the colSums() in .calculate_finn() into outflow instead of inflow.
  idx <- cbind(
    match(agg$from_comp, compartments),
    match(agg$to_comp, compartments)
  )
  flow_matrix[idx] <- agg$mg_n
  flow_matrix
}

.finn_input_vector <- function(ext_flows, compartments) {
  z <- stats::setNames(rep(0, length(compartments)), compartments)
  if (nrow(ext_flows) == 0) {
    return(z)
  }

  agg <- ext_flows |>
    dplyr::group_by(to_comp) |>
    dplyr::summarise(mg_n = sum(mg_n, na.rm = TRUE), .groups = "drop")

  z[agg$to_comp] <- agg$mg_n
  z
}

# Computes the Finn Cycling Index (FCI) via the Leontief inverse, following
# Finn (1976). Throughflow per compartment is the external input plus its
# total inflow from other compartments; the structural matrix normalises
# each flow by its receiving compartment's throughflow; the Leontief
# inverse of that structural matrix gives the expected number of visits to
# each compartment per unit of throughflow. FCI is the throughflow-weighted
# share of total system throughput that cycles back to its own
# compartment rather than passing straight through.
.calculate_finn <- function(flow_matrix, z) {
  throughflow <- z + colSums(flow_matrix)
  if (any(throughflow <= 0)) {
    return(NA_real_)
  }

  struct_matrix <- sweep(flow_matrix, 2, throughflow, "/")
  n <- nrow(flow_matrix)

  tryCatch(
    {
      leontief_inv <- solve(diag(n) - struct_matrix)
      d <- diag(leontief_inv)
      if (any(d <= 0)) {
        return(NA_real_)
      }
      sum(throughflow * (1 - 1 / d)) / sum(throughflow)
    },
    error = function(e) NA_real_
  )
}


# --- Private helpers: plots --------------------------------------------------

.finn_typology_colors <- function() {
  c(
    "Semi-natural agroecosystems" = "#66a61e",
    "Specialized cropping systems" = "#F7DD5A",
    "Specialized livestock systems" = "#b3001b",
    "Connected crop-livestock systems" = "#7A4F20",
    "Disconnected crop-livestock systems" = "#E67E00"
  )
}

# Same reminder as .typology_facet_caption() (typology_panel_plot.R), for
# plots that encode Typology_base as a color/fill instead of a facet.
.typology_color_caption <- function() {
  "Colors show each province-year's dominant typology."
}

.finn_fci_summary <- function(fci_df) {
  fci_df |>
    dplyr::group_by(year, Typology_base) |>
    dplyr::summarise(
      mean_fci = mean(finn_index, na.rm = TRUE),
      q25 = stats::quantile(finn_index, 0.25, na.rm = TRUE),
      q75 = stats::quantile(finn_index, 0.75, na.rm = TRUE),
      .groups = "drop"
    )
}

.plot_fci_evolution <- function(fci_df, periods) {
  rlang::check_installed("ggplot2", "to draw the Finn Cycling Index plots.")
  colors <- .finn_typology_colors()
  summary_df <- .finn_fci_summary(fci_df)

  ggplot2::ggplot(
    summary_df,
    ggplot2::aes(
      x = year,
      y = mean_fci,
      color = Typology_base,
      fill = Typology_base
    )
  ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = q25, ymax = q75),
      alpha = 0.15,
      color = NA
    ) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_vline(
      xintercept = periods,
      linetype = "dashed",
      color = "grey50",
      linewidth = 0.4
    ) +
    ggplot2::scale_y_continuous(
      name = "Finn Cycling Index (FCI)",
      sec.axis = ggplot2::sec_axis(
        ~ . / (1 - .),
        name = "CyCt (avg. recyclings per N atom)"
      )
    ) +
    ggplot2::scale_color_manual(values = colors) +
    ggplot2::scale_fill_manual(values = colors) +
    ggplot2::scale_x_continuous(breaks = seq(1860, 2020, by = 10)) +
    ggplot2::labs(
      x = "Year",
      color = "Typology",
      fill = "Typology",
      caption = .typology_color_caption()
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
}

.fci_period_ranges <- function() {
  tibble::tribble(
    ~period_label, ~year_start, ~year_end,
    "1860-1870",   1860L,       1870L,
    "1925-1935",   1925L,       1935L,
    "1960-1970",   1960L,       1970L,
    "2013-2023",   2013L,       2023L
  )
}

.fci_typology_order <- function() {
  c(
    "Semi-natural agroecosystems",
    "Connected crop-livestock systems",
    "Disconnected crop-livestock systems",
    "Specialized cropping systems",
    "Specialized livestock systems"
  )
}

# Labels rows with a reference period ("1860-1870", ...) based on `year`,
# dropping rows outside all reference periods. Shared across period-based
# summaries and plots (here and in typology_panel_plot.R).
.assign_period_label <- function(df) {
  df |>
    dplyr::mutate(
      period_label = dplyr::case_when(
        year >= 1860 & year <= 1870 ~ "1860-1870",
        year >= 1925 & year <= 1935 ~ "1925-1935",
        year >= 1960 & year <= 1970 ~ "1960-1970",
        year >= 2013 & year <= 2023 ~ "2013-2023"
      )
    ) |>
    dplyr::filter(!is.na(period_label))
}

.plot_fci_periods <- function(fci_df) {
  rlang::check_installed("ggplot2", "to draw the Finn Cycling Index plots.")
  colors <- .finn_typology_colors()
  ranges <- .fci_period_ranges()
  typo_order <- .fci_typology_order()

  df <- fci_df |>
    dplyr::filter(!is.na(finn_index)) |>
    .assign_period_label() |>
    dplyr::mutate(
      period_label = factor(period_label, levels = ranges$period_label),
      Typology_base = factor(Typology_base, levels = typo_order)
    )

  means <- .fci_period_means(fci_df, ranges) |>
    dplyr::mutate(Typology_base = factor(Typology_base, levels = typo_order))
  has_facet_data <- nrow(df) > 0L || nrow(means) > 0L

  ggplot2::ggplot(
    df,
    ggplot2::aes(x = period_label, y = finn_index, color = Typology_base)
  ) +
    ggplot2::geom_jitter(width = 0.15, size = 1.2, alpha = 0.55) +
    ggplot2::geom_crossbar(
      data = means,
      ggplot2::aes(y = mean_fci, ymin = mean_fci, ymax = mean_fci),
      color = "black",
      width = 0.55,
      linewidth = 0.8
    ) +
    ggplot2::facet_wrap(
      ~Typology_base,
      nrow = 1,
      drop = has_facet_data,
      labeller = ggplot2::label_wrap_gen(width = 18)
    ) +
    ggplot2::scale_color_manual(values = colors) +
    ggplot2::labs(
      x = NULL,
      y = "Finn Cycling Index (FCI)",
      caption = .typology_facet_caption()
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "none",
      strip.text = ggplot2::element_text(size = 9),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
}

.plot_fci_change <- function(fci_df) {
  rlang::check_installed("ggplot2", "to draw the Finn Cycling Index plots.")
  ranges <- .fci_period_ranges()
  typo_colors <- .finn_typology_colors()
  typo_order <- .fci_typology_order()

  period_means <- .fci_period_means(fci_df, ranges)

  # complete() turns a missing period into an explicit NA row, so lag()
  # returns NA for a gap instead of reaching back further.
  with_prev <- period_means |>
    tidyr::complete(Typology_base, period_label = ranges$period_label) |>
    dplyr::mutate(
      period_label = factor(period_label, levels = ranges$period_label)
    ) |>
    dplyr::arrange(Typology_base, period_label) |>
    dplyr::group_by(Typology_base) |>
    dplyr::mutate(prev_fci = dplyr::lag(mean_fci)) |>
    dplyr::ungroup() |>
    dplyr::filter(period_label != "1860-1870") |>
    dplyr::mutate(
      period_label = factor(period_label, levels = ranges$period_label[-1L]),
      change_pct = dplyr::if_else(
        is.na(mean_fci) | is.na(prev_fci) | prev_fci == 0,
        NA_real_,
        (mean_fci - prev_fci) / prev_fci * 100
      )
    )

  sort_order <- with_prev |>
    dplyr::filter(period_label == "2013-2023") |>
    dplyr::arrange(change_pct) |>
    dplyr::pull(Typology_base)

  change_df <- with_prev |>
    dplyr::mutate(
      Typology_base = factor(Typology_base, levels = sort_order)
    )
  has_facet_data <- nrow(change_df) > 0L

  ggplot2::ggplot(
    change_df,
    ggplot2::aes(
      x = change_pct,
      y = Typology_base,
      fill = Typology_base
    )
  ) +
    ggplot2::geom_col() +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.4) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = paste0(round(change_pct), "%"),
        hjust = dplyr::if_else(change_pct < 0, 1.1, -0.1)
      ),
      size = 3,
      color = "grey30"
    ) +
    ggplot2::facet_wrap(~period_label, ncol = 3, drop = has_facet_data) +
    ggplot2::scale_fill_manual(values = typo_colors) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0.2, 0.2))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      x = "Change in mean FCI vs. previous period (%)",
      y = NULL,
      caption = .typology_color_caption()
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "none")
}

.fci_period_means <- function(fci_df, ranges) {
  fci_df |>
    dplyr::filter(!is.na(finn_index)) |>
    .assign_period_label() |>
    dplyr::group_by(Typology_base, period_label) |>
    dplyr::summarise(
      mean_fci = mean(finn_index, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      period_label = factor(period_label, levels = ranges$period_label)
    )
}
