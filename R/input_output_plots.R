#' Plot national nitrogen inputs, production, and surplus for a land system.
#'
#' @description
#' Builds a stacked-area plot of Spanish national nitrogen inputs (as negative
#' values), production, residues, and surplus over time for either cropland or
#' semi-natural agroecosystems.
#'
#' @param system Character. One of `"Cropland"` or
#'   `"semi_natural_agroecosystems"`.
#' @param per_ha Logical. If `TRUE`, express nitrogen flows per hectare of the
#'   system's land area (kg N/ha) instead of national totals (Gg N). Requires
#'   remote data, so it is ignored in example mode. Default is `FALSE`.
#' @param example If `TRUE`, build the plot from a small example dataset without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A `ggplot` object.
#'
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot_input_output(example = TRUE)
#' }
plot_input_output <- function(
  system = c("Cropland", "semi_natural_agroecosystems"),
  per_ha = FALSE,
  example = FALSE
) {
  rlang::check_installed("ggplot2", "to draw the input-output plot.")
  system <- match.arg(system)
  df_system <- .load_nat_destiny_no_sea(example)
  n_balance <- .load_n_balance(example, needed = per_ha)
  .build_plot_input_output(system, per_ha, df_system, n_balance)
}

#' Plot national nitrogen inputs, production, and surplus for livestock.
#'
#' @description
#' Builds a stacked-area plot of Spanish national livestock nitrogen feed
#' inputs (as negative values), production, and surplus over time. On real
#' data feed is broken down by origin (local grass, local crops, imports) and
#' production is split into ruminant and monogastric output using the
#' `stock_prod_ygps` pin. In example mode a simpler feed-by-destiny breakdown
#' is used so the plot builds offline.
#'
#' @param per_ha Logical. If `TRUE`, express nitrogen flows per hectare of
#'   agricultural land (kg N/ha) instead of national totals (Gg N). Requires
#'   remote data, so it is ignored in example mode. Default is `FALSE`.
#' @param example If `TRUE`, build the plot from a small example dataset without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A `ggplot` object.
#'
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot_input_output_livestock(example = TRUE)
#' }
plot_input_output_livestock <- function(per_ha = FALSE, example = FALSE) {
  rlang::check_installed(
    "ggplot2",
    "to draw the livestock input-output plot."
  )
  df <- .load_nat_destiny_no_sea(example)
  if (example) {
    return(.plot_livestock_example(df))
  }
  .plot_livestock_real(df, per_ha)
}

#' Plot national nitrogen inputs and uses for the full agro-food system.
#'
#' @description
#' Builds a stacked-area plot of Spanish national nitrogen inputs (soil inputs
#' and imports, as negative values) against uses (feed, food, other uses,
#' exports) and surplus over time.
#'
#' @param per_ha Logical. If `TRUE`, express nitrogen flows per hectare of
#'   agricultural land (kg N/ha) instead of national totals (Gg N). Requires
#'   remote data, so it is ignored in example mode. Default is `FALSE`.
#' @param example If `TRUE`, build the plot from a small example dataset without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A `ggplot` object.
#'
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot_input_output_system(example = TRUE)
#' }
plot_input_output_system <- function(per_ha = FALSE, example = FALSE) {
  rlang::check_installed(
    "ggplot2",
    "to draw the agro-food system input-output plot."
  )
  df <- .load_nat_destiny_no_sea(example)
  n_balance <- .load_n_balance(example, needed = per_ha)
  .build_plot_system(df, per_ha, n_balance)
}

#' Plot cropland and semi-natural input-output panels side by side
#'
#' @description
#' Combines [plot_input_output()] for `"Cropland"` and
#' `"semi_natural_agroecosystems"` into a single two-panel figure. When
#' `per_ha = TRUE`, each panel is normalized by its own land-use area
#' (cropland area for the left panel, semi-natural agroecosystem area for
#' the right) -- unlike [plot_input_output_total_panel()], whose two panels
#' share the same total agricultural area. The y-axis label and caption
#' only mention per-hectare units when normalization actually took effect
#' (it silently falls back to national totals if the area data could not
#' be loaded), so the figure never claims a unit it did not use.
#'
#' @param per_ha Logical. If `TRUE`, express nitrogen flows per hectare of
#'   each panel's own land-use area (kg N/ha) instead of national totals
#'   (Gg N). Requires remote data, so it is ignored in example mode.
#'   Default is `FALSE`.
#' @param example If `TRUE`, build both panels from a small example dataset
#'   without downloading remote data. Default is `FALSE`.
#'
#' @return A patchwork ggplot object.
#' @export
#'
#' @examples
#' if (
#'   requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("patchwork", quietly = TRUE)
#' ) {
#'   plot_input_output_land_panel(example = TRUE)
#' }
plot_input_output_land_panel <- function(per_ha = FALSE, example = FALSE) {
  rlang::check_installed(
    c("ggplot2", "patchwork"),
    "to draw the input-output land panel."
  )
  df_system <- .load_nat_destiny_no_sea(example)
  n_balance <- .load_n_balance(example, needed = per_ha)
  p_cropland <- .build_plot_input_output(
    "Cropland",
    per_ha,
    df_system,
    n_balance
  )
  p_seminat <- .build_plot_input_output(
    "semi_natural_agroecosystems",
    per_ha,
    df_system,
    n_balance
  )
  .input_output_two_panel(
    p_cropland,
    p_seminat,
    area_labels = c("cropland", "semi-natural"),
    caption = "Each panel per hectare of its own land-use area."
  )
}

#' Plot livestock and agro-food system input-output panels side by side
#'
#' @description
#' Combines [plot_input_output_livestock()] and [plot_input_output_system()]
#' into a single two-panel figure. When `per_ha = TRUE`, both panels are
#' normalized by the same total national agricultural area -- unlike
#' [plot_input_output_land_panel()], whose two panels each use a different,
#' smaller land-use area. The y-axis label and caption only mention
#' per-hectare units when normalization actually took effect (it silently
#' falls back to national totals if the area data could not be loaded), so
#' the figure never claims a unit it did not use.
#'
#' @param per_ha Logical. If `TRUE`, express nitrogen flows per hectare of
#'   total national agricultural land (kg N/ha) instead of national totals
#'   (Gg N). Requires remote data, so it is ignored in example mode.
#'   Default is `FALSE`.
#' @param example If `TRUE`, build both panels from a small example dataset
#'   without downloading remote data. Default is `FALSE`.
#'
#' @return A patchwork ggplot object.
#' @export
#'
#' @examples
#' if (
#'   requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("patchwork", quietly = TRUE)
#' ) {
#'   plot_input_output_total_panel(example = TRUE)
#' }
plot_input_output_total_panel <- function(per_ha = FALSE, example = FALSE) {
  rlang::check_installed(
    c("ggplot2", "patchwork"),
    "to draw the input-output total-area panel."
  )
  df <- .load_nat_destiny_no_sea(example)
  n_balance <- .load_n_balance(example, needed = per_ha)
  p_livestock <- if (example) {
    .plot_livestock_example(df)
  } else {
    .plot_livestock_real(df, per_ha, n_balance = n_balance)
  }
  p_system <- .build_plot_system(df, per_ha, n_balance)
  .input_output_two_panel(
    p_livestock,
    p_system,
    area_labels = c("total agri. land", "total agri. land"),
    caption = "Both panels per hectare of total national agricultural land."
  )
}

#' Plot all four input-output panels together
#'
#' @description
#' Combines [plot_input_output()] for `"Cropland"` and
#' `"semi_natural_agroecosystems"`, [plot_input_output_livestock()], and
#' [plot_input_output_system()] into a single four-panel (2x2) figure of
#' national nitrogen totals (Gg N). There is no `per_ha` argument: per
#' hectare, the four systems do not share one area basis (Cropland and
#' semi-natural agroecosystems each use their own land-use area; Livestock
#' and the agro-food system use total agricultural area -- see
#' [plot_input_output_land_panel()] and [plot_input_output_total_panel()]),
#' so folding all four normalized panels into one grid would silently mix
#' two different denominators. Use those two functions for the per-hectare
#' view instead, kept as two separate figures for that reason.
#'
#' @param example If `TRUE`, build all four panels from a small example
#'   dataset without downloading remote data. Default is `FALSE`.
#'
#' @return A patchwork ggplot object.
#' @export
#'
#' @examples
#' if (
#'   requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("patchwork", quietly = TRUE)
#' ) {
#'   plot_input_output_four_panel(example = TRUE)
#' }
plot_input_output_four_panel <- function(example = FALSE) {
  rlang::check_installed(
    c("ggplot2", "patchwork"),
    "to draw the input-output four panel."
  )
  df <- .load_nat_destiny_no_sea(example)
  p_cropland <- .build_plot_input_output("Cropland", FALSE, df, NULL)
  p_seminat <- .build_plot_input_output(
    "semi_natural_agroecosystems",
    FALSE,
    df,
    NULL
  )
  p_livestock <- if (example) {
    .plot_livestock_example(df)
  } else {
    .plot_livestock_real(df, FALSE)
  }
  p_system <- .build_plot_system(df, FALSE, NULL)

  .input_output_four_panel_cross(p_cropland, p_seminat, p_livestock, p_system)
}

# Private helpers --------------------------------------------------------------

.load_nat_destiny <- function(example) {
  create_n_nat_destiny(example = example) |>
    .rename_destiny_pascal()
}

.load_nat_destiny_no_sea <- function(example) {
  df <- .load_nat_destiny(example)
  prov <- df[["Province_name"]]
  keep <- !is.na(prov) & prov != "Sea"
  df[keep, , drop = FALSE]
}

.build_plot_input_output <- function(system, per_ha, df_system, n_balance) {
  lu_area <- .national_area(
    n_balance,
    per_ha,
    .system_landuse(n_balance, system)
  )
  per_ha <- per_ha && !is.null(lu_area)

  inputs <- .system_inputs(df_system, system)
  outputs <- .system_production(df_system, system)
  surplus <- .surplus_from_totals(inputs, outputs, positive_only = TRUE)

  input_types <- c(
    "Synthetic_fertilizer",
    "Manure",
    "Fixation",
    "Deposition",
    "Urban"
  )
  plot_df <- .stack_plot_df(
    inputs,
    outputs,
    surplus,
    negative_types = input_types,
    type_levels = c(
      input_types,
      "Surplus",
      "Production",
      "Residues"
    ),
    per_ha = per_ha,
    lu_area = lu_area
  )

  .stacked_area_plot(
    plot_df,
    fill_values = c(
      "Synthetic_fertilizer" = "red4",
      "Manure" = "darkorange3",
      "Urban" = "darkorange4",
      "Fixation" = "olivedrab4",
      "Deposition" = "gray40",
      "Surplus" = "slategray",
      "Residues" = "goldenrod3",
      "Production" = "orange3"
    ),
    breaks = c(
      "Surplus",
      "Production",
      "Residues",
      "Urban",
      "Deposition",
      "Fixation",
      "Manure",
      "Synthetic_fertilizer"
    ),
    labels = c(
      "Surplus",
      "Production",
      "Residues",
      "Urban",
      "Deposition",
      "Fixation",
      "Manure",
      "Synthetic fertilizer"
    ),
    annotate_label = if (system == "Cropland") {
      "Cropland"
    } else {
      "Semi-natural agroecosystems"
    },
    y_lab = if (per_ha) "kg N/ha" else "Gg N"
  )
}

.build_plot_system <- function(df, per_ha, n_balance) {
  lu_area <- .national_area(n_balance, per_ha)
  per_ha <- per_ha && !is.null(lu_area)

  inputs <- .system_level_inputs(df)
  uses_core <- .system_level_uses(df)
  surplus <- .surplus_from_totals(inputs, uses_core, positive_only = TRUE)

  input_types <- c(
    "Synthetic_fertilizer",
    "Fixation",
    "Deposition",
    "Feed_import",
    "Food_import"
  )
  plot_df <- .stack_plot_df(
    inputs,
    uses_core,
    surplus,
    negative_types = input_types,
    type_levels = c(
      input_types,
      "Surplus",
      "Feed",
      "Food",
      "Other_uses",
      "Export"
    ),
    per_ha = per_ha,
    lu_area = lu_area
  )

  .stacked_area_plot(
    plot_df,
    fill_values = c(
      "Synthetic_fertilizer" = "red4",
      "Fixation" = "olivedrab4",
      "Deposition" = "gray40",
      "Feed_import" = "#1b9e77",
      "Food_import" = "darkolivegreen3",
      "Feed" = "darkorange3",
      "Food" = "darkorange4",
      "Other_uses" = "sandybrown",
      "Export" = "orange3",
      "Surplus" = "slategray"
    ),
    breaks = c(
      "Surplus",
      "Feed",
      "Food",
      "Other_uses",
      "Export",
      "Food_import",
      "Feed_import",
      "Deposition",
      "Fixation",
      "Synthetic_fertilizer"
    ),
    labels = c(
      "Surplus",
      "Feed",
      "Food",
      "Other uses",
      "Export",
      "Food import",
      "Feed import",
      "Deposition",
      "Fixation",
      "Synthetic fertilizer"
    ),
    annotate_label = "Agro-food system",
    y_lab = if (per_ha) "kg N/ha" else "Gg N"
  )
}

.io_rowsum_year <- function(yr, val, na_rm = TRUE) {
  rs <- rowsum(val, yr, reorder = TRUE, na.rm = na_rm)
  u_yr <- as.numeric(rownames(rs))
  if (is.integer(yr)) {
    u_yr <- as.integer(u_yr)
  }
  list(Year = u_yr, MgN = as.double(rs[, 1L]))
}

.io_rowsum_year_code <- function(yr, code, levels, val, na_rm = TRUE) {
  k <- length(levels)
  yr_min <- min(yr)
  yr_max <- max(yr)
  span <- yr_max - yr_min + 1
  if (
    all(yr == floor(yr)) &&
      is.finite(span) &&
      span > 0 &&
      span <= 100000
  ) {
    key <- as.integer(yr - yr_min) * k + code
    rs <- rowsum(val, key, reorder = TRUE, na.rm = na_rm)
    u_key <- as.integer(rownames(rs))
    c_idx <- ((u_key - 1L) %% k) + 1L
    y_off <- (u_key - 1L) %/% k
    u_yr <- yr_min + y_off
    if (is.integer(yr)) {
      u_yr <- as.integer(u_yr)
    }
    return(list(
      Year = u_yr,
      code = c_idx,
      label = levels[c_idx],
      MgN = as.double(rs[, 1L])
    ))
  }
  NULL
}

.system_inputs <- function(df_system, system) {
  orig_keys <- c("Deposition", "Fixation", "Livestock", "People", "Synthetic")
  type_vals <- c(
    "Deposition",
    "Fixation",
    "Manure",
    "Urban",
    "Synthetic_fertilizer"
  )
  ds <- df_system[["Destiny"]]
  og <- df_system[["Origin"]]
  o_idx <- match(og, orig_keys)
  keep <- which(!is.na(ds) & ds == system & !is.na(o_idx))
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = df_system[["Year"]][0L],
      Origin = character(0L),
      MgN = df_system[["MgN"]][0L],
      Type = character(0L)
    )
    return(whep_carry_access(empty, df_system))
  }
  yr <- df_system[["Year"]][keep]
  val <- df_system[["MgN"]][keep]
  if (is.numeric(yr) && !anyNA(yr) && is.double(val)) {
    rs <- .io_rowsum_year_code(yr, o_idx[keep], orig_keys, val, na_rm = TRUE)
    if (!is.null(rs)) {
      out <- tibble::new_tibble(
        list(
          Year = rs$Year,
          Origin = rs$label,
          MgN = rs$MgN,
          Type = type_vals[rs$code]
        ),
        nrow = length(rs$Year)
      )
      return(whep_carry_access(out, df_system))
    }
  }
  agg <- .typo_sum_by(
    df_system,
    by_cols = c("Year", "Origin"),
    sum_cols = "MgN",
    keep = keep
  )
  agg[["Type"]] <- type_vals[match(agg[["Origin"]], orig_keys)]
  whep_carry_access(agg, df_system)
}

.system_production <- function(df_system, system) {
  residue_items <- c("Straw", "Other crop residues")
  prod_dests <- c(
    "population_food",
    # The inedible remainder .split_food_inedible_loss() split out of
    # population_food (n_prov_destiny.R) still left the system as
    # production, so it belongs in this total too.
    "population_food_inedible",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "export"
  )
  og <- df_system[["Origin"]]
  ds <- df_system[["Destiny"]]
  keep <- which(!is.na(og) & og == system & ds %in% prod_dests)
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = df_system[["Year"]][0L],
      Type = character(0L),
      MgN = df_system[["MgN"]][0L]
    )
    return(whep_carry_access(empty, df_system))
  }
  yr <- df_system[["Year"]][keep]
  val <- df_system[["MgN"]][keep]
  is_res <- df_system[["Item"]][keep] %in% residue_items
  if (is.numeric(yr) && !anyNA(yr) && is.double(val)) {
    lvls <- c("Production", "Residues")
    rs <- .io_rowsum_year_code(yr, 1L + as.integer(is_res), lvls, val, TRUE)
    if (!is.null(rs)) {
      out <- tibble::new_tibble(
        list(Year = rs$Year, Type = rs$label, MgN = rs$MgN),
        nrow = length(rs$Year)
      )
      return(whep_carry_access(out, df_system))
    }
  }
  dt <- data.table::setDT(list(
    Year = yr,
    Type = data.table::fifelse(is_res, "Residues", "Production"),
    MgN = val
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Type"),
    .SDcols = "MgN"
  ]
  data.table::setorderv(agg, c("Year", "Type"))
  .typo_dt_to_tbl(agg, df_system)
}

.livestock_feed_inputs <- function(df) {
  feed_keys <- c("livestock_mono", "livestock_rum")
  feed_vals <- c("Feed_monogastric", "Feed_ruminants")
  d_idx <- match(df[["Destiny"]], feed_keys)
  keep <- which(!is.na(d_idx))
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = df[["Year"]][0L],
      Destiny = character(0L),
      MgN = df[["MgN"]][0L],
      Type = character(0L)
    )
    return(whep_carry_access(empty, df))
  }
  yr <- df[["Year"]][keep]
  val <- df[["MgN"]][keep]
  if (is.numeric(yr) && !anyNA(yr) && is.double(val)) {
    rs <- .io_rowsum_year_code(yr, d_idx[keep], feed_keys, val, na_rm = TRUE)
    if (!is.null(rs)) {
      out <- tibble::new_tibble(
        list(
          Year = rs$Year,
          Destiny = rs$label,
          MgN = rs$MgN,
          Type = feed_vals[rs$code]
        ),
        nrow = length(rs$Year)
      )
      return(whep_carry_access(out, df))
    }
  }
  agg <- .typo_sum_by(
    df,
    by_cols = c("Year", "Destiny"),
    sum_cols = "MgN",
    keep = keep
  )
  agg[["Type"]] <- feed_vals[match(agg[["Destiny"]], feed_keys)]
  whep_carry_access(agg, df)
}

.livestock_production <- function(df) {
  prod_dests <- c(
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "export",
    "livestock_rum",
    "livestock_mono"
  )
  og <- df[["Origin"]]
  ds <- df[["Destiny"]]
  keep <- which(!is.na(og) & og == "Livestock" & ds %in% prod_dests)
  yr <- df[["Year"]][keep]
  val <- df[["MgN"]][keep]
  if (length(keep) > 0L && is.numeric(yr) && !anyNA(yr) && is.double(val)) {
    rs <- .io_rowsum_year(yr, val, na_rm = TRUE)
    out <- tibble::new_tibble(
      list(
        Year = rs$Year,
        MgN = rs$MgN,
        Type = rep.int("Production", length(rs$Year))
      ),
      nrow = length(rs$Year)
    )
    return(whep_carry_access(out, df))
  }
  agg <- .typo_sum_by(df, by_cols = "Year", sum_cols = "MgN", keep = keep)
  agg[["Type"]] <- rep.int("Production", nrow(agg))
  whep_carry_access(agg, df)
}

# Manure (Livestock -> Cropland/semi_natural_agroecosystems) is a real,
# recycled livestock output, not unaccounted surplus -- the N_lv_out
# definition in the N surplus indicator already includes it. Kept separate
# from .livestock_production()/.livestock_production_split() (which cover
# only food/export/feed destinies) so both callers can add it to their own
# output total before computing Surplus as the residual.
.livestock_manure_output <- function(df) {
  og <- df[["Origin"]]
  ds <- df[["Destiny"]]
  keep <- which(
    !is.na(og) &
      og == "Livestock" &
      ds %in% c("Cropland", "semi_natural_agroecosystems")
  )
  yr <- df[["Year"]][keep]
  val <- df[["MgN"]][keep]
  if (length(keep) > 0L && is.numeric(yr) && !anyNA(yr) && is.double(val)) {
    rs <- .io_rowsum_year(yr, val, na_rm = TRUE)
    out <- tibble::new_tibble(
      list(
        Year = rs$Year,
        MgN = rs$MgN,
        Type = rep.int("Manure", length(rs$Year))
      ),
      nrow = length(rs$Year)
    )
    return(whep_carry_access(out, df))
  }
  agg <- .typo_sum_by(df, by_cols = "Year", sum_cols = "MgN", keep = keep)
  agg[["Type"]] <- rep.int("Manure", nrow(agg))
  whep_carry_access(agg, df)
}

.plot_livestock_example <- function(df) {
  inputs <- .livestock_feed_inputs(df)
  outputs <- dplyr::bind_rows(
    .livestock_production(df),
    .livestock_manure_output(df)
  )
  surplus <- .surplus_from_totals(inputs, outputs, positive_only = FALSE)

  feed_types <- c("Feed_ruminants", "Feed_monogastric")
  plot_df <- .stack_plot_df(
    inputs,
    outputs,
    surplus,
    negative_types = feed_types,
    type_levels = c(feed_types, "Surplus", "Manure", "Production")
  )

  .stacked_area_plot(
    plot_df,
    fill_values = c(
      "Feed_ruminants" = "darkolivegreen3",
      "Feed_monogastric" = "#1b9e77",
      "Surplus" = "slategray",
      "Production" = "orange3",
      "Manure" = "darkorange3"
    ),
    breaks = c(
      "Surplus",
      "Manure",
      "Production",
      "Feed_monogastric",
      "Feed_ruminants"
    ),
    labels = c(
      "Surplus",
      "Manure",
      "Production",
      "Feed monogastric",
      "Feed ruminants"
    ),
    annotate_label = "Livestock system"
  )
}

.plot_livestock_real <- function(
  df,
  per_ha,
  year_break_by = 20,
  n_balance = NULL
) {
  nb <- if (per_ha) {
    n_balance %||% whep_read_file("n_balance_ygpit_all")
  } else {
    NULL
  }
  lu_area <- .national_area(nb, per_ha)
  per_ha <- per_ha && !is.null(lu_area)

  item_to_type <- .livestock_prod_type_map(whep_read_file("stock_prod_ygps"))
  inputs <- .livestock_feed_by_origin(df)
  outputs <- dplyr::bind_rows(
    .livestock_production_split(df, item_to_type),
    .livestock_manure_output(df)
  )
  surplus <- .surplus_from_totals(inputs, outputs, positive_only = FALSE)

  feed_types <- c("Grass_local", "Crops_local", "Imports")
  plot_df <- .stack_plot_df(
    inputs,
    outputs,
    surplus,
    negative_types = feed_types,
    type_levels = c(
      "Imports",
      "Crops_local",
      "Grass_local",
      "Surplus",
      "Manure",
      "Production_mono",
      "Production_rum"
    ),
    per_ha = per_ha,
    lu_area = lu_area
  )

  .stacked_area_plot(
    plot_df,
    fill_values = c(
      "Grass_local" = "darkolivegreen3",
      "Crops_local" = "#1b9e77",
      "Imports" = "steelblue3",
      "Surplus" = "slategray",
      "Production_rum" = "orange3",
      "Production_mono" = "goldenrod3",
      "Manure" = "darkorange3"
    ),
    breaks = c(
      "Surplus",
      "Manure",
      "Production_mono",
      "Production_rum",
      "Grass_local",
      "Crops_local",
      "Imports"
    ),
    labels = c(
      "Surplus",
      "Manure",
      "Production monogastric",
      "Production ruminants",
      "Grass local",
      "Crops local",
      "Imports"
    ),
    annotate_label = "Livestock system",
    y_lab = if (per_ha) "kg N/ha" else "Gg N",
    year_break_by = year_break_by
  )
}

.livestock_feed_by_origin <- function(df) {
  orig_keys <- c("Cropland", "semi_natural_agroecosystems", "Outside")
  type_vals <- c("Crops_local", "Grass_local", "Imports")
  ds <- df[["Destiny"]]
  og <- df[["Origin"]]
  o_idx <- match(og, orig_keys)
  keep <- which(ds %in% c("livestock_rum", "livestock_mono") & !is.na(o_idx))
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = df[["Year"]][0L],
      Type = character(0L),
      MgN = df[["MgN"]][0L]
    )
    return(whep_carry_access(empty, df))
  }
  yr <- df[["Year"]][keep]
  val <- df[["MgN"]][keep]
  if (is.numeric(yr) && !anyNA(yr) && is.double(val)) {
    rs <- .io_rowsum_year_code(yr, o_idx[keep], type_vals, val, na_rm = TRUE)
    if (!is.null(rs)) {
      out <- tibble::new_tibble(
        list(Year = rs$Year, Type = rs$label, MgN = rs$MgN),
        nrow = length(rs$Year)
      )
      return(whep_carry_access(out, df))
    }
  }
  dt <- data.table::setDT(list(
    Year = yr,
    Type = type_vals[o_idx[keep]],
    MgN = val
  ))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Type"),
    .SDcols = "MgN"
  ]
  data.table::setorderv(agg, c("Year", "Type"))
  .typo_dt_to_tbl(agg, df)
}

.livestock_prod_type_map <- function(livestock_prod) {
  ruminant_cats <- c(
    "Cattle_meat",
    "Cattle_milk",
    "Goats",
    "Sheep",
    "Horses",
    "Donkeys_mules"
  )
  # Hogs/Other_birds are distinct Livestock_cat values from Pigs/Poultry
  # (see typologies_spain_plot.R weights); Other_birds is monogastric,
  # consistent with .add_feed() in n_prov_destiny.R. Without either, the
  # stock_prod_ygps rows for those categories fall through to NA and are
  # dropped below.
  monogastric_cats <- c(
    "Pigs",
    "Hogs",
    "Poultry",
    "Rabbits",
    "Bees",
    "Other_birds"
  )
  # stock_prod_ygps keys products as item_cbs; this file uses Item.
  pairs <- unique(.typo_slice_dt(
    livestock_prod,
    c("item_cbs", "Livestock_cat")
  ))
  lc <- pairs[["Livestock_cat"]]
  pt <- data.table::fcase(
    lc %in% ruminant_cats    ,
    "Production_rum"         ,
    lc %in% monogastric_cats ,
    "Production_mono"        ,
    default = NA_character_
  )
  keep <- !is.na(pt)
  out_dt <- unique(data.table::setDT(list(
    Item = pairs[["item_cbs"]][keep],
    prod_type = pt[keep]
  )))
  .typo_dt_to_tbl(out_dt, livestock_prod)
}

.livestock_production_split <- function(df, item_to_type) {
  prod_dests <- c(
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "export",
    "livestock_rum",
    "livestock_mono"
  )
  og <- df[["Origin"]]
  ds <- df[["Destiny"]]
  keep <- which(!is.na(og) & og == "Livestock" & ds %in% prod_dests)
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = df[["Year"]][0L],
      Type = character(0L),
      MgN = df[["MgN"]][0L]
    )
    return(whep_carry_access(empty, df, item_to_type))
  }
  x_dt <- .typo_slice_dt(df, c("Year", "Item", "MgN"), keep = keep)
  y_dt <- .typo_slice_dt(item_to_type, c("Item", "prod_type"))
  joined <- .typo_dt_left_join(x_dt, y_dt, "Item")
  pt <- joined[["prod_type"]]
  pt[is.na(pt)] <- "Production_rum"
  data.table::set(joined, j = "Type", value = pt)
  agg <- joined[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("Year", "Type"),
    .SDcols = "MgN"
  ]
  data.table::setorderv(agg, c("Year", "Type"))
  .typo_dt_to_tbl(agg, df, item_to_type)
}

.system_level_inputs <- function(df) {
  og <- df[["Origin"]]
  ds <- df[["Destiny"]]
  is_land <- ds %in% c("Cropland", "semi_natural_agroecosystems")
  is_out <- !is.na(og) & og == "Outside"
  # population_food_inedible is the remainder .split_food_inedible_loss()
  # (n_prov_destiny.R) split out of population_food; it still entered the
  # system as an import, so it belongs in this total too.
  soil_keys <- c("Deposition", "Fixation", "Synthetic")
  all_types <- c(
    "Deposition",
    "Fixation",
    "Synthetic_fertilizer",
    "Feed_import",
    "Food_import"
  )
  s_idx <- match(og, soil_keys)

  code_v <- data.table::fcase(
    !is.na(s_idx) & is_land                                                                    ,
    s_idx                                                                                      ,
    is_out & ds %in% c("livestock_rum", "livestock_mono", "aquaculture")                       ,
    4L                                                                                         ,
    is_out & ds %in% c("population_food", "population_food_inedible", "population_other_uses") ,
    5L                                                                                         ,
    default = NA_integer_
  )
  keep <- which(!is.na(code_v))
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = df[["Year"]][0L],
      Type = character(0L),
      MgN = df[["MgN"]][0L]
    )
    return(whep_carry_access(empty, df))
  }
  yr <- df[["Year"]][keep]
  val <- df[["MgN"]][keep]
  kc <- code_v[keep]
  if (is.numeric(yr) && !anyNA(yr) && is.double(val)) {
    rs <- .io_rowsum_year_code(yr, kc, all_types, val, na_rm = FALSE)
    if (!is.null(rs)) {
      blk <- ifelse(rs$code <= 3L, 1L, rs$code - 2L)
      ord <- order(blk, rs$Year, ifelse(rs$code <= 3L, rs$code, 0L))
      out <- tibble::new_tibble(
        list(
          Year = rs$Year[ord],
          Type = rs$label[ord],
          MgN = rs$MgN[ord]
        ),
        nrow = length(ord)
      )
      return(whep_carry_access(out, df))
    }
  }
  dt <- data.table::setDT(list(
    Year = yr,
    Type = all_types[kc],
    MgN = val
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("Year", "Type"),
    .SDcols = "MgN"
  ]
  blk <- data.table::fcase(
    agg[["Type"]] == "Feed_import" ,
    2L                             ,
    agg[["Type"]] == "Food_import" ,
    3L                             ,
    default = 1L
  )
  data.table::set(agg, j = "blk", value = blk)
  data.table::set(
    agg,
    j = "orig_ord",
    value = match(agg[["Type"]], all_types[1:3], nomatch = 0L)
  )
  data.table::setorderv(agg, c("blk", "Year", "orig_ord"))
  out <- tibble::new_tibble(
    list(
      Year = agg[["Year"]],
      Type = agg[["Type"]],
      MgN = agg[["MgN"]]
    ),
    nrow = nrow(agg)
  )
  whep_carry_access(out, df)
}

.import_use <- function(df, destinies, type) {
  og <- df[["Origin"]]
  ds <- df[["Destiny"]]
  keep <- which(!is.na(og) & og == "Outside" & ds %in% destinies)
  yr <- df[["Year"]][keep]
  val <- df[["MgN"]][keep]
  if (length(keep) > 0L && is.numeric(yr) && !anyNA(yr) && is.double(val)) {
    rs <- .io_rowsum_year(yr, val, na_rm = FALSE)
    out <- tibble::new_tibble(
      list(
        Year = rs$Year,
        MgN = rs$MgN,
        Type = rep.int(type, length(rs$Year))
      ),
      nrow = length(rs$Year)
    )
    return(whep_carry_access(out, df))
  }
  dt <- .typo_slice_dt(df, c("Year", "MgN"), keep = keep)
  agg <- dt[, lapply(.SD, sum), by = "Year", .SDcols = "MgN"]
  if (nrow(agg) > 0L) {
    data.table::setorderv(agg, "Year")
  }
  out <- .typo_dt_to_tbl(agg, df)
  out[["Type"]] <- rep.int(type, nrow(out))
  whep_carry_access(out, df)
}

.system_level_uses <- function(df) {
  og <- df[["Origin"]]
  ds <- df[["Destiny"]]
  # "Food" is deliberately edible-basis only here, matching {CROPS_TO_POP} /
  # {LIVESTOCK_TO_HUMAN} in the GRAFS plot: population_food_inedible
  # (.split_food_inedible_loss(), n_prov_destiny.R) is excluded, not added.
  # Surplus is a residual of the same national inputs total this Food figure
  # is subtracted from, so leaving it out of Food makes it surface as Surplus
  # automatically -- the same outcome {WASTEWATER} reaches in the GRAFS plot,
  # just via this function's own residual instead of an explicit add-back.
  is_dom_land <- og %in% c("Cropland", "semi_natural_agroecosystems")
  is_dom_all <- is_dom_land | (!is.na(og) & og == "Livestock")
  all_types <- c("Feed", "Food", "Other_uses", "Export")
  code_v <- data.table::fcase(
    ds %in% c("livestock_rum", "livestock_mono", "aquaculture") & is_dom_land ,
    1L                                                                        ,
    !is.na(ds) & ds == "population_food" & is_dom_all                         ,
    2L                                                                        ,
    !is.na(ds) & ds == "population_other_uses" & is_dom_all                   ,
    3L                                                                        ,
    !is.na(ds) & ds == "export"                                               ,
    4L                                                                        ,
    default = NA_integer_
  )
  keep <- which(!is.na(code_v))
  if (length(keep) == 0L) {
    empty <- tibble::tibble(
      Year = df[["Year"]][0L],
      MgN = df[["MgN"]][0L],
      Type = character(0L)
    )
    return(whep_carry_access(empty, df))
  }
  yr <- df[["Year"]][keep]
  val <- df[["MgN"]][keep]
  kc <- code_v[keep]
  if (is.numeric(yr) && !anyNA(yr) && is.double(val)) {
    rs <- .io_rowsum_year_code(yr, kc, all_types, val, na_rm = FALSE)
    if (!is.null(rs)) {
      blk <- ifelse(rs$code == 1L, 1L, ifelse(rs$code == 4L, 3L, 2L))
      ord <- order(blk, rs$Year, rs$code)
      out <- tibble::new_tibble(
        list(
          Year = rs$Year[ord],
          MgN = rs$MgN[ord],
          Type = rs$label[ord]
        ),
        nrow = length(ord)
      )
      return(whep_carry_access(out, df))
    }
  }
  dt <- data.table::setDT(list(
    Year = yr,
    Type = all_types[kc],
    MgN = val
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("Year", "Type"),
    .SDcols = "MgN"
  ]
  blk <- data.table::fcase(
    agg[["Type"]] == "Feed"   ,
    1L                        ,
    agg[["Type"]] == "Export" ,
    3L                        ,
    default = 2L
  )
  data.table::set(agg, j = "blk", value = blk)
  data.table::setorderv(agg, c("blk", "Year", "Type"))
  out <- tibble::new_tibble(
    list(
      Year = agg[["Year"]],
      MgN = agg[["MgN"]],
      Type = agg[["Type"]]
    ),
    nrow = nrow(agg)
  )
  whep_carry_access(out, df)
}

.surplus_from_totals <- function(inputs, uses, positive_only) {
  in_yr_v <- inputs[["Year"]]
  in_val_v <- inputs[["MgN"]]
  if (
    length(in_yr_v) > 0L &&
      is.numeric(in_yr_v) &&
      !anyNA(in_yr_v) &&
      is.double(in_val_v)
  ) {
    in_rs <- .io_rowsum_year(in_yr_v, in_val_v, na_rm = FALSE)
    in_yr <- in_rs$Year
    in_tot <- in_rs$MgN
  } else {
    in_dt <- .typo_slice_dt(inputs, c("Year", "MgN"))
    in_agg <- in_dt[, lapply(.SD, sum), by = "Year", .SDcols = "MgN"]
    if (nrow(in_agg) > 0L) {
      data.table::setorderv(in_agg, "Year")
    }
    in_yr <- in_agg[["Year"]]
    in_tot <- in_agg[["MgN"]]
  }

  us_yr_v <- uses[["Year"]]
  us_val_v <- uses[["MgN"]]
  if (
    length(us_yr_v) > 0L &&
      is.numeric(us_yr_v) &&
      !anyNA(us_yr_v) &&
      is.double(us_val_v)
  ) {
    us_rs <- .io_rowsum_year(us_yr_v, us_val_v, na_rm = FALSE)
    us_yr <- us_rs$Year
    us_tot <- us_rs$MgN
  } else {
    us_dt <- .typo_slice_dt(uses, c("Year", "MgN"))
    us_agg <- us_dt[, lapply(.SD, sum), by = "Year", .SDcols = "MgN"]
    if (nrow(us_agg) > 0L) {
      data.table::setorderv(us_agg, "Year")
    }
    us_yr <- us_agg[["Year"]]
    us_tot <- us_agg[["MgN"]]
  }

  extra_us <- which(!(us_yr %in% in_yr))
  all_yr <- c(in_yr, us_yr[extra_us])
  m_in <- match(all_yr, in_yr)
  m_us <- match(all_yr, us_yr)
  in_v <- in_tot[m_in]
  in_v[is.na(in_v)] <- 0
  us_v <- us_tot[m_us]
  us_v[is.na(us_v)] <- 0
  net <- in_v - us_v
  mgn <- if (positive_only) pmax(net, 0) else net

  out <- tibble::new_tibble(
    list(
      Year = all_yr,
      Type = rep.int("Surplus", length(all_yr)),
      MgN = mgn
    ),
    nrow = length(all_yr)
  )
  whep_carry_access(out, inputs, uses)
}

.stack_plot_df <- function(
  inputs,
  outputs,
  surplus,
  negative_types,
  type_levels,
  per_ha = FALSE,
  lu_area = NULL
) {
  dplyr::bind_rows(
    inputs |> dplyr::select(Year, Type, MgN),
    outputs |> dplyr::select(Year, Type, MgN),
    surplus |> dplyr::select(Year, Type, MgN)
  ) |>
    .normalize_mg_n(per_ha, lu_area) |>
    dplyr::mutate(
      MgN = dplyr::if_else(Type %in% negative_types, -MgN, MgN),
      Type = factor(Type, levels = type_levels)
    )
}

.stacked_area_plot <- function(
  plot_df,
  fill_values,
  breaks = NULL,
  labels = NULL,
  annotate_label = NULL,
  y_lab = "Gg N",
  year_break_by = 20
) {
  rlang::check_installed("ggplot2", "to draw the stacked-area plot.")
  year_breaks <- seq(
    floor(min(plot_df$Year) / year_break_by) * year_break_by,
    ceiling(max(plot_df$Year) / year_break_by) * year_break_by,
    by = year_break_by
  )

  plot <- ggplot2::ggplot(
    plot_df,
    ggplot2::aes(x = Year, y = MgN, fill = Type)
  ) +
    ggplot2::geom_area(position = "stack") +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
    ggplot2::labs(x = NULL, y = y_lab, fill = "") +
    ggplot2::scale_x_continuous(breaks = year_breaks) +
    ggplot2::scale_fill_manual(
      breaks = breaks,
      labels = labels,
      values = fill_values
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.text = ggplot2::element_text(size = 15),
      legend.key.size = ggplot2::unit(1.2, "cm"),
      axis.text = ggplot2::element_text(size = 13),
      axis.title = ggplot2::element_text(size = 16)
    )

  if (!is.null(annotate_label)) {
    plot <- plot +
      ggplot2::annotate(
        "text",
        x = -Inf,
        y = Inf,
        label = annotate_label,
        hjust = -0.05,
        vjust = 1.5,
        size = 7,
        fontface = "bold"
      )
  }

  plot
}

# Detects whether per-hectare normalization actually took effect by
# reading each panel's own y-axis label -- set to the literal "kg N/ha" by
# .stacked_area_plot() -- rather than trusting the caller's `per_ha`
# request, since plot_input_output()/plot_input_output_livestock()/
# plot_input_output_system() silently fall back to national totals when
# the area data could not be loaded. Only then does it substitute the
# area-specific label; otherwise both panels are returned unchanged, still
# in Gg N.
.label_input_output_panels <- function(p1, p2, area_labels) {
  applied <- identical(p1$labels$y, "kg N/ha") &&
    identical(p2$labels$y, "kg N/ha")
  if (applied) {
    rlang::check_installed("ggplot2", "to label input-output panels.")
    p1 <- p1 + ggplot2::labs(y = paste("kg N / ha", area_labels[1]))
    p2 <- p2 + ggplot2::labs(y = paste("kg N / ha", area_labels[2]))
  }
  list(p1 = p1, p2 = p2, applied = applied)
}

# Combines two already-built input-output panels (from plot_input_output(),
# plot_input_output_livestock() or plot_input_output_system()) side by
# side, adding the caption only when .label_input_output_panels() found
# that per-hectare normalization actually applied to both -- so the
# caption never claims a unit the panels do not use.
.input_output_two_panel <- function(p1, p2, area_labels, caption) {
  rlang::check_installed("patchwork", "to compose input-output panels.")
  labeled <- .label_input_output_panels(p1, p2, area_labels)
  patchwork::wrap_plots(labeled$p1, labeled$p2, nrow = 1) +
    patchwork::plot_annotation(
      caption = if (labeled$applied) caption else NULL
    )
}

# A thin grey rectangle used as the cross-shaped divider between the four
# panels in .input_output_four_panel_cross().
.input_output_divider <- function() {
  rlang::check_installed("ggplot2", "to draw the input-output panel divider.")
  ggplot2::ggplot() +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "grey40", color = NA)
    )
}

# Composes the four input-output panels (top-left, top-right, bottom-left,
# bottom-right) into a 2x2 grid divided by a thin grey cross, matching
# plot_typology_periods_panel()'s .panel_periods_cross() layout.
.input_output_four_panel_cross <- function(p_tl, p_tr, p_bl, p_br) {
  rlang::check_installed("patchwork", "to compose the four-panel figure.")
  divider <- .input_output_divider()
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
  )
}

.load_n_balance <- function(example, needed) {
  if (example || !needed) {
    return(NULL)
  }
  whep_read_file("n_balance_ygpit_all")
}

.system_landuse <- function(n_balance, system) {
  if (is.null(n_balance) || system == "Cropland") {
    return("Cropland")
  }
  unique(n_balance$LandUse[n_balance$LandUse != "Cropland"])
}

.national_area <- function(n_balance, per_ha, landuse = NULL) {
  if (!per_ha || is.null(n_balance)) {
    return(NULL)
  }
  .get_area_national(n_balance, landuse)
}

.get_area_national <- function(n_balance, landuse = NULL) {
  keep <- if (!is.null(landuse)) {
    which(n_balance[["LandUse"]] %in% landuse)
  } else {
    NULL
  }
  yr <- if (is.null(keep)) n_balance[["Year"]] else n_balance[["Year"]][keep]
  ar <- if (is.null(keep)) {
    n_balance[["Area_ygpit_ha"]]
  } else {
    n_balance[["Area_ygpit_ha"]][keep]
  }
  if (length(yr) > 0L && is.numeric(yr) && !anyNA(yr) && is.double(ar)) {
    rs <- rowsum(ar, yr, reorder = TRUE, na.rm = TRUE)
    u_yr <- as.numeric(rownames(rs))
    if (is.integer(yr)) {
      u_yr <- as.integer(u_yr)
    }
    out <- tibble::new_tibble(
      list(Year = u_yr, area_ha = as.double(rs[, 1L])),
      nrow = nrow(rs)
    )
    return(whep_carry_access(out, n_balance))
  }
  .typo_sum_by(
    n_balance,
    by_cols = "Year",
    sum_cols = "Area_ygpit_ha",
    out_names = "area_ha",
    keep = keep
  )
}

.normalize_mg_n <- function(df, per_ha, lu_area) {
  if (per_ha) {
    df |>
      dplyr::left_join(lu_area, by = "Year") |>
      dplyr::mutate(MgN = MgN * 1000 / area_ha) |>
      dplyr::select(-area_ha)
  } else {
    dplyr::mutate(df, MgN = MgN / 1000)
  }
}
