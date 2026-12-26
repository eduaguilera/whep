# The livestock inputs of the nitrogen balance, at the grain its resolution
# needs (whep#1300).
#
# build_n_inputs(resolution = "grid") runs the manure engine at "subnational"
# (.ni_manure_resolution()), which reads `sub_territory` as a "lon_lat" cell
# id. So at grid resolution BOTH the intake and the crop layer its manure is
# allocated over must be keyed on cells: national intake (`sub_territory =
# NA`) leaves every manure row without a cell and the assembly aborts on
# "missing spatial keys"; a national crop layer never meets a cell and the
# allocation cap never binds.
#
# At grid resolution both are therefore placed on ONE cell support,
# `country_grid`, which the caller passes in: the livestock head shares and
# the grass ceiling (.local_spatial_inputs()) and the crop layer (the crop
# allocation, R/crop_allocation.R) all read their cell-polity shares from it,
# so a border
# cell's animals and the hectares their manure lands on cannot be split
# between polities differently. At polity resolution nothing is placed on
# cells and the national grain is kept.

# The realised feed intake the manure and grazed-forage terms consume: the raw
# redistribute_feed() result (the estimate_n_excretion() contract), not the
# reshaped per-animal get_feed_intake() table.
#
# Grid: the local grain (.run_redistribute_local()) -- national demand spread
# to cells by gridded head shares, grazing capped by each cell's grass, plus
# border grazing -- with the engine's own settings (.local_intake_defaults()).
# Polity: the national grain (.run_redistribute_national()).
#
# Both use `feed_mode = "historical"` (no surplus distribution), the
# build_feed_intake_local() default and what build_soil_carbon_inputs() uses
# for the national grain.
.n_livestock_intake <- function(
  resolution,
  production,
  cbs,
  country_grid = NULL,
  demand_tier = "ipcc",
  grass_shortage = "drop"
) {
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  grass_shortage <- rlang::arg_match(
    grass_shortage,
    .grass_shortage_methods()
  )
  .gm_check_df(production, "production")
  .gm_check_df(cbs, "cbs")
  prod_in <- production
  cbs_in <- cbs
  grid_in <- country_grid
  prod_tbl <- .gm_as_tibble(production)
  cbs_tbl <- .gm_as_tibble(cbs, keep_attrs = "residue_feed_kgdm")
  if (resolution == "polity") {
    out <- .run_redistribute_national(
      production = prod_tbl,
      cbs = cbs_tbl,
      demand_tier = demand_tier,
      options = list(distribute_surplus = FALSE)
    )
    return(.gm_as_tibble(out) |> whep_carry_access(prod_in, cbs_in))
  }
  .n_check_cell_support(country_grid)
  grid_tbl <- .gm_as_tibble(country_grid)
  ctx <- .local_run_context(
    demand_tier,
    "historical",
    production = prod_tbl,
    cbs = cbs_tbl,
    grass_shortage = grass_shortage
  )
  if (nrow(ctx$production) == 0L) {
    return(
      .empty_redistribute_result() |>
        whep_carry_access(prod_in, cbs_in, grid_in)
    )
  }
  yr_raw <- ctx$production$year
  if (!is.numeric(yr_raw) || anyNA(yr_raw) || any(!is.finite(yr_raw))) {
    cli::cli_abort(
      "Grid-resolution livestock intake requires finite non-missing years."
    )
  }
  years <- sort(unique(as.integer(yr_raw)))
  parts <- purrr::map(years, \(yr) {
    .local_year_engine(yr, ctx, grid_tbl)$result
  })
  out <- if (length(parts) == 0L) {
    .empty_redistribute_result()
  } else {
    dplyr::bind_rows(parts)
  }
  if (nrow(out) == 0L && ncol(out) == 0L) {
    out <- .empty_redistribute_result()
  }
  .gm_as_tibble(out) |>
    whep_carry_access(prod_in, cbs_in, grid_in)
}

# The crop layer allocate_manure_to_land() spreads collected manure over:
# per polity-crop harvested area from primary production
# (.sci_manure_crop_layer(), the same layer build_soil_carbon_inputs() uses),
# with `manure_n_receptivity` equal to the harvested area and `crop_area_ha`
# for the fixed-ceiling cap.
#
# Grid: each polity-crop's area is spread to cells by the crop allocation
# (R/crop_allocation.R, whep#1002) on `country_grid`, the weights the soil
# carbon inputs place the same crop's carbon and manure by
# (.sci_manure_cell_area()). Cell areas sum back to the national one wherever
# the allocation places the polity-crop; the rest is reported, not absorbed,
# as the carbon manure layer leaves it out too. `allocation` supplies the
# allocation pre-built (.crop_allocation()'s list).
# Polity: the national layer unchanged.
.n_manure_crop_layer <- function(
  resolution,
  production,
  country_grid = NULL,
  allocation = NULL
) {
  resolution <- rlang::arg_match0(resolution, c("grid", "polity"))
  .gm_check_df(production, "production")
  if (!is.null(allocation)) {
    .gm_check_list(allocation, "allocation")
  }
  prod_in <- production
  grid_in <- country_grid
  alloc_in <- allocation
  prod_tbl <- .gm_as_tibble(production)
  is_polity <- !rlang::has_name(prod_tbl, "area_code") ||
    rlang::has_name(prod_tbl, "polity_code")
  if (!is_polity) {
    .crop_alloc_legacy_check(prod_tbl)
    .crop_alloc_require_legacy(allocation$weights)
  }
  national <- .sci_manure_crop_layer(prod_tbl)
  if (resolution == "polity") {
    return(.gm_as_tibble(national) |> whep_carry_access(prod_in))
  }
  .n_check_cell_support(country_grid)
  if (nrow(national) == 0L) {
    return(
      .gm_as_tibble(national) |>
        whep_carry_access(prod_in, grid_in, alloc_in)
    )
  }
  grid_tbl <- .gm_as_tibble(country_grid)
  years <- sort(unique(as.integer(national$year)))
  weights <- .crop_allocation(
    years,
    grid_tbl,
    list(crop_allocation = allocation)
  )$weights
  if (!is_polity) {
    .crop_alloc_require_legacy(weights)
  }
  w_key <- .crop_alloc_key(weights)
  if (is_polity && !identical(w_key, "reporting_polity_code")) {
    weights <- .ensure_polity_key(weights)
    w_key <- "polity_code"
  }
  weights_tbl <- .gm_as_tibble(weights)
  if (
    !is.numeric(weights_tbl$lon) ||
      !is.numeric(weights_tbl$lat) ||
      any(!is.finite(weights_tbl$lon)) ||
      any(!is.finite(weights_tbl$lat))
  ) {
    cli::cli_abort(
      "Crop allocation weights require finite {.field lon} and {.field lat}."
    )
  }
  weight_tbl <- dplyr::transmute(
    weights_tbl,
    lon = .data$lon,
    lat = .data$lat,
    .geo = as.character(.data[[w_key]]),
    item_prod_code = .data$item_prod_code,
    year = as.integer(.data$year),
    area_weight = .data$area_weight
  )
  key_cols <- c("lon", "lat", ".geo", "item_prod_code", "year")
  key_tbl <- tibble::new_tibble(
    .subset(weight_tbl, key_cols),
    nrow = nrow(weight_tbl)
  )
  if (vctrs::vec_duplicate_any(key_tbl)) {
    cli::cli_abort(
      "Crop allocation weights contain duplicate cell-crop-year rows."
    )
  }
  gridded <- national |>
    dplyr::mutate(
      .geo = as.character(.data$territory),
      .crop_int = .as_integer_quiet(.data$crop),
      year = as.integer(.data$year)
    ) |>
    dplyr::inner_join(
      weight_tbl,
      by = c(".geo", .crop_int = "item_prod_code", "year"),
      relationship = "many-to-many",
      na_matches = "never"
    ) |>
    dplyr::transmute(
      year = .data$year,
      territory = .data$territory,
      sub_territory = .cell_id(.data$lon, .data$lat),
      crop = .data$crop,
      manure_n_receptivity = .data$manure_n_receptivity * .data$area_weight,
      crop_area_ha = .data$crop_area_ha * .data$area_weight
    )
  .n_report_unplaced_crop_area(national, gridded)
  .gm_as_tibble(gridded) |>
    whep_carry_access(prod_in, grid_in, alloc_in, weights)
}

.n_check_cell_support <- function(country_grid) {
  if (is.null(country_grid) || !is.data.frame(country_grid)) {
    cli::cli_abort(c(
      "Grid-resolution livestock inputs need a cell support.",
      i = "Pass {.arg country_grid} as a data frame, the one support the heads,
           the grass ceiling and the crop layer are all placed on."
    ))
  }
  invisible(country_grid)
}

# Harvested area whose polity-crop has no cell on the support. It is not lost
# manure -- the manure sits where the animals are -- but hectares that cannot
# cap or receive it, so the share is said out loud.
.n_report_unplaced_crop_area <- function(national, gridded) {
  .gm_check_df(national, "national")
  .gm_check_df(gridded, "gridded")
  total <- sum(national$crop_area_ha)
  placed <- sum(gridded$crop_area_ha)
  if (!is.finite(total) || total <= 0) {
    return(invisible(NULL))
  }
  if (!is.finite(placed) || placed < 0) {
    cli::cli_abort(
      "Placed manure crop area must be finite and non-negative."
    )
  }
  unplaced <- total - placed
  if (unplaced < 0) {
    if (abs(unplaced) <= 1e-9 * total) {
      unplaced <- 0
    } else {
      cli::cli_abort(
        "Placed manure crop area ({signif(placed, 4)} ha) exceeds national
         total ({signif(total, 4)} ha)."
      )
    }
  }
  cli::cli_inform(
    c(
      i = "Manure crop layer: {signif(100 * unplaced / total, 3)}% of
           harvested area ({signif(unplaced, 4)} of {signif(total, 4)}
           ha) has no cell on the support."
    ),
    class = "whep_manure_crop_area_unplaced"
  )
  invisible(NULL)
}

# Valid disposal policies for gridded nitrogen manure allocation (whep#1704,
# whep#391).
.n_manure_disposal_methods <- function() {
  c("polity_room", "over_apply_local", "split_fates")
}

.n_manure_disposal_method <- function(
  disposal_method = c("polity_room", "over_apply_local", "split_fates"),
  error_call = rlang::caller_env()
) {
  rlang::arg_match(
    disposal_method,
    values = .n_manure_disposal_methods(),
    error_arg = "disposal_method",
    error_call = error_call
  )
}

# Build the manure-engine `methods` list for build_n_inputs() (whep#1704,
# whep#391). Defaults `methods$allocation$disposal_method` to `"polity_room"`,
# matching soil carbon (#1703) cell-for-cell and eliminating trace-cropland
# density blow-ups while conserving 100% of polity N mass. Explicit
# `disposal_method` or `data$disposal_method` overrides; an explicit
# `data$methods$allocation$disposal_method` is preserved when `disposal_method`
# is unset. Under `"split_fates"`, caller-supplied `residual_fate_shares` are
# validated up front so no unverified forest share is ever invented.
.n_manure_methods <- function(
  data = list(),
  disposal_method = NULL,
  residual_fate_shares = NULL,
  error_call = rlang::caller_env()
) {
  .gm_check_list(data, "data", error_call = error_call)
  methods <- data$methods %||% list()
  .gm_check_list(methods, "data$methods", error_call = error_call)
  alloc <- methods$allocation %||% list()
  .gm_check_list(alloc, "data$methods$allocation", error_call = error_call)
  explicit <- disposal_method %||% data$disposal_method
  resolved <- explicit %||% alloc$disposal_method %||% "polity_room"
  alloc$disposal_method <- .n_manure_disposal_method(
    resolved,
    error_call = error_call
  )
  explicit_shares <- residual_fate_shares %||% data$residual_fate_shares
  if (!is.null(explicit_shares)) {
    alloc$residual_fate_shares <- explicit_shares
  }
  if (identical(alloc$disposal_method, "split_fates")) {
    alloc$residual_fate_shares <- .check_residual_fate_shares(
      alloc$residual_fate_shares,
      error_call = error_call
    )
  } else if (!is.null(alloc$residual_fate_shares)) {
    .abort_unused_fate_shares(alloc$disposal_method, error_call = error_call)
  }
  methods$allocation <- alloc
  methods
}

.gm_as_tibble <- function(x, keep_attrs = character()) {
  out <- tibble::new_tibble(.subset(x, seq_along(x)), nrow = nrow(x))
  for (nm in keep_attrs) {
    val <- attr(x, nm, exact = TRUE)
    if (!is.null(val)) {
      attr(out, nm) <- val
    }
  }
  whep_carry_access(out, x)
}

.gm_check_df <- function(x, arg, error_call = rlang::caller_env()) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg {arg}} must be a data frame.", call = error_call)
  }
  invisible(NULL)
}

.gm_check_list <- function(x, arg, error_call = rlang::caller_env()) {
  if (!is.list(x) || is.data.frame(x)) {
    cli::cli_abort("{.arg {arg}} must be a list.", call = error_call)
  }
  invisible(NULL)
}
