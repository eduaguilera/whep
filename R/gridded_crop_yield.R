#' Build mass-conserving gridded crop yields
#'
#' @description
#' Reconcile a spatial yield-index surface onto a gridded crop-area layer while
#' conserving national crop production tonnage exactly per polity, year, and
#' production item. Any spatial pattern source can supply the dimensionless
#' relative yield index: EarthStat (Monfreda et al. 2008), SPAM2010
#' (Yu et al. 2020), LPJmL per-stand yields, or subnational yield statistics.
#'
#' Under `method = "index_renormalized"` (default), each cell receives a
#' bounded relative yield index \eqn{\tilde{I}_k} clamped to `index_bounds`.
#' Cells whose raw index is missing, non-finite, or non-positive receive the
#' polity-year-item area-weighted mean \eqn{\bar{I}_V} of the valid bounded
#' indices (or `1` when every positive-area cell in the group lacks a valid
#' index). Cell yields are then renormalized directly against national tonnage
#' \eqn{P_g}:
#'
#' \deqn{
#'   y_k = \frac{P_g \tilde{I}_k}{\sum_{j \in g} A_j \tilde{I}_j},
#'   \qquad
#'   \sum_{k \in g} A_k y_k = P_g
#' }
#'
#' where \eqn{A_k} is `cell_area_ha` and \eqn{g} indexes each
#' `(polity_code, year, item_prod_code)` group. Setting missing cells to
#' \eqn{\bar{I}_V} gives those cells the exact polity mean yield
#' \eqn{P_g / \sum_{j \in g} A_j} without distorting valid cell ratios or
#' losing national tonnage. Cells with `cell_area_ha == 0` receive
#' `yield_t_ha = 0` and `production_t = 0`.
#'
#' Under `method = "uniform_national"`, every positive-area cell in a
#' `(polity_code, year, item_prod_code)` group receives the uniform national
#' yield \eqn{P_g / \sum_{j \in g} A_j}, which matches
#' `method = "index_renormalized"` with a constant index of `1`.
#'
#' @param gridded_areas A data frame or tibble of gridded crop harvested areas
#'   keyed on `lon`, `lat`, `polity_code`, `year`, and `item_prod_code`.
#'   Supply harvested area in one of two schemas:
#'   - Wide rainfed/irrigated columns: `rainfed_ha` and `irrigated_ha`
#'     (as returned by [build_gridded_landuse()]), combined into
#'     `cell_area_ha = rainfed_ha + irrigated_ha` at cell grain or pivoted to
#'     long `regime` rows when `spatial_yield_index` carries a `regime` column.
#'   - Single area column: `cell_area_ha` (or `area_ha`), optionally paired
#'     with a `regime` column (for example `"rainfed"` and `"irrigated"`).
#'
#'   Keys must be unique per `(lon, lat, polity_code, year, item_prod_code)`
#'   (plus `regime` when present). All areas must be finite and nonnegative.
#' @param national_production A data frame or tibble with national crop
#'   production totals: `polity_code`, `year`, `item_prod_code`, and
#'   `production_t` (finite, nonnegative tonnes). Keys must be unique per
#'   `(polity_code, year, item_prod_code)`. Extra rows not present in
#'   `gridded_areas` are ignored; every `(polity_code, year, item_prod_code)`
#'   present in `gridded_areas` must have a matching row here.
#' @param spatial_yield_index A data frame or tibble providing dimensionless
#'   relative spatial yield indices, required when
#'   `method = "index_renormalized"` and ignored (with a warning) when
#'   `method = "uniform_national"`. Required columns: `lon`, `lat`,
#'   `item_prod_code`, and `yield_index`. Optional key columns:
#'   - `year`: enables time-varying yield surfaces (such as LPJmL).
#'   - `polity_code`: only valid alongside `year` (year-aware territorial key).
#'   - `regime`: enables joint rainfed/irrigated renormalization (such as
#'     SPAM2010 or LPJmL per-stand yields).
#'
#'   Missing, non-finite, or non-positive `yield_index` values trigger the
#'   polity-mean fallback and are recorded in `index_status`.
#' @param method Yield spatialization method, validated with
#'   [rlang::arg_match()]:
#'   - `"index_renormalized"` (default): apply `spatial_yield_index`, clamp to
#'     `index_bounds`, impute missing cells with the polity area-weighted mean,
#'     and renormalize to conserve `production_t`.
#'   - `"uniform_national"`: assign uniform polity yield
#'     `production_t / sum(cell_area_ha)` to every positive-area cell.
#' @param index_bounds Length-2 numeric vector `c(low, high)` clamping valid
#'   positive `yield_index` values before renormalization, with
#'   `0 < low <= high` and finite `low`. Defaults to `c(0.1, 5)`, matching the
#'   EarthStat bounds used in `prepare_spatialize_all.R`. Pass `NULL` to
#'   disable clipping.
#'
#' @return A tibble with one row per cell (or per cell and `regime` when
#'   regime-resolved) carrying:
#'   - `lon`, `lat`, `polity_code`, `year`, `item_prod_code`: key columns
#'     (plus `regime` when regime-resolved).
#'   - `rainfed_ha`, `irrigated_ha`: preserved when wide input stays at cell
#'     grain.
#'   - `cell_area_ha`: harvested area in hectares for the row.
#'   - `yield_t_ha`: mass-conserving crop yield in tonnes per hectare (`0`
#'     where `cell_area_ha == 0`).
#'   - `production_t`: implied cell crop production (`cell_area_ha *
#'     yield_t_ha`), summing to `national_production$production_t` per
#'     `(polity_code, year, item_prod_code)` to machine precision.
#'   - `yield_index_raw`: matched raw index value (`NA_real_` if unmatched or
#'     under `"uniform_national"`).
#'   - `yield_index_used`: bounded or fallback index used in renormalization.
#'   - `renorm_factor`: group multiplier
#'     `sum(cell_area_ha) / sum(cell_area_ha * yield_index_used)`.
#'   - `index_status`: per-row provenance (`"observed"`, `"clipped_low"`,
#'     `"clipped_high"`, `"missing_fallback_mean"`, `"all_missing_uniform"`,
#'     or `"uniform"`).
#'   - `method_crop_yield`: selected `method` (`"index_renormalized"` or
#'     `"uniform_national"`).
#'
#' @source
#' Monfreda, C., Ramankutty, N., and Foley, J. A. (2008). Farming the planet:
#' 2. Geographic distribution of crop areas, yields, physiological types, and
#' net primary production in the year 2000. *Global Biogeochemical Cycles*,
#' 22, GB1022. \doi{10.1029/2007GB002947}.
#'
#' Yu, Q. et al. (2020). A cultivated planet in 2010 -- Part 2: The global
#' gridded agricultural-production maps. *Earth System Science Data*, 12,
#' 3545-3572. \doi{10.5194/essd-12-3545-2020}.
#'
#' @export
#' @examples
#' areas <- tibble::tribble(
#'   ~lon, ~lat, ~polity_code, ~year, ~item_prod_code, ~rainfed_ha,
#'   ~irrigated_ha,
#'   -3.75, 40.25, "ESP-1800-2025", 2010L, 15L, 800, 200,
#'   -1.25, 41.75, "ESP-1800-2025", 2010L, 15L, 500, 500
#' )
#' prod <- tibble::tribble(
#'   ~polity_code, ~year, ~item_prod_code, ~production_t,
#'   "ESP-1800-2025", 2010L, 15L, 6000
#' )
#' idx <- tibble::tribble(
#'   ~lon, ~lat, ~item_prod_code, ~yield_index,
#'   -3.75, 40.25, 15L, 0.8,
#'   -1.25, 41.75, 15L, 1.2
#' )
#'
#' out <- build_gridded_crop_yield(areas, prod, idx)
#' out
#' sum(out$cell_area_ha * out$yield_t_ha)
build_gridded_crop_yield <- function(
  gridded_areas,
  national_production,
  spatial_yield_index = NULL,
  method = c("index_renormalized", "uniform_national"),
  index_bounds = c(0.1, 5)
) {
  method <- rlang::arg_match(method)
  bounds <- .gcy_check_bounds(index_bounds)
  .gcy_check_index_arg(spatial_yield_index, method)

  areas <- .gcy_prep_areas(gridded_areas)
  prod_dt <- .gcy_prep_prod(national_production)
  idx <- if (identical(method, "index_renormalized")) {
    .gcy_prep_index(spatial_yield_index, areas)
  } else {
    NULL
  }

  areas <- .gcy_align_regime(areas, idx)

  if (nrow(areas$dt) == 0L) {
    return(whep_carry_access(
      .gcy_empty_result(areas$has_regime, areas$keep_wide),
      gridded_areas,
      national_production,
      spatial_yield_index
    ))
  }

  dt <- areas$dt
  n <- nrow(dt)
  grp_keys <- c("polity_code", "year", "item_prod_code")
  p_pos <- vctrs::vec_match(
    tibble::new_tibble(as.list(dt)[grp_keys], nrow = n),
    tibble::new_tibble(as.list(prod_dt)[grp_keys], nrow = nrow(prod_dt))
  )
  .gcy_check_missing_prod(dt, p_pos)
  nat_prod <- prod_dt[[".nat_prod_t"]][p_pos]

  solved <- if (identical(method, "uniform_national")) {
    .gcy_solve_uniform(dt, prod_dt, p_pos, nat_prod)
  } else {
    .gcy_solve_indexed(dt, prod_dt, p_pos, nat_prod, idx, bounds)
  }

  out <- .gcy_finalize_output(
    dt,
    solved,
    method,
    areas$has_regime,
    areas$keep_wide
  )
  whep_carry_access(
    out,
    gridded_areas,
    national_production,
    spatial_yield_index
  )
}

# ---- Private helpers --------------------------------------------------

.gcy_abort <- function(
  message,
  subclass,
  .envir = rlang::caller_env(),
  call = rlang::caller_env()
) {
  cli::cli_abort(
    message,
    class = c(subclass, "whep_gridded_yield_error"),
    .envir = .envir,
    call = call
  )
}

.gcy_check_bounds <- function(index_bounds) {
  if (is.null(index_bounds)) {
    return(NULL)
  }
  if (
    !is.numeric(index_bounds) ||
      length(index_bounds) != 2L ||
      anyNA(index_bounds) ||
      !is.finite(index_bounds[1L]) ||
      index_bounds[1L] <= 0 ||
      index_bounds[2L] < index_bounds[1L]
  ) {
    .gcy_abort(
      c(
        "{.arg index_bounds} must be {.code NULL} or a length-2 numeric
         vector {.code c(low, high)} with {.code 0 < low <= high} and finite
         {.code low}.",
        "x" = "Got {.val {index_bounds}}."
      ),
      "whep_gridded_yield_bounds"
    )
  }
  as.numeric(index_bounds)
}

.gcy_check_index_arg <- function(spatial_yield_index, method) {
  if (identical(method, "index_renormalized") && is.null(spatial_yield_index)) {
    .gcy_abort(
      c(
        "{.arg spatial_yield_index} is required when
         {.code method = \"index_renormalized\"}.",
        "i" = "Supply a spatial yield-index table or choose
               {.code method = \"uniform_national\"} explicitly."
      ),
      "whep_gridded_yield_missing_index"
    )
  }
  if (identical(method, "uniform_national") && !is.null(spatial_yield_index)) {
    cli::cli_warn(
      "{.arg spatial_yield_index} is ignored under
       {.code method = \"uniform_national\"}.",
      class = c(
        "whep_gridded_yield_unused_index",
        "whep_gridded_yield_warning"
      )
    )
  }
  invisible(NULL)
}

.gcy_check_df <- function(x, required, arg_name) {
  if (!is.data.frame(x)) {
    .gcy_abort(
      "{.arg {arg_name}} must be a data frame or tibble.",
      "whep_gridded_yield_schema"
    )
  }
  missing_cols <- required[!rlang::has_name(x, required)]
  if (length(missing_cols) > 0L) {
    extra <- if (
      "polity_code" %in% missing_cols && rlang::has_name(x, "area_code")
    ) {
      c(
        "i" = "{.fn build_gridded_crop_yield} is polity-native and requires
               {.field polity_code}, not legacy {.field area_code}."
      )
    } else {
      character()
    }
    .gcy_abort(
      c(
        "Missing required {cli::qty(length(missing_cols))}column{?s} in
         {.arg {arg_name}}: {.field {missing_cols}}.",
        extra
      ),
      "whep_gridded_yield_schema"
    )
  }
  invisible(x)
}

.gcy_norm_polity <- function(x, arg_name) {
  if (!is.character(x)) {
    .gcy_abort(
      "{.field polity_code} in {.arg {arg_name}} must be character.",
      "whep_gridded_yield_schema"
    )
  }
  u <- unique(x)
  if (anyNA(u) || any(!nzchar(trimws(u)))) {
    .gcy_abort(
      "{.field polity_code} in {.arg {arg_name}} cannot be missing or blank.",
      "whep_gridded_yield_schema"
    )
  }
  x
}

.gcy_norm_year <- function(x, arg_name) {
  max_int <- .Machine$integer.max
  if (
    !is.numeric(x) ||
      anyNA(x) ||
      any(!is.finite(x)) ||
      any(x != floor(x)) ||
      any(abs(x) > max_int)
  ) {
    .gcy_abort(
      "{.field year} in {.arg {arg_name}} must contain finite whole years.",
      "whep_gridded_yield_measure"
    )
  }
  as.integer(x)
}

.gcy_norm_item_code <- function(x, arg_name) {
  max_int <- .Machine$integer.max
  if (is.integer(x)) {
    if (anyNA(x)) {
      .gcy_abort(
        "{.field item_prod_code} in {.arg {arg_name}} cannot contain NA.",
        "whep_gridded_yield_measure"
      )
    }
    return(x)
  }
  if (is.numeric(x)) {
    if (
      anyNA(x) ||
        any(!is.finite(x)) ||
        any(x != floor(x)) ||
        any(abs(x) > max_int)
    ) {
      .gcy_abort(
        "{.field item_prod_code} in {.arg {arg_name}} must be whole integers.",
        "whep_gridded_yield_measure"
      )
    }
    return(as.integer(x))
  }
  if (is.character(x)) {
    trimmed <- trimws(x)
    if (anyNA(trimmed) || any(!grepl("^[0-9]+$", trimmed))) {
      .gcy_abort(
        "{.field item_prod_code} in {.arg {arg_name}} must be integer codes.",
        "whep_gridded_yield_measure"
      )
    }
    num <- as.numeric(trimmed)
    if (anyNA(num) || any(!is.finite(num)) || any(num > max_int)) {
      .gcy_abort(
        "{.field item_prod_code} in {.arg {arg_name}} must be integer codes.",
        "whep_gridded_yield_measure"
      )
    }
    return(as.integer(num))
  }
  .gcy_abort(
    "{.field item_prod_code} in {.arg {arg_name}} must be integer or numeric.",
    "whep_gridded_yield_measure"
  )
}

.gcy_norm_coord <- function(x, col_name, arg_name) {
  if (!is.numeric(x) || anyNA(x) || any(!is.finite(x))) {
    .gcy_abort(
      "{.field {col_name}} in {.arg {arg_name}} must be finite numeric.",
      "whep_gridded_yield_measure"
    )
  }
  as.numeric(x)
}

.gcy_norm_nonneg <- function(x, col_name, arg_name) {
  if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)) || any(x < 0)) {
    .gcy_abort(
      "{.field {col_name}} in {.arg {arg_name}} must be finite and
       nonnegative.",
      "whep_gridded_yield_measure"
    )
  }
  as.numeric(x)
}

.gcy_norm_regime <- function(x, arg_name) {
  if (!is.character(x)) {
    .gcy_abort(
      "{.field regime} in {.arg {arg_name}} must be non-empty character.",
      "whep_gridded_yield_schema"
    )
  }
  u <- unique(x)
  if (anyNA(u) || any(!nzchar(trimws(u)))) {
    .gcy_abort(
      "{.field regime} in {.arg {arg_name}} must be non-empty character.",
      "whep_gridded_yield_schema"
    )
  }
  x
}

.gcy_check_duplicates <- function(dt, keys, arg_name) {
  n <- nrow(dt)
  if (
    n > 0L &&
      vctrs::vec_duplicate_any(tibble::new_tibble(as.list(dt)[keys], nrow = n))
  ) {
    .gcy_abort(
      "Duplicate keys in {.arg {arg_name}} on {.field {keys}}.",
      "whep_gridded_yield_duplicate"
    )
  }
  invisible(NULL)
}

.gcy_prep_areas <- function(gridded_areas) {
  base_keys <- c("lon", "lat", "polity_code", "year", "item_prod_code")
  .gcy_check_df(gridded_areas, base_keys, "gridded_areas")

  has_rf <- rlang::has_name(gridded_areas, "rainfed_ha")
  has_ir <- rlang::has_name(gridded_areas, "irrigated_ha")
  has_cell <- rlang::has_name(gridded_areas, "cell_area_ha")
  has_area <- rlang::has_name(gridded_areas, "area_ha")
  has_regime <- rlang::has_name(gridded_areas, "regime")

  if (xor(has_rf, has_ir)) {
    .gcy_abort(
      "{.arg gridded_areas} must supply both {.field rainfed_ha} and
       {.field irrigated_ha}, not just one.",
      "whep_gridded_yield_schema"
    )
  }
  is_wide <- has_rf && has_ir
  n_schemas <- as.integer(is_wide) +
    as.integer(has_cell) +
    as.integer(has_area)
  if (n_schemas != 1L) {
    .gcy_abort(
      "{.arg gridded_areas} must supply exactly one area schema:
       {.field rainfed_ha} + {.field irrigated_ha}, {.field cell_area_ha},
       or {.field area_ha}.",
      "whep_gridded_yield_schema"
    )
  }
  if (is_wide && has_regime) {
    .gcy_abort(
      "{.arg gridded_areas} cannot combine {.field regime} with wide
       {.field rainfed_ha}/{.field irrigated_ha} columns.",
      "whep_gridded_yield_schema"
    )
  }

  dt <- data.table::data.table(
    lon = .gcy_norm_coord(gridded_areas$lon, "lon", "gridded_areas"),
    lat = .gcy_norm_coord(gridded_areas$lat, "lat", "gridded_areas"),
    polity_code = .gcy_norm_polity(gridded_areas$polity_code, "gridded_areas"),
    year = .gcy_norm_year(gridded_areas$year, "gridded_areas"),
    item_prod_code = .gcy_norm_item_code(
      gridded_areas$item_prod_code,
      "gridded_areas"
    )
  )

  if (has_regime) {
    data.table::set(
      dt,
      j = "regime",
      value = .gcy_norm_regime(gridded_areas$regime, "gridded_areas")
    )
  }

  if (is_wide) {
    rf <- .gcy_norm_nonneg(
      gridded_areas$rainfed_ha,
      "rainfed_ha",
      "gridded_areas"
    )
    ir <- .gcy_norm_nonneg(
      gridded_areas$irrigated_ha,
      "irrigated_ha",
      "gridded_areas"
    )
    data.table::set(dt, j = "rainfed_ha", value = rf)
    data.table::set(dt, j = "irrigated_ha", value = ir)
    data.table::set(dt, j = "cell_area_ha", value = rf + ir)
  } else {
    area_col <- if (has_cell) "cell_area_ha" else "area_ha"
    data.table::set(
      dt,
      j = "cell_area_ha",
      value = .gcy_norm_nonneg(
        gridded_areas[[area_col]],
        area_col,
        "gridded_areas"
      )
    )
  }

  dup_keys <- if (has_regime) c(base_keys, "regime") else base_keys
  .gcy_check_duplicates(dt, dup_keys, "gridded_areas")

  list(
    dt = dt,
    is_wide = is_wide,
    has_regime = has_regime,
    keep_wide = is_wide
  )
}

.gcy_prep_prod <- function(national_production) {
  req <- c("polity_code", "year", "item_prod_code", "production_t")
  .gcy_check_df(national_production, req, "national_production")

  dt <- data.table::data.table(
    polity_code = .gcy_norm_polity(
      national_production$polity_code,
      "national_production"
    ),
    year = .gcy_norm_year(national_production$year, "national_production"),
    item_prod_code = .gcy_norm_item_code(
      national_production$item_prod_code,
      "national_production"
    ),
    .nat_prod_t = .gcy_norm_nonneg(
      national_production$production_t,
      "production_t",
      "national_production"
    )
  )
  .gcy_check_duplicates(
    dt,
    c("polity_code", "year", "item_prod_code"),
    "national_production"
  )
  dt
}

.gcy_prep_index <- function(spatial_yield_index, areas) {
  req <- c("lon", "lat", "item_prod_code", "yield_index")
  .gcy_check_df(spatial_yield_index, req, "spatial_yield_index")

  if (!is.numeric(spatial_yield_index$yield_index)) {
    .gcy_abort(
      "{.field yield_index} in {.arg spatial_yield_index} must be numeric.",
      "whep_gridded_yield_measure"
    )
  }

  has_year <- rlang::has_name(spatial_yield_index, "year")
  has_polity <- rlang::has_name(spatial_yield_index, "polity_code")
  has_regime <- rlang::has_name(spatial_yield_index, "regime")

  if (has_polity && !has_year) {
    .gcy_abort(
      "{.arg spatial_yield_index} cannot carry {.field polity_code} without
       {.field year}.",
      "whep_gridded_yield_schema"
    )
  }
  if (has_regime && !areas$has_regime && !areas$is_wide) {
    .gcy_abort(
      "{.arg spatial_yield_index} carries {.field regime}, but
       {.arg gridded_areas} has neither {.field regime} nor
       {.field rainfed_ha}/{.field irrigated_ha}.",
      "whep_gridded_yield_schema"
    )
  }

  dt <- data.table::data.table(
    lon = .gcy_norm_coord(
      spatial_yield_index$lon,
      "lon",
      "spatial_yield_index"
    ),
    lat = .gcy_norm_coord(
      spatial_yield_index$lat,
      "lat",
      "spatial_yield_index"
    ),
    item_prod_code = .gcy_norm_item_code(
      spatial_yield_index$item_prod_code,
      "spatial_yield_index"
    ),
    yield_index_raw = as.numeric(spatial_yield_index$yield_index)
  )
  keys <- c("lon", "lat", "item_prod_code")

  if (has_polity) {
    data.table::set(
      dt,
      j = "polity_code",
      value = .gcy_norm_polity(
        spatial_yield_index$polity_code,
        "spatial_yield_index"
      )
    )
    keys <- c(keys, "polity_code")
  }
  if (has_year) {
    data.table::set(
      dt,
      j = "year",
      value = .gcy_norm_year(spatial_yield_index$year, "spatial_yield_index")
    )
    keys <- c(keys, "year")
  }
  if (has_regime) {
    reg_vals <- .gcy_norm_regime(
      spatial_yield_index$regime,
      "spatial_yield_index"
    )
    data.table::set(dt, j = "regime", value = reg_vals)
    keys <- c(keys, "regime")
  }

  .gcy_check_duplicates(dt, keys, "spatial_yield_index")
  list(dt = dt, keys = keys, has_regime = has_regime)
}

.gcy_align_regime <- function(areas, idx) {
  if (is.null(idx) || !idx$has_regime || !areas$is_wide) {
    return(areas)
  }
  base <- areas$dt
  n <- nrow(base)
  row_rep <- rep(seq_len(n), each = 2L)
  long_dt <- data.table::data.table(
    lon = base[["lon"]][row_rep],
    lat = base[["lat"]][row_rep],
    polity_code = base[["polity_code"]][row_rep],
    year = base[["year"]][row_rep],
    item_prod_code = base[["item_prod_code"]][row_rep],
    regime = rep.int(c("rainfed", "irrigated"), n),
    cell_area_ha = as.vector(rbind(
      base[["rainfed_ha"]],
      base[["irrigated_ha"]]
    ))
  )
  list(
    dt = long_dt,
    is_wide = FALSE,
    has_regime = TRUE,
    keep_wide = FALSE
  )
}

.gcy_check_missing_prod <- function(dt, p_pos) {
  miss <- is.na(p_pos)
  if (!any(miss)) {
    return(invisible(NULL))
  }
  n_miss <- sum(miss)
  sample_dt <- vctrs::vec_unique(tibble::new_tibble(
    list(
      polity_code = dt[["polity_code"]][miss],
      year = dt[["year"]][miss],
      item_prod_code = dt[["item_prod_code"]][miss]
    ),
    nrow = n_miss
  ))
  first_keys <- paste(
    sample_dt[["polity_code"]][seq_len(min(5L, nrow(sample_dt)))],
    sample_dt[["year"]][seq_len(min(5L, nrow(sample_dt)))],
    sample_dt[["item_prod_code"]][seq_len(min(5L, nrow(sample_dt)))],
    sep = "/"
  )
  n_grp <- nrow(sample_dt)
  .gcy_abort(
    c(
      "{n_miss} gridded {cli::qty(n_miss)}row{?s} across {n_grp}
       (polity_code, year, item_prod_code) {cli::qty(n_grp)}group{?s} have no
       matching row in {.arg national_production}.",
      "i" = "First unmatched {cli::qty(length(first_keys))}group{?s}:
             {.val {first_keys}}."
    ),
    "whep_gridded_yield_missing_prod"
  )
}

.gcy_check_zero_area <- function(grp_gids, area_tot, prod_dt) {
  nat_p <- prod_dt[[".nat_prod_t"]][grp_gids]
  bad <- area_tot <= 0 & nat_p > 0
  if (!any(bad)) {
    return(invisible(NULL))
  }
  bad_gids <- grp_gids[bad]
  lost_t <- sum(nat_p[bad])
  k_n <- min(5L, length(bad_gids))
  k_idx <- bad_gids[seq_len(k_n)]
  first_keys <- paste(
    prod_dt[["polity_code"]][k_idx],
    prod_dt[["year"]][k_idx],
    prod_dt[["item_prod_code"]][k_idx],
    sep = "/"
  )
  n_bad <- length(bad_gids)
  .gcy_abort(
    c(
      "{n_bad} (polity_code, year, item_prod_code) {cli::qty(n_bad)}group{?s}
       carry positive national production ({signif(lost_t, 4)} t) on zero total
       gridded area.",
      "i" = "First zero-area {cli::qty(length(first_keys))}group{?s}:
             {.val {first_keys}}."
    ),
    "whep_gridded_yield_zero_area"
  )
}

.gcy_solve_uniform <- function(dt, prod_dt, p_pos, nat_prod) {
  area <- dt[["cell_area_ha"]]
  dt_s <- data.table::data.table(.gid = p_pos, area = area)
  grp <- dt_s[, lapply(.SD, sum), by = ".gid", .SDcols = "area"]
  .gcy_check_zero_area(grp[[".gid"]], grp[["area"]], prod_dt)

  tot_by_p <- numeric(nrow(prod_dt))
  tot_by_p[grp[[".gid"]]] <- grp[["area"]]
  area_tot <- tot_by_p[p_pos]
  y <- data.table::fifelse(area > 0 & area_tot > 0, nat_prod / area_tot, 0)
  n <- nrow(dt)
  list(
    yield_t_ha = y,
    production_t = area * y,
    yield_index_raw = rep(NA_real_, n),
    yield_index_used = rep(1, n),
    renorm_factor = rep(1, n),
    index_status = rep("uniform", n)
  )
}

.gcy_solve_indexed <- function(dt, prod_dt, p_pos, nat_prod, idx, bounds) {
  n <- nrow(dt)
  idx_n <- nrow(idx$dt)
  i_pos <- vctrs::vec_match(
    tibble::new_tibble(as.list(dt)[idx$keys], nrow = n),
    tibble::new_tibble(as.list(idx$dt)[idx$keys], nrow = idx_n)
  )
  raw <- idx$dt[["yield_index_raw"]][i_pos]
  is_valid <- is.finite(raw) & raw > 0
  bounded <- raw
  status <- rep("missing_fallback_mean", n)
  status[is_valid] <- "observed"

  if (!is.null(bounds)) {
    is_low <- is_valid & raw < bounds[1L]
    is_high <- is_valid & raw > bounds[2L]
    bounded[is_low] <- bounds[1L]
    bounded[is_high] <- bounds[2L]
    status[is_low] <- "clipped_low"
    status[is_high] <- "clipped_high"
  }

  area <- dt[["cell_area_ha"]]
  valid_area <- data.table::fifelse(is_valid, area, 0)
  valid_w <- data.table::fifelse(is_valid, area * bounded, 0)

  dt_s <- data.table::data.table(
    .gid = p_pos,
    area = area,
    valid_area = valid_area,
    valid_w = valid_w
  )
  grp <- dt_s[,
    lapply(.SD, sum),
    by = ".gid",
    .SDcols = c("area", "valid_area", "valid_w")
  ]
  grp_gids <- grp[[".gid"]]
  .gcy_check_zero_area(grp_gids, grp[["area"]], prod_dt)

  n_prod <- nrow(prod_dt)
  has_valid_g <- grp[["valid_area"]] > 0
  fallback_g <- data.table::fifelse(
    has_valid_g,
    grp[["valid_w"]] / grp[["valid_area"]],
    1
  )
  w_tot_g <- data.table::fifelse(
    has_valid_g & grp[["area"]] == grp[["valid_area"]],
    grp[["valid_w"]],
    grp[["area"]] * fallback_g
  )
  area_tot_p <- numeric(n_prod)
  fallback_p <- numeric(n_prod)
  has_valid_p <- logical(n_prod)
  w_tot_p <- numeric(n_prod)
  area_tot_p[grp_gids] <- grp[["area"]]
  fallback_p[grp_gids] <- fallback_g
  has_valid_p[grp_gids] <- has_valid_g
  w_tot_p[grp_gids] <- w_tot_g

  idx_used <- data.table::fifelse(is_valid, bounded, fallback_p[p_pos])
  status[!is_valid & !has_valid_p[p_pos]] <- "all_missing_uniform"
  w_tot <- w_tot_p[p_pos]

  y <- data.table::fifelse(
    area > 0 & w_tot > 0,
    (nat_prod / w_tot) * idx_used,
    0
  )
  renorm <- data.table::fifelse(w_tot > 0, area_tot_p[p_pos] / w_tot, 1)

  needs_scale <- !is.finite(grp[["valid_w"]]) |
    !is.finite(w_tot_g) |
    (has_valid_g &
      (grp[["valid_w"]] == 0 |
        grp[["valid_w"]] > 1e150 |
        grp[["valid_w"]] < 1e-150))
  if (any(needs_scale)) {
    rescaled <- .gcy_rescale_extreme_groups(
      grp_gids = grp_gids,
      needs_scale = needs_scale,
      p_pos = p_pos,
      area = area,
      is_valid = is_valid,
      bounded = bounded,
      nat_prod = nat_prod,
      idx_used = idx_used,
      y = y,
      renorm = renorm
    )
    idx_used <- rescaled$idx_used
    y <- rescaled$y
    renorm <- rescaled$renorm
  }

  list(
    yield_t_ha = y,
    production_t = area * y,
    yield_index_raw = raw,
    yield_index_used = idx_used,
    renorm_factor = renorm,
    index_status = status
  )
}

.gcy_rescale_extreme_groups <- function(
  grp_gids,
  needs_scale,
  p_pos,
  area,
  is_valid,
  bounded,
  nat_prod,
  idx_used,
  y,
  renorm
) {
  bad_gids <- grp_gids[needs_scale]
  for (g in bad_gids) {
    rows_g <- which(p_pos == g)
    a_g <- area[rows_g]
    v_g <- is_valid[rows_g]
    v_pos <- v_g & a_g > 0
    if (!any(v_pos)) {
      next
    }
    b_g <- bounded[rows_g]
    s_g <- max(b_g[v_pos])
    b_sc <- dplyr::if_else(v_pos, b_g / s_g, 0)
    a_tot <- sum(a_g)
    va_tot <- sum(a_g[v_pos])
    vw_sc <- sum(a_g[v_pos] * b_sc[v_pos])
    fb_sc <- vw_sc / va_tot
    w_tot_sc <- if (a_tot == va_tot) vw_sc else a_tot * fb_sc
    idx_sc <- dplyr::if_else(v_g, b_sc, fb_sc)
    idx_used[rows_g] <- dplyr::if_else(v_g, b_g, fb_sc * s_g)
    y[rows_g] <- dplyr::if_else(
      a_g > 0 & w_tot_sc > 0,
      (nat_prod[rows_g] / w_tot_sc) * idx_sc,
      0
    )
    renorm[rows_g] <- if (w_tot_sc > 0) (a_tot / w_tot_sc) / s_g else 1
  }
  list(idx_used = idx_used, y = y, renorm = renorm)
}

.gcy_finalize_output <- function(dt, solved, method, has_regime, keep_wide) {
  n <- nrow(dt)
  base_cols <- c(
    "lon",
    "lat",
    "polity_code",
    "year",
    "item_prod_code",
    if (has_regime) "regime",
    if (keep_wide) c("rainfed_ha", "irrigated_ha"),
    "cell_area_ha"
  )
  out_cols <- c(
    as.list(dt)[base_cols],
    solved,
    list(method_crop_yield = rep(method, n))
  )
  tibble::new_tibble(out_cols, nrow = n)
}

.gcy_empty_result <- function(has_regime, keep_wide) {
  cols <- list(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    year = integer(),
    item_prod_code = integer()
  )
  if (has_regime) {
    cols$regime <- character()
  }
  if (keep_wide) {
    cols$rainfed_ha <- numeric()
    cols$irrigated_ha <- numeric()
  }
  cols$cell_area_ha <- numeric()
  cols$yield_t_ha <- numeric()
  cols$production_t <- numeric()
  cols$yield_index_raw <- numeric()
  cols$yield_index_used <- numeric()
  cols$renorm_factor <- numeric()
  cols$index_status <- character()
  cols$method_crop_yield <- character()
  tibble::as_tibble(cols)
}
