#' Diagnose area shifts and polity coverage between centroid and fraction grids
#'
#' @description
#' Offline diagnostic comparing a centroid cell-to-polity crosswalk
#' (`cell_area_frac = 1`, where each border cell belongs wholly to one polity)
#' against a fractional cell-to-polity crosswalk (such as the
#' `spatialize-cell-polity-fraction` pin, where border cells split across
#' polities by `polity_frac` or `cell_area_frac`).
#'
#' Two diagnostic bases are supported (`whep#1334`):
#'
#' - `"cell"`: `area_tbl` carries physical gridded cell areas (`lon`, `lat`,
#'   and a numeric area column such as `cropland_ha`, `pasture_ha`, or
#'   `rangeland_ha`). Each cell's area is attributed to polities by `1` on
#'   `centroid_grid` and by the polity share on `fraction_grid`. On cells
#'   shared by both grids whose shares sum to 1, global mass is conserved and
#'   the diagnostic quantifies the exact area reattributed across polities at
#'   border cells.
#' - `"polity"`: `area_tbl` carries national/polity totals (the grid's
#'   territorial key, `polity_code` or `area_code`, and a numeric area column
#'   such as `harvested_area_ha`). Each polity's total is distributed across
#'   its cells in proportion to `cell_weights * share` (or uniform cell weights
#'   when `cell_weights = NULL`), quantifying coverage gains and losses
#'   (including zero-cell areas per `whep#695`) and the area relocated across
#'   border and interior cells while conserving each covered polity's total.
#'
#' @param area_tbl Data frame of cell-level or polity-level areas for a single
#'   year (or year-less). Multiple rows per cell or per polity within one year
#'   are summed. Multi-year tables abort so years are never summed silently.
#' @param centroid_grid Data frame representing the centroid crosswalk with
#'   `lon`, `lat`, and either `polity_code` or `area_code`. Each `(lon, lat)`
#'   cell must appear at most once. If a share column is absent, `1` is used
#'   explicitly; if present, every share must equal `1` within `tol`.
#' @param fraction_grid Data frame representing the fractional crosswalk with
#'   `lon`, `lat`, the same territorial key as `centroid_grid`, and a polity
#'   share column (`cell_area_frac`, `polity_frac`, `area_frac`, or
#'   `country_frac`) with values in `[0, 1]`.
#' @param area_col Optional character scalar naming the numeric non-negative
#'   area column in `area_tbl`. When `NULL`, auto-detects a unique match among
#'   `harvested_area_ha`, `cropland_ha`, `pasture_ha`, `rangeland_ha`,
#'   `grass_ha`, and `area_ha`.
#' @param basis Character scalar selecting the diagnostic basis: `"auto"`
#'   (default, inferred from `area_tbl` columns), `"cell"`, or `"polity"`.
#' @param cell_weights Optional data frame with `lon`, `lat`, and one numeric
#'   non-negative weight column used only under `basis = "polity"` to weight
#'   each polity's cells before share scaling. Must be `NULL` under
#'   `basis = "cell"`.
#' @param reporting_polities Optional vector of reporting polity codes (same
#'   type as the grid key) to include in coverage accounting so zero-cell
#'   reporting areas appear with `coverage_status = "zero_both"`.
#' @param tol Positive finite numeric tolerance for mass-conservation and
#'   per-cell share-sum checks. Defaults to `1e-6`.
#'
#' @return A [tibble::tibble()] with one row per polity across the union of
#'   `centroid_grid`, `fraction_grid`, `area_tbl` (under `"polity"`), and
#'   `reporting_polities`, containing the territorial key (`polity_code` or
#'   `area_code`), `coverage_status` (`"both"`, `"gained"`, `"lost"`, or
#'   `"zero_both"`), `n_cells_centroid`, `n_cells_fraction`,
#'   `equiv_cells_fraction`, `n_split_cells`, `reported_area`, `area_centroid`,
#'   `area_fraction`, `area_delta`, `area_rel_delta`, `border_area_centroid`,
#'   `border_area_fraction`, `border_area_delta`, and `cell_abs_shift`.
#'   Carries a `summary` attribute (`attr(x, "summary")`) with global totals,
#'   split-border-cell counts, shifted-area totals, coverage vectors, and
#'   mass-conservation flags (`mass_conserved`, `shared_cell_mass_conserved`).
#'
#' @export
#'
#' @examples
#' area_ex <- tibble::tribble(
#'   ~lon,  ~lat,  ~cropland_ha,
#'   0.25,  50.25, 1000,
#'   0.75,  50.25, 500,
#'   1.25,  50.25, 800
#' )
#' cent_ex <- tibble::tribble(
#'   ~lon,  ~lat,  ~polity_code,
#'   0.25,  50.25, "AAA-1900-2025",
#'   0.75,  50.25, "AAA-1900-2025",
#'   1.25,  50.25, "BBB-1900-2025"
#' )
#' frac_ex <- tibble::tribble(
#'   ~lon,  ~lat,  ~polity_code,    ~polity_frac,
#'   0.25,  50.25, "AAA-1900-2025", 1.0,
#'   0.75,  50.25, "AAA-1900-2025", 0.6,
#'   0.75,  50.25, "BBB-1900-2025", 0.4,
#'   1.25,  50.25, "BBB-1900-2025", 1.0
#' )
#' diag <- diagnose_grid_polity_shift(area_ex, cent_ex, frac_ex)
#' diag[, c("polity_code", "area_centroid", "area_fraction", "area_delta")]
#' attr(diag, "summary")[c("n_split_border_cells", "total_shifted_area")]
diagnose_grid_polity_shift <- function(
  area_tbl,
  centroid_grid,
  fraction_grid,
  area_col = NULL,
  basis = c("auto", "cell", "polity"),
  cell_weights = NULL,
  reporting_polities = NULL,
  tol = 1e-6
) {
  basis <- rlang::arg_match(basis)
  tol <- .sgp_validate_tol(tol)
  geo_col <- .sgp_resolve_geo_col(centroid_grid, fraction_grid)
  basis <- .sgp_resolve_basis(area_tbl, geo_col, basis)
  area_col <- .sgp_resolve_area_col(area_tbl, area_col)
  .sgp_check_single_year(area_tbl, "area_tbl")

  if (identical(basis, "cell") && !is.null(cell_weights)) {
    cli::cli_abort(
      paste0(
        "{.arg cell_weights} is only used under {.code basis = \"polity\"}; ",
        "omit it when {.arg area_tbl} is cell-level."
      ),
      class = "whep_grid_diag_unused_weights"
    )
  }

  cent <- .sgp_prep_centroid_grid(centroid_grid, geo_col, tol)
  frac <- .sgp_prep_fraction_grid(fraction_grid, geo_col, tol)
  geom <- .sgp_grid_geometry(cent, frac)

  extra_pols <- .sgp_coerce_reporting(reporting_polities, geo_col)
  if (identical(basis, "cell")) {
    area_cell <- .sgp_prep_area_cell(area_tbl, area_col)
    pols <- .sgp_all_polities(cent$geo, frac$geo, extra_pols, geo_col)
    cov <- .sgp_polity_coverage(pols, cent, frac, geom)
    shift <- .sgp_compute_cell_shift(area_cell, cent, frac, geom, pols, tol)
  } else {
    area_pol <- .sgp_prep_area_polity(area_tbl, geo_col, area_col)
    weights <- .sgp_prep_cell_weights(cell_weights)
    pols <- .sgp_all_polities(
      cent$geo,
      frac$geo,
      c(area_pol$geo, extra_pols),
      geo_col
    )
    cov <- .sgp_polity_coverage(pols, cent, frac, geom)
    shift <- .sgp_compute_polity_shift(
      area_pol,
      cent,
      frac,
      weights,
      geom,
      pols,
      tol
    )
  }

  meta <- list(basis = basis, geo_col = geo_col, area_col = area_col)
  .sgp_assemble_output(pols, geo_col, cov, shift, geom, meta)
}

.sgp_share_cols <- function() {
  c("cell_area_frac", "polity_frac", "area_frac", "country_frac")
}

.sgp_non_share_cols <- function() {
  c("landfrac", "land_frac", "land_fraction", "cell_land_frac", "icwtr")
}

.sgp_default_area_cols <- function() {
  c(
    "harvested_area_ha",
    "cropland_ha",
    "pasture_ha",
    "rangeland_ha",
    "grass_ha",
    "area_ha"
  )
}

.sgp_validate_tol <- function(tol) {
  if (
    !is.numeric(tol) ||
      length(tol) != 1L ||
      is.na(tol) ||
      !is.finite(tol) ||
      tol <= 0
  ) {
    cli::cli_abort(
      "{.arg tol} must be a single positive finite number.",
      class = "whep_grid_diag_schema"
    )
  }
  as.double(tol)
}

.sgp_resolve_geo_col <- function(centroid_grid, fraction_grid) {
  if (!is.data.frame(centroid_grid)) {
    cli::cli_abort(
      "{.arg centroid_grid} must be a data frame.",
      class = "whep_grid_diag_schema"
    )
  }
  if (!is.data.frame(fraction_grid)) {
    cli::cli_abort(
      "{.arg fraction_grid} must be a data frame.",
      class = "whep_grid_diag_schema"
    )
  }
  has_pol_c <- rlang::has_name(centroid_grid, "polity_code")
  has_pol_f <- rlang::has_name(fraction_grid, "polity_code")
  if (has_pol_c && has_pol_f) {
    return("polity_code")
  }
  has_area_c <- rlang::has_name(centroid_grid, "area_code")
  has_area_f <- rlang::has_name(fraction_grid, "area_code")
  if (has_area_c && has_area_f && !has_pol_c && !has_pol_f) {
    return("area_code")
  }
  keys_c <- intersect(c("polity_code", "area_code"), names(centroid_grid))
  keys_f <- intersect(c("polity_code", "area_code"), names(fraction_grid))
  cli::cli_abort(
    c(
      paste0(
        "{.arg centroid_grid} and {.arg fraction_grid} must share the same ",
        "territorial key ({.field polity_code} or {.field area_code})."
      ),
      i = paste0(
        "Found {.field {keys_c}} in {.arg centroid_grid} and ",
        "{.field {keys_f}} in {.arg fraction_grid}."
      )
    ),
    class = "whep_grid_diag_key_mismatch"
  )
}

.sgp_resolve_basis <- function(area_tbl, geo_col, basis) {
  if (!is.data.frame(area_tbl)) {
    cli::cli_abort(
      "{.arg area_tbl} must be a data frame.",
      class = "whep_grid_diag_schema"
    )
  }
  has_coords <- rlang::has_name(area_tbl, "lon") &&
    rlang::has_name(area_tbl, "lat")
  has_geo <- rlang::has_name(area_tbl, geo_col)

  if (identical(basis, "auto")) {
    if (has_coords && !has_geo) {
      return("cell")
    }
    if (has_geo && !has_coords) {
      return("polity")
    }
    if (has_coords && has_geo) {
      cli::cli_abort(
        paste0(
          "{.arg area_tbl} carries both coordinates ({.field lon}, ",
          "{.field lat}) and {.field {geo_col}}; pass {.code basis = \"cell\"}",
          " or {.code basis = \"polity\"} explicitly."
        ),
        class = "whep_grid_diag_basis"
      )
    }
    cli::cli_abort(
      paste0(
        "{.arg area_tbl} must carry either ({.field lon}, {.field lat}) or ",
        "{.field {geo_col}}."
      ),
      class = "whep_grid_diag_schema"
    )
  }

  if (identical(basis, "cell") && !has_coords) {
    cli::cli_abort(
      paste0(
        "{.arg area_tbl} must carry {.field lon} and {.field lat} when ",
        "{.code basis = \"cell\"}."
      ),
      class = "whep_grid_diag_schema"
    )
  }
  if (identical(basis, "polity") && !has_geo) {
    cli::cli_abort(
      paste0(
        "{.arg area_tbl} must carry {.field {geo_col}} when ",
        "{.code basis = \"polity\"}."
      ),
      class = "whep_grid_diag_schema"
    )
  }
  basis
}

.sgp_resolve_area_col <- function(area_tbl, area_col) {
  if (!is.null(area_col)) {
    if (!rlang::is_string(area_col) || !nzchar(area_col)) {
      cli::cli_abort(
        "{.arg area_col} must be a single non-empty column name.",
        class = "whep_grid_diag_area_col"
      )
    }
    if (!rlang::has_name(area_tbl, area_col)) {
      cli::cli_abort(
        "Column {.field {area_col}} not found in {.arg area_tbl}.",
        class = "whep_grid_diag_area_col"
      )
    }
    return(area_col)
  }

  found <- intersect(.sgp_default_area_cols(), names(area_tbl))
  if (length(found) == 1L) {
    return(found[[1L]])
  }
  if (length(found) > 1L) {
    cli::cli_abort(
      paste0(
        "{.arg area_tbl} carries multiple candidate area columns ",
        "({.field {found}}); specify {.arg area_col} explicitly."
      ),
      class = "whep_grid_diag_area_col"
    )
  }
  cli::cli_abort(
    paste0(
      "Could not detect an area column in {.arg area_tbl}; pass ",
      "{.arg area_col} explicitly."
    ),
    class = "whep_grid_diag_area_col"
  )
}

.sgp_check_single_year <- function(tbl, arg) {
  if (!rlang::has_name(tbl, "year") || nrow(tbl) == 0L) {
    return(invisible(NULL))
  }
  yrs <- unique(tbl[["year"]][!is.na(tbl[["year"]])])
  if (length(yrs) > 1L) {
    yr_min <- min(yrs)
    yr_max <- max(yrs)
    cli::cli_abort(
      paste0(
        "{.arg {arg}} spans {length(yrs)} years ({yr_min} to {yr_max}); ",
        "filter to a single year before diagnosing grid shifts."
      ),
      class = "whep_grid_diag_multi_year"
    )
  }
  invisible(NULL)
}

.sgp_validate_coords <- function(df, arg) {
  missing <- setdiff(c("lon", "lat"), names(df))
  if (length(missing) > 0L) {
    cli::cli_abort(
      paste0(
        "{cli::qty(length(missing))}{.arg {arg}} is missing required ",
        "coordinate column{?s}: {.field {missing}}."
      ),
      class = "whep_grid_diag_schema"
    )
  }
  lon <- df[["lon"]]
  lat <- df[["lat"]]
  if (!is.numeric(lon) || anyNA(lon) || any(!is.finite(lon))) {
    cli::cli_abort(
      "{.field lon} in {.arg {arg}} must contain finite non-NA numbers.",
      class = "whep_grid_diag_schema"
    )
  }
  if (!is.numeric(lat) || anyNA(lat) || any(!is.finite(lat))) {
    cli::cli_abort(
      "{.field lat} in {.arg {arg}} must contain finite non-NA numbers.",
      class = "whep_grid_diag_schema"
    )
  }
  invisible(NULL)
}

.sgp_cell_key <- function(lon, lat) {
  if (length(lon) == 0L) {
    return(character(0L))
  }
  sprintf("%.6f_%.6f", as.double(lon), as.double(lat))
}

.sgp_coerce_geo <- function(x, geo_col, arg) {
  if (identical(geo_col, "polity_code")) {
    if (!is.character(x) || anyNA(x) || any(!nzchar(trimws(x)))) {
      cli::cli_abort(
        "{.field polity_code} in {.arg {arg}} must be non-empty strings.",
        class = "whep_grid_diag_schema"
      )
    }
    return(as.character(x))
  }
  if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)) || any(x != floor(x))) {
    cli::cli_abort(
      "{.field area_code} in {.arg {arg}} must be finite non-NA integers.",
      class = "whep_grid_diag_schema"
    )
  }
  as.integer(x)
}

.sgp_coerce_reporting <- function(reporting_polities, geo_col) {
  if (is.null(reporting_polities)) {
    return(if (identical(geo_col, "polity_code")) character(0L) else integer())
  }
  .sgp_coerce_geo(reporting_polities, geo_col, "reporting_polities")
}

.sgp_validate_nonneg_num <- function(x, col, arg) {
  if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)) || any(x < 0)) {
    cli::cli_abort(
      paste0(
        "{.field {col}} in {.arg {arg}} must contain finite non-negative ",
        "numbers."
      ),
      class = "whep_grid_diag_invalid_area"
    )
  }
  as.double(x)
}

.sgp_prep_centroid_grid <- function(centroid_grid, geo_col, tol) {
  .sgp_validate_coords(centroid_grid, "centroid_grid")
  geo <- .sgp_coerce_geo(centroid_grid[[geo_col]], geo_col, "centroid_grid")
  ck <- .sgp_cell_key(centroid_grid[["lon"]], centroid_grid[["lat"]])

  if (anyDuplicated(ck) > 0L) {
    n_dup <- sum(duplicated(ck))
    cli::cli_abort(
      paste0(
        "{.arg centroid_grid} has {n_dup} duplicate cell row{?s}; a centroid ",
        "grid must assign each (lon, lat) cell to at most one polity."
      ),
      class = "whep_grid_diag_centroid_dup"
    )
  }

  share_hit <- intersect(.sgp_share_cols(), names(centroid_grid))
  if (length(share_hit) > 0L) {
    scol <- share_hit[[1L]]
    sval <- centroid_grid[[scol]]
    if (
      !is.numeric(sval) ||
        anyNA(sval) ||
        any(!is.finite(sval)) ||
        any(abs(sval - 1) > tol)
    ) {
      cli::cli_abort(
        paste0(
          "{.field {scol}} in {.arg centroid_grid} must equal 1 for every ",
          "cell (within {.val {tol}})."
        ),
        class = "whep_grid_diag_invalid_share"
      )
    }
  }

  list(ck = ck, geo = geo, share = rep(1, length(ck)))
}

.sgp_prep_fraction_grid <- function(fraction_grid, geo_col, tol) {
  .sgp_validate_coords(fraction_grid, "fraction_grid")
  geo <- .sgp_coerce_geo(fraction_grid[[geo_col]], geo_col, "fraction_grid")
  ck <- .sgp_cell_key(fraction_grid[["lon"]], fraction_grid[["lat"]])

  share_hit <- intersect(.sgp_share_cols(), names(fraction_grid))
  if (length(share_hit) == 0L) {
    wrong <- intersect(.sgp_non_share_cols(), names(fraction_grid))
    accepted <- .sgp_share_cols()
    detail <- if (length(wrong) > 0L) {
      paste0(
        "{.field {wrong}} {?is/are} a physical land fraction, not a ",
        "cell-polity share."
      )
    } else {
      "Expected one of {.field {accepted}}."
    }
    cli::cli_abort(
      c(
        "{.arg fraction_grid} is missing a polity share column.",
        x = detail
      ),
      class = "whep_grid_diag_missing_share"
    )
  }

  scol <- share_hit[[1L]]
  share <- fraction_grid[[scol]]
  if (
    !is.numeric(share) ||
      anyNA(share) ||
      any(!is.finite(share)) ||
      any(share < -tol | share > 1 + tol)
  ) {
    cli::cli_abort(
      paste0(
        "{.field {scol}} in {.arg fraction_grid} must contain finite shares ",
        "in [0, 1]."
      ),
      class = "whep_grid_diag_invalid_share"
    )
  }
  share <- pmin(pmax(as.double(share), 0), 1)

  pair_key <- paste0(ck, "\r", geo)
  if (anyDuplicated(pair_key) > 0L) {
    n_dup <- sum(duplicated(pair_key))
    cli::cli_abort(
      paste0(
        "{.arg fraction_grid} has {n_dup} duplicate (lon, lat, ",
        "{.field {geo_col}}) {cli::qty(n_dup)}row{?s}."
      ),
      class = "whep_grid_diag_fraction_dup"
    )
  }

  list(ck = ck, geo = geo, share = share, share_col = scol)
}

.sgp_prep_area_cell <- function(area_tbl, area_col) {
  .sgp_validate_coords(area_tbl, "area_tbl")
  vals <- .sgp_validate_nonneg_num(area_tbl[[area_col]], area_col, "area_tbl")
  ck <- .sgp_cell_key(area_tbl[["lon"]], area_tbl[["lat"]])
  uniq_ck <- unique(ck)
  list(ck = uniq_ck, area = .sgp_sum_by(vals, ck, uniq_ck))
}

.sgp_prep_area_polity <- function(area_tbl, geo_col, area_col) {
  geo <- .sgp_coerce_geo(area_tbl[[geo_col]], geo_col, "area_tbl")
  vals <- .sgp_validate_nonneg_num(area_tbl[[area_col]], area_col, "area_tbl")
  uniq_geo <- unique(geo)
  list(geo = uniq_geo, area = .sgp_sum_by(vals, geo, uniq_geo))
}

.sgp_prep_cell_weights <- function(cell_weights) {
  if (is.null(cell_weights)) {
    return(NULL)
  }
  if (!is.data.frame(cell_weights)) {
    cli::cli_abort(
      "{.arg cell_weights} must be a data frame or NULL.",
      class = "whep_grid_diag_schema"
    )
  }
  .sgp_check_single_year(cell_weights, "cell_weights")
  .sgp_validate_coords(cell_weights, "cell_weights")
  val_cols <- setdiff(names(cell_weights), c("lon", "lat", "year"))
  num_cols <- val_cols[vapply(
    val_cols,
    function(nm) is.numeric(cell_weights[[nm]]),
    logical(1L)
  )]
  if (length(num_cols) != 1L) {
    cli::cli_abort(
      paste0(
        "{.arg cell_weights} must have exactly one numeric weight column ",
        "besides {.field lon}, {.field lat}, and optional {.field year}."
      ),
      class = "whep_grid_diag_schema"
    )
  }
  wcol <- num_cols[[1L]]
  vals <- .sgp_validate_nonneg_num(cell_weights[[wcol]], wcol, "cell_weights")
  ck <- .sgp_cell_key(cell_weights[["lon"]], cell_weights[["lat"]])
  uniq_ck <- unique(ck)
  list(ck = uniq_ck, weight = .sgp_sum_by(vals, ck, uniq_ck))
}

.sgp_all_polities <- function(cent_geo, frac_geo, extra_geo, geo_col) {
  raw <- unique(c(cent_geo, frac_geo, extra_geo))
  if (length(raw) == 0L) {
    return(if (identical(geo_col, "polity_code")) character(0L) else integer())
  }
  sort(raw)
}

.sgp_sum_by <- function(vals, keys, levels) {
  out <- numeric(length(levels))
  if (length(vals) == 0L || length(levels) == 0L) {
    return(out)
  }
  idx <- match(keys, levels)
  keep <- !is.na(idx)
  if (!any(keep)) {
    return(out)
  }
  agg <- rowsum(vals[keep], idx[keep], reorder = FALSE)
  out[as.integer(rownames(agg))] <- as.numeric(agg[, 1L])
  out
}

.sgp_grid_geometry <- function(cent, frac) {
  cent_cells <- cent$ck
  pos_idx <- frac$share > 0
  pos_ck <- frac$ck[pos_idx]
  pos_geo <- frac$geo[pos_idx]
  frac_cells <- unique(pos_ck)

  shared <- intersect(cent_cells, frac_cells)
  cent_only <- setdiff(cent_cells, frac_cells)
  frac_only <- setdiff(frac_cells, cent_cells)

  n_pol_cell <- as.integer(.sgp_sum_by(
    rep(1, length(pos_ck)),
    pos_ck,
    frac_cells
  ))
  split_cells <- frac_cells[n_pol_cell > 1L]
  single_cells <- frac_cells[n_pol_cell == 1L]
  max_pols <- if (length(n_pol_cell) == 0L) 0L else max(n_pol_cell)

  share_sums <- .sgp_sum_by(frac$share, frac$ck, unique(frac$ck))
  max_res <- if (length(share_sums) == 0L) 0 else max(abs(share_sums - 1))

  n_reassigned <- .sgp_count_reassigned(single_cells, cent, pos_ck, pos_geo)

  list(
    cent_cells = cent_cells,
    frac_cells = frac_cells,
    shared_cells = shared,
    cent_only_cells = cent_only,
    frac_only_cells = frac_only,
    split_cells = split_cells,
    max_polities_per_cell = max_pols,
    max_share_sum_residual = max_res,
    n_reassigned_single_cells = n_reassigned
  )
}

.sgp_count_reassigned <- function(single_cells, cent, pos_ck, pos_geo) {
  both_single <- intersect(single_cells, cent$ck)
  if (length(both_single) == 0L) {
    return(0L)
  }
  g_cent <- cent$geo[match(both_single, cent$ck)]
  g_frac <- pos_geo[match(both_single, pos_ck)]
  as.integer(sum(g_cent != g_frac))
}

.sgp_polity_coverage <- function(pols, cent, frac, geom) {
  n_cent <- as.integer(.sgp_sum_by(rep(1, length(cent$geo)), cent$geo, pols))
  pos <- frac$share > 0
  n_frac <- as.integer(.sgp_sum_by(
    rep(1, sum(pos)),
    frac$geo[pos],
    pols
  ))
  equiv_frac <- .sgp_sum_by(frac$share, frac$geo, pols)

  in_split <- pos & (frac$ck %in% geom$split_cells)
  n_split <- as.integer(.sgp_sum_by(
    rep(1, sum(in_split)),
    frac$geo[in_split],
    pols
  ))

  status <- rep("zero_both", length(pols))
  status[n_cent > 0L & n_frac > 0L] <- "both"
  status[n_cent == 0L & n_frac > 0L] <- "gained"
  status[n_cent > 0L & n_frac == 0L] <- "lost"

  list(
    status = status,
    n_cells_centroid = n_cent,
    n_cells_fraction = n_frac,
    equiv_cells_fraction = equiv_frac,
    n_split_cells = n_split
  )
}

.sgp_pair_diff <- function(
  cent_ck,
  cent_geo,
  cent_a,
  frac_ck,
  frac_geo,
  frac_a
) {
  cent_pk <- if (length(cent_ck) == 0L) {
    character(0L)
  } else {
    paste0(cent_ck, "\r", cent_geo)
  }
  frac_pk <- if (length(frac_ck) == 0L) {
    character(0L)
  } else {
    paste0(frac_ck, "\r", frac_geo)
  }

  all_pk <- unique(c(cent_pk, frac_pk))
  if (length(all_pk) == 0L) {
    return(list(
      ck = character(0L),
      geo = cent_geo[0L],
      a_cent = numeric(0L),
      a_frac = numeric(0L),
      abs_diff = numeric(0L)
    ))
  }

  comb_pk <- c(cent_pk, frac_pk)
  comb_ck <- c(cent_ck, frac_ck)
  comb_geo <- c(cent_geo, frac_geo)
  first_idx <- match(all_pk, comb_pk)

  a_cent <- .sgp_sum_by(cent_a, cent_pk, all_pk)
  a_frac <- .sgp_sum_by(frac_a, frac_pk, all_pk)

  list(
    ck = comb_ck[first_idx],
    geo = comb_geo[first_idx],
    a_cent = a_cent,
    a_frac = a_frac,
    abs_diff = abs(a_frac - a_cent)
  )
}

.sgp_compute_cell_shift <- function(area_cell, cent, frac, geom, pols, tol) {
  c_val <- area_cell$area[match(cent$ck, area_cell$ck)]
  c_val[is.na(c_val)] <- 0
  cent_a <- c_val * cent$share

  f_val <- area_cell$area[match(frac$ck, area_cell$ck)]
  f_val[is.na(f_val)] <- 0
  frac_a <- f_val * frac$share

  area_c <- .sgp_sum_by(cent_a, cent$geo, pols)
  area_f <- .sgp_sum_by(frac_a, frac$geo, pols)

  cent_in_sp <- cent$ck %in% geom$split_cells
  frac_in_sp <- frac$ck %in% geom$split_cells
  bord_c <- .sgp_sum_by(cent_a[cent_in_sp], cent$geo[cent_in_sp], pols)
  bord_f <- .sgp_sum_by(frac_a[frac_in_sp], frac$geo[frac_in_sp], pols)

  pd <- .sgp_pair_diff(cent$ck, cent$geo, cent_a, frac$ck, frac$geo, frac_a)
  cell_abs_p <- .sgp_sum_by(pd$abs_diff, pd$geo, pols)

  in_shared_pd <- pd$ck %in% geom$shared_cells
  tot_shift <- 0.5 * sum(pd$abs_diff[in_shared_pd])

  sh_c <- .sgp_sum_by(
    cent_a[cent$ck %in% geom$shared_cells],
    cent$geo[cent$ck %in% geom$shared_cells],
    pols
  )
  sh_f <- .sgp_sum_by(
    frac_a[frac$ck %in% geom$shared_cells],
    frac$geo[frac$ck %in% geom$shared_cells],
    pols
  )
  net_pol_shift <- 0.5 * sum(abs(sh_f - sh_c))

  ct_c <- .sgp_sum_by(cent_a, cent$ck, geom$shared_cells)
  ct_f <- .sgp_sum_by(frac_a, frac$ck, geom$shared_cells)
  cell_tot_shift <- 0.5 * sum(abs(ct_f - ct_c))

  tot_in <- sum(area_cell$area)
  tot_c <- sum(cent_a)
  tot_f <- sum(frac_a)
  sh_tot_c <- sum(sh_c)
  sh_tot_f <- sum(sh_f)
  sh_diff <- sh_tot_f - sh_tot_c
  net_diff <- tot_f - tot_c

  drop_area <- sum(area_cell$area[area_cell$ck %in% geom$cent_only_cells])
  add_area <- sum(area_cell$area[area_cell$ck %in% geom$frac_only_cells])
  ungrid_c <- sum(area_cell$area[!(area_cell$ck %in% geom$cent_cells)])
  ungrid_f <- sum(area_cell$area[!(area_cell$ck %in% geom$frac_cells)])

  sh_ok <- abs(sh_diff) <= tol * max(1, sh_tot_c) &&
    geom$max_share_sum_residual <= tol
  gl_ok <- sh_ok && abs(net_diff) <= tol * max(1, tot_c)

  list(
    reported_area = rep(NA_real_, length(pols)),
    area_centroid = area_c,
    area_fraction = area_f,
    border_area_centroid = bord_c,
    border_area_fraction = bord_f,
    cell_abs_shift = cell_abs_p,
    totals = list(
      total_area_input = tot_in,
      total_area_centroid = tot_c,
      total_area_fraction = tot_f,
      net_global_diff = net_diff,
      shared_cell_mass_diff = sh_diff,
      dropped_grid_cell_area = drop_area,
      added_grid_cell_area = add_area,
      unallocated_area_centroid = ungrid_c,
      unallocated_area_fraction = ungrid_f,
      total_shifted_area = tot_shift,
      net_polity_shifted_area = net_pol_shift,
      cell_total_shifted_area = cell_tot_shift,
      shifted_area_share = if (sh_tot_c > 0) tot_shift / sh_tot_c else 0,
      mass_conserved = gl_ok,
      shared_cell_mass_conserved = sh_ok
    )
  )
}

.sgp_alloc_polity_grid <- function(grid, weights, rep_area, pols) {
  base_w <- if (is.null(weights)) {
    rep(1, length(grid$ck))
  } else {
    w <- weights$weight[match(grid$ck, weights$ck)]
    w[is.na(w)] <- 0
    w
  }
  eff_w <- base_w * grid$share
  w_sum_pol <- .sgp_sum_by(eff_w, grid$geo, pols)

  pol_idx <- match(grid$geo, pols)
  denom <- w_sum_pol[pol_idx]
  target <- rep_area[pol_idx]
  alloc <- ifelse(denom > 0, target * eff_w / denom, 0)

  list(
    alloc = alloc,
    area_pol = .sgp_sum_by(alloc, grid$geo, pols),
    has_weight = w_sum_pol > 0
  )
}

.sgp_compute_polity_shift <- function(
  area_pol,
  cent,
  frac,
  weights,
  geom,
  pols,
  tol
) {
  rep_area <- .sgp_sum_by(area_pol$area, area_pol$geo, pols)
  c_res <- .sgp_alloc_polity_grid(cent, weights, rep_area, pols)
  f_res <- .sgp_alloc_polity_grid(frac, weights, rep_area, pols)

  cent_in_sp <- cent$ck %in% geom$split_cells
  frac_in_sp <- frac$ck %in% geom$split_cells
  bord_c <- .sgp_sum_by(c_res$alloc[cent_in_sp], cent$geo[cent_in_sp], pols)
  bord_f <- .sgp_sum_by(f_res$alloc[frac_in_sp], frac$geo[frac_in_sp], pols)

  pd <- .sgp_pair_diff(
    cent$ck,
    cent$geo,
    c_res$alloc,
    frac$ck,
    frac$geo,
    f_res$alloc
  )
  cell_abs_p <- .sgp_sum_by(pd$abs_diff, pd$geo, pols)

  cov_both <- pols[c_res$has_weight & f_res$has_weight]
  tot_shift <- 0.5 * sum(pd$abs_diff[pd$geo %in% cov_both])
  net_pol_shift <- 0.5 * sum(abs(f_res$area_pol - c_res$area_pol))

  all_cells <- unique(c(cent$ck, frac$ck))
  ct_c <- .sgp_sum_by(c_res$alloc, cent$ck, all_cells)
  ct_f <- .sgp_sum_by(f_res$alloc, frac$ck, all_cells)
  cell_tot_shift <- 0.5 * sum(abs(ct_f - ct_c))

  tot_in <- sum(rep_area)
  tot_c <- sum(c_res$area_pol)
  tot_f <- sum(f_res$area_pol)
  unalloc_c <- sum(rep_area[!c_res$has_weight])
  unalloc_f <- sum(rep_area[!f_res$has_weight])

  res_c <- abs((tot_c + unalloc_c) - tot_in)
  res_f <- abs((tot_f + unalloc_f) - tot_in)
  scale_in <- max(1, tot_in)
  sh_diff <- sum(f_res$area_pol[c_res$has_weight & f_res$has_weight]) -
    sum(c_res$area_pol[c_res$has_weight & f_res$has_weight])

  sh_ok <- abs(sh_diff) <= tol * scale_in &&
    geom$max_share_sum_residual <= tol
  gl_ok <- sh_ok && res_c <= tol * scale_in && res_f <= tol * scale_in

  list(
    reported_area = rep_area,
    area_centroid = c_res$area_pol,
    area_fraction = f_res$area_pol,
    border_area_centroid = bord_c,
    border_area_fraction = bord_f,
    cell_abs_shift = cell_abs_p,
    totals = list(
      total_area_input = tot_in,
      total_area_centroid = tot_c,
      total_area_fraction = tot_f,
      net_global_diff = tot_f - tot_c,
      shared_cell_mass_diff = sh_diff,
      dropped_grid_cell_area = NA_real_,
      added_grid_cell_area = NA_real_,
      unallocated_area_centroid = unalloc_c,
      unallocated_area_fraction = unalloc_f,
      total_shifted_area = tot_shift,
      net_polity_shifted_area = net_pol_shift,
      cell_total_shifted_area = cell_tot_shift,
      shifted_area_share = if (tot_c > 0) tot_shift / tot_c else 0,
      mass_conserved = gl_ok,
      shared_cell_mass_conserved = sh_ok
    )
  )
}

.sgp_assemble_output <- function(pols, geo_col, cov, shift, geom, meta) {
  area_delta <- shift$area_fraction - shift$area_centroid
  area_rel <- ifelse(
    shift$area_centroid > 0,
    area_delta / shift$area_centroid,
    NA_real_
  )
  bord_delta <- shift$border_area_fraction - shift$border_area_centroid

  out <- tibble::tibble(
    !!geo_col := pols,
    coverage_status = cov$status,
    n_cells_centroid = cov$n_cells_centroid,
    n_cells_fraction = cov$n_cells_fraction,
    equiv_cells_fraction = cov$equiv_cells_fraction,
    n_split_cells = cov$n_split_cells,
    reported_area = shift$reported_area,
    area_centroid = shift$area_centroid,
    area_fraction = shift$area_fraction,
    area_delta = area_delta,
    area_rel_delta = area_rel,
    border_area_centroid = shift$border_area_centroid,
    border_area_fraction = shift$border_area_fraction,
    border_area_delta = bord_delta,
    cell_abs_shift = shift$cell_abs_shift
  )

  n_frac <- length(geom$frac_cells)
  n_split <- length(geom$split_cells)
  attr(out, "summary") <- c(
    list(
      basis = meta$basis,
      geo_col = meta$geo_col,
      area_col = meta$area_col,
      n_polities = length(pols),
      n_polities_both = as.integer(sum(cov$status == "both")),
      n_polities_gained = as.integer(sum(cov$status == "gained")),
      n_polities_lost = as.integer(sum(cov$status == "lost")),
      n_polities_zero_both = as.integer(sum(cov$status == "zero_both")),
      gained_polities = pols[cov$status == "gained"],
      lost_polities = pols[cov$status == "lost"],
      zero_both_polities = pols[cov$status == "zero_both"],
      n_cells_centroid = length(geom$cent_cells),
      n_cells_fraction = n_frac,
      n_cells_shared = length(geom$shared_cells),
      n_cells_centroid_only = length(geom$cent_only_cells),
      n_cells_fraction_only = length(geom$frac_only_cells),
      n_split_border_cells = n_split,
      split_border_cell_share = if (n_frac > 0L) n_split / n_frac else 0,
      n_reassigned_single_cells = geom$n_reassigned_single_cells,
      max_polities_per_cell = geom$max_polities_per_cell,
      max_share_sum_residual = geom$max_share_sum_residual
    ),
    shift$totals
  )
  out
}
