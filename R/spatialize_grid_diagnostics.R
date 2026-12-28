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
  .sgp_check_single_year(centroid_grid, "centroid_grid")
  .sgp_check_single_year(fraction_grid, "fraction_grid")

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

  extra_pols <- .sgp_coerce_reporting(reporting_polities, geo_col)
  if (identical(basis, "cell")) {
    area_cell <- .sgp_prep_area_cell(area_tbl, area_col)
    pols <- .sgp_all_polities(cent$geo, frac$geo, extra_pols, geo_col)
    ids <- .sgp_index_grids(cent, frac, pols, extra = area_cell)
    geom <- .sgp_grid_geometry(ids$cent, ids$frac, ids$n_cells)
    cov <- .sgp_polity_coverage(length(pols), ids$cent, ids$frac, geom)
    shift <- .sgp_compute_cell_shift(
      ids$extra,
      ids$cent,
      ids$frac,
      geom,
      length(pols),
      ids$n_cells,
      tol
    )
  } else {
    area_pol <- .sgp_prep_area_polity(area_tbl, geo_col, area_col)
    weights <- .sgp_prep_cell_weights(cell_weights)
    pols <- .sgp_all_polities(
      cent$geo,
      frac$geo,
      c(area_pol$geo, extra_pols),
      geo_col
    )
    ids <- .sgp_index_grids(cent, frac, pols, extra = weights)
    geom <- .sgp_grid_geometry(ids$cent, ids$frac, ids$n_cells)
    cov <- .sgp_polity_coverage(length(pols), ids$cent, ids$frac, geom)
    shift <- .sgp_compute_polity_shift(
      area_pol,
      ids$cent,
      ids$frac,
      ids$extra,
      geom,
      pols,
      ids$n_cells,
      tol
    )
  }

  meta <- list(basis = basis, geo_col = geo_col, area_col = area_col)
  out <- .sgp_assemble_output(pols, geo_col, cov, shift, geom, meta)
  whep_carry_access(out, area_tbl, centroid_grid, fraction_grid, cell_weights)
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

.sgp_encode_coords <- function(lon, lat) {
  n <- length(lon)
  if (n == 0L) {
    return(list(fast = TRUE, lon_i = integer(0L), lat_i = integer(0L)))
  }
  lon_d <- as.double(lon)
  lat_d <- as.double(lat)
  if (all(abs(lon_d) <= 2000 & abs(lat_d) <= 2000)) {
    return(list(
      fast = TRUE,
      lon_i = as.integer(round(lon_d * 1e6)),
      lat_i = as.integer(round(lat_d * 1e6))
    ))
  }
  list(
    fast = FALSE,
    key = sprintf("%.6f_%.6f", round(lon_d, 6) + 0, round(lat_d, 6) + 0)
  )
}

.sgp_local_cell_ids <- function(enc) {
  if (!enc$fast) {
    u <- unique(enc$key)
    return(list(cid = match(enc$key, u), n_cells = length(u)))
  }
  lon_i <- enc$lon_i
  lat_i <- enc$lat_i
  n <- length(lon_i)
  if (n == 0L) {
    return(list(cid = integer(0L), n_cells = 0L))
  }
  u_lon <- unique(lon_i)
  u_lat <- unique(lat_i)
  n_lat <- length(u_lat)
  if (as.double(length(u_lon)) * as.double(n_lat) <= .Machine$integer.max) {
    gc <- (match(lon_i, u_lon) - 1L) * n_lat + match(lat_i, u_lat)
    u_gc <- unique(gc)
    return(list(cid = match(gc, u_gc), n_cells = length(u_gc)))
  }
  dt <- data.table::data.table(lon_i = lon_i, lat_i = lat_i)
  u_dt <- unique(dt)
  data.table::set(u_dt, j = "..sgp_cid", value = seq_len(nrow(u_dt)))
  cid <- u_dt[dt, on = c("lon_i", "lat_i")][["..sgp_cid"]]
  list(cid = cid, n_cells = nrow(u_dt))
}

.sgp_enc_to_key <- function(enc) {
  if (enc$fast) {
    sprintf("%.6f_%.6f", enc$lon_i / 1e6, enc$lat_i / 1e6)
  } else {
    enc$key
  }
}

.sgp_index_grids <- function(cent, frac, pols, extra = NULL) {
  has_extra <- !is.null(extra)
  n_c <- length(cent$geo)
  n_f <- length(frac$geo)
  n_e <- if (has_extra) length(extra$vals) else 0L
  n_tot <- n_c + n_f + n_e

  if (n_tot == 0L) {
    cent_out <- list(cid = integer(0L), pid = integer(0L), share = numeric(0L))
    frac_out <- list(
      cid = integer(0L),
      pid = integer(0L),
      share = numeric(0L),
      share_col = frac$share_col
    )
    extra_out <- if (has_extra) list(cid = integer(0L), val = numeric(0L))
    return(list(
      cent = cent_out,
      frac = frac_out,
      extra = extra_out,
      n_cells = 0L
    ))
  }

  all_fast <- isTRUE(cent$enc$fast) &&
    isTRUE(frac$enc$fast) &&
    (!has_extra || isTRUE(extra$enc$fast))

  if (all_fast) {
    all_lon <- c(cent$enc$lon_i, frac$enc$lon_i, if (has_extra) extra$enc$lon_i)
    all_lat <- c(cent$enc$lat_i, frac$enc$lat_i, if (has_extra) extra$enc$lat_i)
    ids <- .sgp_local_cell_ids(list(
      fast = TRUE,
      lon_i = all_lon,
      lat_i = all_lat
    ))
  } else {
    all_k <- c(
      .sgp_enc_to_key(cent$enc),
      .sgp_enc_to_key(frac$enc),
      if (has_extra) .sgp_enc_to_key(extra$enc)
    )
    ids <- .sgp_local_cell_ids(list(fast = FALSE, key = all_k))
  }

  all_cid <- ids$cid
  c_cid <- if (n_c > 0L) all_cid[seq_len(n_c)] else integer(0L)
  f_cid <- if (n_f > 0L) all_cid[(n_c + 1L):(n_c + n_f)] else integer(0L)
  e_cid <- if (n_e > 0L) all_cid[(n_c + n_f + 1L):n_tot] else integer(0L)

  cent_out <- list(
    cid = c_cid,
    pid = match(cent$geo, pols),
    share = cent$share
  )
  frac_out <- list(
    cid = f_cid,
    pid = match(frac$geo, pols),
    share = frac$share,
    share_col = frac$share_col
  )
  extra_out <- if (has_extra) {
    list(cid = e_cid, val = extra$vals)
  } else {
    NULL
  }

  list(
    cent = cent_out,
    frac = frac_out,
    extra = extra_out,
    n_cells = ids$n_cells
  )
}

.sgp_pair_keys <- function(cid, pid, n_pols) {
  if (length(cid) == 0L) {
    return(numeric(0L))
  }
  np <- max(as.double(n_pols), 1)
  if (as.double(max(cid)) * np <= 2^52) {
    return((as.double(cid) - 1) * np + as.double(pid))
  }
  paste0(cid, "\r", pid)
}

.sgp_coerce_geo <- function(x, geo_col, arg) {
  if (identical(geo_col, "polity_code")) {
    if (!is.character(x) || anyNA(x)) {
      cli::cli_abort(
        "{.field polity_code} in {.arg {arg}} must be non-empty strings.",
        class = "whep_grid_diag_schema"
      )
    }
    u <- unique(x)
    if (length(u) > 0L && any(!nzchar(trimws(u)))) {
      cli::cli_abort(
        "{.field polity_code} in {.arg {arg}} must be non-empty strings.",
        class = "whep_grid_diag_schema"
      )
    }
    return(as.character(x))
  }
  if (is.integer(x)) {
    if (anyNA(x)) {
      cli::cli_abort(
        "{.field area_code} in {.arg {arg}} must be finite non-NA integers.",
        class = "whep_grid_diag_schema"
      )
    }
    return(x)
  }
  if (
    !is.numeric(x) ||
      anyNA(x) ||
      any(!is.finite(x)) ||
      any(abs(x) > .Machine$integer.max) ||
      any(x != floor(x))
  ) {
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
  enc <- .sgp_encode_coords(centroid_grid[["lon"]], centroid_grid[["lat"]])

  if (length(geo) > 1L) {
    loc <- .sgp_local_cell_ids(enc)
    if (loc$n_cells < length(geo)) {
      n_dup <- length(geo) - loc$n_cells
      cli::cli_abort(
        paste0(
          "{.arg centroid_grid} has {n_dup} duplicate cell row{?s}; a ",
          "centroid grid must assign each (lon, lat) cell to at most one ",
          "polity."
        ),
        class = "whep_grid_diag_centroid_dup"
      )
    }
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

  list(enc = enc, geo = geo, share = rep(1, length(geo)))
}

.sgp_prep_fraction_grid <- function(fraction_grid, geo_col, tol) {
  .sgp_validate_coords(fraction_grid, "fraction_grid")
  geo <- .sgp_coerce_geo(fraction_grid[[geo_col]], geo_col, "fraction_grid")
  enc <- .sgp_encode_coords(fraction_grid[["lon"]], fraction_grid[["lat"]])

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

  if (length(geo) > 1L) {
    loc <- .sgp_local_cell_ids(enc)
    u_geo <- unique(geo)
    pk <- .sgp_pair_keys(loc$cid, match(geo, u_geo), length(u_geo))
    if (anyDuplicated(pk) > 0L) {
      n_dup <- sum(duplicated(pk))
      cli::cli_abort(
        paste0(
          "{.arg fraction_grid} has {n_dup} duplicate (lon, lat, ",
          "{.field {geo_col}}) {cli::qty(n_dup)}row{?s}."
        ),
        class = "whep_grid_diag_fraction_dup"
      )
    }
  }

  list(enc = enc, geo = geo, share = share, share_col = scol)
}

.sgp_prep_area_cell <- function(area_tbl, area_col) {
  .sgp_validate_coords(area_tbl, "area_tbl")
  vals <- .sgp_validate_nonneg_num(area_tbl[[area_col]], area_col, "area_tbl")
  enc <- .sgp_encode_coords(area_tbl[["lon"]], area_tbl[["lat"]])
  list(enc = enc, vals = vals)
}

.sgp_prep_area_polity <- function(area_tbl, geo_col, area_col) {
  geo <- .sgp_coerce_geo(area_tbl[[geo_col]], geo_col, "area_tbl")
  vals <- .sgp_validate_nonneg_num(area_tbl[[area_col]], area_col, "area_tbl")
  list(geo = geo, area = vals)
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
  enc <- .sgp_encode_coords(cell_weights[["lon"]], cell_weights[["lat"]])
  list(enc = enc, vals = vals)
}

.sgp_all_polities <- function(cent_geo, frac_geo, extra_geo, geo_col) {
  raw <- unique(c(cent_geo, frac_geo, extra_geo))
  if (length(raw) == 0L) {
    return(if (identical(geo_col, "polity_code")) character(0L) else integer())
  }
  sort(raw)
}

.sgp_sum_by_int <- function(vals, idx, n_levels) {
  out <- numeric(n_levels)
  if (length(vals) == 0L || n_levels == 0L) {
    return(out)
  }
  agg <- rowsum(vals, idx, reorder = FALSE)
  out[as.integer(rownames(agg))] <- as.numeric(agg[, 1L])
  out
}

# Fast cell-level sum over dense integer cell IDs 1..n_cells without converting
# n_cells integer group names to strings and back via rowsum().
.sgp_sum_to_cells <- function(vals, cid, n_cells) {
  out <- numeric(n_cells)
  if (length(cid) == 0L || n_cells == 0L) {
    return(out)
  }
  dup <- duplicated(cid)
  if (!any(dup)) {
    out[cid] <- vals
    return(out)
  }
  out[cid[!dup]] <- vals[!dup]
  d_cid <- cid[dup]
  d_val <- vals[dup]
  while (length(d_cid) > 0L) {
    d2 <- duplicated(d_cid)
    if (!any(d2)) {
      out[d_cid] <- out[d_cid] + d_val
      break
    }
    out[d_cid[!d2]] <- out[d_cid[!d2]] + d_val[!d2]
    d_cid <- d_cid[d2]
    d_val <- d_val[d2]
  }
  out
}

.sgp_grid_geometry <- function(cent, frac, n_cells) {
  in_cent <- logical(n_cells)
  if (length(cent$cid) > 0L) {
    in_cent[cent$cid] <- TRUE
  }
  pos_idx <- frac$share > 0
  pos_cid <- frac$cid[pos_idx]
  pos_pid <- frac$pid[pos_idx]

  n_pol_cell <- tabulate(pos_cid, nbins = n_cells)
  in_frac <- n_pol_cell > 0L
  is_shared <- in_cent & in_frac
  is_cent_only <- in_cent & !in_frac
  is_frac_only <- in_frac & !in_cent
  is_split <- n_pol_cell > 1L
  is_single <- n_pol_cell == 1L
  max_pols <- if (any(in_frac)) max(n_pol_cell) else 0L

  frac_any <- logical(n_cells)
  if (length(frac$cid) > 0L) {
    frac_any[frac$cid] <- TRUE
    share_sums <- .sgp_sum_to_cells(frac$share, frac$cid, n_cells)
    max_res <- max(abs(share_sums[frac_any] - 1))
  } else {
    max_res <- 0
  }

  n_reassigned <- 0L
  if (any(is_single & in_cent)) {
    cent_pid_cell <- integer(n_cells)
    cent_pid_cell[cent$cid] <- cent$pid
    m <- is_single[pos_cid] & in_cent[pos_cid]
    n_reassigned <- as.integer(sum(cent_pid_cell[pos_cid[m]] != pos_pid[m]))
  }

  list(
    in_cent = in_cent,
    in_frac = in_frac,
    frac_any = frac_any,
    is_shared = is_shared,
    is_cent_only = is_cent_only,
    is_frac_only = is_frac_only,
    is_split = is_split,
    n_cells_centroid = length(cent$cid),
    n_cells_fraction = as.integer(sum(in_frac)),
    n_cells_shared = as.integer(sum(is_shared)),
    n_cells_centroid_only = as.integer(sum(is_cent_only)),
    n_cells_fraction_only = as.integer(sum(is_frac_only)),
    n_split_cells = as.integer(sum(is_split)),
    max_polities_per_cell = max_pols,
    max_share_sum_residual = max_res,
    n_reassigned_single_cells = n_reassigned
  )
}

.sgp_polity_coverage <- function(n_pols, cent, frac, geom) {
  n_cent <- tabulate(cent$pid, nbins = n_pols)
  pos <- frac$share > 0
  n_frac <- tabulate(frac$pid[pos], nbins = n_pols)
  equiv_frac <- .sgp_sum_by_int(frac$share, frac$pid, n_pols)

  in_split <- pos & geom$is_split[frac$cid]
  n_split <- tabulate(frac$pid[in_split], nbins = n_pols)

  status <- rep("zero_both", n_pols)
  status[n_cent > 0L & n_frac > 0L] <- "both"
  status[n_cent == 0L & n_frac > 0L] <- "gained"
  status[n_cent > 0L & n_frac == 0L] <- "lost"

  list(
    status = status,
    n_cells_centroid = as.integer(n_cent),
    n_cells_fraction = as.integer(n_frac),
    equiv_cells_fraction = equiv_frac,
    n_split_cells = as.integer(n_split)
  )
}

# Both (cent_cid, cent_pid) and (frac_cid, frac_pid) are validated unique at
# the boundary, so pairwise differences resolve in one match() with zero string
# concatenation or cell-level rowsum.
.sgp_pair_diff <- function(
  cent_cid,
  cent_pid,
  cent_a,
  frac_cid,
  frac_pid,
  frac_a,
  n_pols
) {
  n_c <- length(cent_cid)
  n_f <- length(frac_cid)
  if (n_c == 0L && n_f == 0L) {
    return(list(cid = integer(0L), pid = integer(0L), abs_diff = numeric(0L)))
  }
  if (n_c == 0L) {
    return(list(cid = frac_cid, pid = frac_pid, abs_diff = abs(frac_a)))
  }
  if (n_f == 0L) {
    return(list(cid = cent_cid, pid = cent_pid, abs_diff = abs(cent_a)))
  }

  cent_pk <- .sgp_pair_keys(cent_cid, cent_pid, n_pols)
  frac_pk <- .sgp_pair_keys(frac_cid, frac_pid, n_pols)
  m <- match(cent_pk, frac_pk)
  hit <- !is.na(m)
  m_hit <- m[hit]
  frac_seen <- logical(n_f)
  frac_seen[m_hit] <- TRUE

  cid_out <- c(cent_cid[hit], cent_cid[!hit], frac_cid[!frac_seen])
  pid_out <- c(cent_pid[hit], cent_pid[!hit], frac_pid[!frac_seen])
  diff_out <- c(
    abs(frac_a[m_hit] - cent_a[hit]),
    abs(cent_a[!hit]),
    abs(frac_a[!frac_seen])
  )
  list(cid = cid_out, pid = pid_out, abs_diff = diff_out)
}

.sgp_compute_cell_shift <- function(
  area_cell,
  cent,
  frac,
  geom,
  n_pols,
  n_cells,
  tol
) {
  area_by_cell <- .sgp_sum_to_cells(area_cell$val, area_cell$cid, n_cells)
  cent_a <- area_by_cell[cent$cid] * cent$share
  frac_a <- area_by_cell[frac$cid] * frac$share

  area_c <- .sgp_sum_by_int(cent_a, cent$pid, n_pols)
  area_f <- .sgp_sum_by_int(frac_a, frac$pid, n_pols)

  cent_in_sp <- geom$is_split[cent$cid]
  frac_in_sp <- geom$is_split[frac$cid]
  bord_c <- .sgp_sum_by_int(cent_a[cent_in_sp], cent$pid[cent_in_sp], n_pols)
  bord_f <- .sgp_sum_by_int(frac_a[frac_in_sp], frac$pid[frac_in_sp], n_pols)

  pd <- .sgp_pair_diff(
    cent$cid,
    cent$pid,
    cent_a,
    frac$cid,
    frac$pid,
    frac_a,
    n_pols
  )
  cell_abs_p <- .sgp_sum_by_int(pd$abs_diff, pd$pid, n_pols)

  tot_shift <- 0.5 * sum(pd$abs_diff[geom$is_shared[pd$cid]])

  c_sh <- geom$is_shared[cent$cid]
  f_sh <- geom$is_shared[frac$cid]
  sh_c <- .sgp_sum_by_int(cent_a[c_sh], cent$pid[c_sh], n_pols)
  sh_f <- .sgp_sum_by_int(frac_a[f_sh], frac$pid[f_sh], n_pols)
  net_pol_shift <- 0.5 * sum(abs(sh_f - sh_c))

  ct_c <- numeric(n_cells)
  ct_c[cent$cid] <- cent_a
  ct_f <- .sgp_sum_to_cells(frac_a, frac$cid, n_cells)
  cell_tot_shift <- 0.5 *
    sum(abs(ct_f[geom$is_shared] - ct_c[geom$is_shared]))

  tot_in <- sum(area_by_cell)
  tot_c <- sum(cent_a)
  tot_f <- sum(frac_a)
  sh_tot_c <- sum(sh_c)
  sh_tot_f <- sum(sh_f)
  sh_diff <- sh_tot_f - sh_tot_c
  net_diff <- tot_f - tot_c

  drop_area <- sum(area_by_cell[geom$is_cent_only])
  add_area <- sum(area_by_cell[geom$is_frac_only])
  ungrid_c <- sum(area_by_cell[!geom$in_cent])
  ungrid_f <- sum(area_by_cell[!geom$in_frac])

  sh_ok <- abs(sh_diff) <= tol * max(1, sh_tot_c) &&
    geom$max_share_sum_residual <= tol
  gl_ok <- sh_ok && abs(net_diff) <= tol * max(1, tot_c)

  list(
    reported_area = rep(NA_real_, n_pols),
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

.sgp_alloc_polity_grid <- function(grid, weight_by_cell, rep_area, n_pols) {
  base_w <- if (is.null(weight_by_cell)) {
    rep(1, length(grid$cid))
  } else {
    weight_by_cell[grid$cid]
  }
  eff_w <- base_w * grid$share
  w_sum_pol <- .sgp_sum_by_int(eff_w, grid$pid, n_pols)

  denom <- w_sum_pol[grid$pid]
  target <- rep_area[grid$pid]
  alloc <- numeric(length(eff_w))
  pos_d <- denom > 0
  if (any(pos_d)) {
    alloc[pos_d] <- target[pos_d] * eff_w[pos_d] / denom[pos_d]
  }

  list(
    alloc = alloc,
    area_pol = .sgp_sum_by_int(alloc, grid$pid, n_pols),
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
  n_cells,
  tol
) {
  n_pols <- length(pols)
  rep_area <- .sgp_sum_by_int(area_pol$area, match(area_pol$geo, pols), n_pols)
  weight_by_cell <- if (is.null(weights)) {
    NULL
  } else {
    .sgp_sum_to_cells(weights$val, weights$cid, n_cells)
  }

  c_res <- .sgp_alloc_polity_grid(cent, weight_by_cell, rep_area, n_pols)
  f_res <- .sgp_alloc_polity_grid(frac, weight_by_cell, rep_area, n_pols)

  cent_in_sp <- geom$is_split[cent$cid]
  frac_in_sp <- geom$is_split[frac$cid]
  bord_c <- .sgp_sum_by_int(
    c_res$alloc[cent_in_sp],
    cent$pid[cent_in_sp],
    n_pols
  )
  bord_f <- .sgp_sum_by_int(
    f_res$alloc[frac_in_sp],
    frac$pid[frac_in_sp],
    n_pols
  )

  pd <- .sgp_pair_diff(
    cent$cid,
    cent$pid,
    c_res$alloc,
    frac$cid,
    frac$pid,
    f_res$alloc,
    n_pols
  )
  cell_abs_p <- .sgp_sum_by_int(pd$abs_diff, pd$pid, n_pols)

  cov_both <- c_res$has_weight & f_res$has_weight
  tot_shift <- 0.5 * sum(pd$abs_diff[cov_both[pd$pid]])
  net_pol_shift <- 0.5 * sum(abs(f_res$area_pol - c_res$area_pol))

  ct_c <- numeric(n_cells)
  ct_c[cent$cid] <- c_res$alloc
  ct_f <- .sgp_sum_to_cells(f_res$alloc, frac$cid, n_cells)
  any_cf <- geom$in_cent | geom$frac_any
  cell_tot_shift <- 0.5 * sum(abs(ct_f[any_cf] - ct_c[any_cf]))

  tot_in <- sum(rep_area)
  tot_c <- sum(c_res$area_pol)
  tot_f <- sum(f_res$area_pol)
  unalloc_c <- sum(rep_area[!c_res$has_weight])
  unalloc_f <- sum(rep_area[!f_res$has_weight])

  res_c <- abs((tot_c + unalloc_c) - tot_in)
  res_f <- abs((tot_f + unalloc_f) - tot_in)
  scale_in <- max(1, tot_in)
  sh_diff <- sum(f_res$area_pol[cov_both]) - sum(c_res$area_pol[cov_both])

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
  area_rel <- rep(NA_real_, length(pols))
  pos_c <- shift$area_centroid > 0
  if (any(pos_c)) {
    area_rel[pos_c] <- area_delta[pos_c] / shift$area_centroid[pos_c]
  }
  bord_delta <- shift$border_area_fraction - shift$border_area_centroid

  cols <- stats::setNames(
    list(
      pols,
      cov$status,
      cov$n_cells_centroid,
      cov$n_cells_fraction,
      cov$equiv_cells_fraction,
      cov$n_split_cells,
      shift$reported_area,
      shift$area_centroid,
      shift$area_fraction,
      area_delta,
      area_rel,
      shift$border_area_centroid,
      shift$border_area_fraction,
      bord_delta,
      shift$cell_abs_shift
    ),
    c(
      geo_col,
      "coverage_status",
      "n_cells_centroid",
      "n_cells_fraction",
      "equiv_cells_fraction",
      "n_split_cells",
      "reported_area",
      "area_centroid",
      "area_fraction",
      "area_delta",
      "area_rel_delta",
      "border_area_centroid",
      "border_area_fraction",
      "border_area_delta",
      "cell_abs_shift"
    )
  )
  out <- tibble::new_tibble(cols, nrow = length(pols))

  n_frac <- geom$n_cells_fraction
  n_split <- geom$n_split_cells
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
      n_cells_centroid = geom$n_cells_centroid,
      n_cells_fraction = n_frac,
      n_cells_shared = geom$n_cells_shared,
      n_cells_centroid_only = geom$n_cells_centroid_only,
      n_cells_fraction_only = geom$n_cells_fraction_only,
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
