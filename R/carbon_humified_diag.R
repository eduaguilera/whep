# Offline diagnostic for carbon-mass versus area humified_fraction weighting
# on multi-row historical-polity merge cells in build_carbon_balance()
# (eduaguilera/whep#2002). Quantifies exact humified-C conservation
# discrepancy, humified-fraction shifts, and optional downstream SOC march
# shifts without changing the legacy default "area" (Policy 18).

#' Diagnose humified-fraction weighting on historical polity merges
#'
#' @description
#' Compares legacy area-weighted (`"area"`) versus carbon-mass-weighted
#' (`"c_mass"`) aggregation of `humified_fraction` across multi-row
#' historical-polity cells pooled in `.cb_align_pool_stage()` (whep#2002).
#'
#' When multiple historical polities collapse onto a single fixed march cell
#' `(lon, lat, year, class_key, land_use)` with pool weights `w_i`, carbon
#' inputs `c_i`, and humification fractions `h_i`, the pooled carbon density is
#' `c_agg = sum(c_i * w_i) / sum(w_i)`. Legacy `"area"` weighting computes
#' `h_area = sum(h_i * w_i) / sum(w_i)`, which leaks humified carbon whenever
#' `h_i` and `c_i` covary across fragments:
#' `sum(h_i * c_i * w_i) - h_area * c_agg * sum(w_i) = sum(w_i) * Cov_w(h, c)`.
#' Carbon-mass weighting (`"c_mass"`) computes
#' `h_cmass = sum(h_i * c_i * w_i) / sum(c_i * w_i)` when `sum(c_i * w_i) > 0`
#' (falling back to the area-weighted mean when total carbon mass is zero),
#' strictly conserving `sum(h_i * c_i * w_i)`.
#'
#' @details
#' `cell_polity_march` may be either a full yearly land-use table
#' `(lon, lat, polity_code, year, land_use, area_ha)` as accepted by
#' [build_carbon_balance()], or a static cell-polity march grid
#' `(lon, lat, polity_code)` with optional `land_area_ha` or `area_ha`. When
#' `cell_polity_march` carries `land_use` and `area_ha`, `target_area_ha` is
#' the exact marched area per `(lon, lat, year, land_use)` on Stage-3 pool
#' target polities (after splitting cropland across crop groups when grouped).
#' When `cell_polity_march` lacks `land_use`, `target_area_ha` uses the pooled
#' `group_area_ha` sum where positive and otherwise the march cell's
#' `land_area_ha` / `area_ha` (or `NA_real_` if no area column was supplied).
#'
#' When `climate` is supplied, the diagnostic also runs
#' [build_carbon_balance()] under `humified_weighting = "area"` and
#' `humified_weighting = "c_mass"` and reports per-row and summary SOC stock,
#' rate, and SON shifts in `soc_comparison`.
#'
#' @param c_inputs Data frame or tibble of per-cell carbon inputs carrying
#'   `lon`, `lat`, `polity_code` (or `area_code`), `year`, `land_use`,
#'   `c_input_mgc_ha_yr`, and `humified_fraction`, plus optional
#'   `group_area_ha` and `input_cn`.
#' @param cell_polity_march Data frame or tibble defining the fixed march
#'   target grid: either a full `land_use` table
#'   `(lon, lat, polity_code, year, land_use, area_ha)` or a static cell-polity
#'   table `(lon, lat, polity_code)` with optional `land_area_ha` or `area_ha`.
#' @param model Optional SOC turnover model passed to [build_carbon_balance()]
#'   when `climate` is supplied: one of `"hsoc"`, `"rothc"`, `"icbm"`, `"amg"`,
#'   `"century"`, or `"lpjml"`. Defaults to `NULL` (resolved to `"hsoc"` when
#'   `climate` is supplied).
#' @param climate Optional climate table passed to [build_carbon_balance()] to
#'   evaluate downstream SOC stock, rate, and SON shifts. When `NULL`
#'   (default), only alignment-stage humified carbon inputs are compared and
#'   `soc_comparison` is `NULL`.
#' @param clay Optional per-cell clay table `(lon, lat, clay_pct)` forwarded to
#'   [build_carbon_balance()] when `climate` is supplied without a `clay_pct`
#'   column. Defaults to `NULL`.
#'
#' @return A named list with four elements:
#' - `summary`: One-row tibble with affected cell and group counts
#'   (`n_total_input_cells`, `n_multi_row_groups`, `n_multi_row_cells`,
#'   `n_affected_groups`, `n_affected_cells`, `n_affected_cell_years`),
#'   `humified_fraction` shifts (`max_abs_hf_diff`, `mean_abs_hf_diff`,
#'   `mean_hf_diff`), per-hectare humified carbon shifts in `Mg C / ha / yr`
#'   (`max_abs_hc_diff_mgc_ha_yr`, `mean_abs_hc_diff_mgc_ha_yr`,
#'   `mean_hc_diff_mgc_ha_yr`), pool-weight conservation discrepancies
#'   (`total_discrepancy_area_w`, `max_abs_discrepancy_area_w`,
#'   `max_abs_discrepancy_cmass_w`), and physical mass shifts in `Tg C / yr`
#'   (`net_hc_diff_tgc_yr`, `abs_hc_diff_tgc_yr`,
#'   `max_abs_cell_hc_diff_tgc_yr`, `mean_annual_net_hc_tgc_yr`,
#'   `mean_annual_abs_hc_tgc_yr`).
#' - `by_land_use`: Tibble with the same shift and discrepancy metrics broken
#'   down by `land_use`.
#' - `cells`: Per-group tibble of all multi-row historical-polity pool groups
#'   with `humified_frac_area`, `humified_frac_cmass`, `humified_frac_diff`,
#'   `humified_c_true_w`, `humified_c_area_w`, `humified_c_cmass_w`,
#'   `discrepancy_area_w`, `discrepancy_cmass_w`,
#'   `humified_c_area_mgc_ha_yr`, `humified_c_cmass_mgc_ha_yr`,
#'   `humified_c_diff_mgc_ha_yr`, `humified_c_diff_mgc_yr`,
#'   `humified_c_diff_tgc_yr`, and `affected`.
#' - `soc_comparison`: `NULL` when `climate` is `NULL`, otherwise a list with
#'   `model`, `summary`, and `rows` comparing [build_carbon_balance()] under
#'   `"area"` and `"c_mass"`.
#'
#' @seealso [build_carbon_balance()]
#' @export
#' @examples
#' ci <- tibble::tribble(
#'   ~lon,  ~lat,  ~polity_code,    ~year, ~land_use,  ~c_input_mgc_ha_yr,
#'   ~humified_fraction, ~group_area_ha,
#'   10.25, 51.25, "F78-1949-1990", 1989L, "cropland", 1.0, 0.10, 600,
#'   10.25, 51.25, "F77-1949-1990", 1989L, "cropland", 5.0, 0.35, 400
#' )
#' march <- tibble::tibble(
#'   lon = 10.25,
#'   lat = 51.25,
#'   polity_code = "DEU-1990-2025",
#'   year = 1989L,
#'   land_use = "cropland",
#'   area_ha = 1000
#' )
#' diag <- diagnose_humified_weighting(ci, march)
#' diag$summary[, c(
#'   "n_affected_cells",
#'   "max_abs_hf_diff",
#'   "max_abs_hc_diff_mgc_ha_yr",
#'   "max_abs_discrepancy_cmass_w"
#' )]
diagnose_humified_weighting <- function(
  c_inputs,
  cell_polity_march,
  model = NULL,
  climate = NULL,
  clay = NULL
) {
  checked <- .chw_validate_args(
    c_inputs = c_inputs,
    cell_polity_march = cell_polity_march,
    model = model,
    climate = climate,
    clay = clay
  )
  ci <- checked$c_inputs
  lu_prep <- .chw_prepare_march_lu(checked$march, ci)
  n_total_cells <- .chw_count_unique_cells(ci)

  extracted <- .chw_extract_multi_groups(ci, lu_prep$land_use)
  cells <- if (is.null(extracted)) {
    .chw_empty_cells()
  } else {
    .chw_compute_group_diffs(extracted, lu_prep)
  }

  soc_comp <- if (!is.null(checked$climate)) {
    .chw_compare_soc_march(
      c_inputs = ci,
      land_use = lu_prep$land_use,
      model = checked$model,
      climate = checked$climate,
      clay = checked$clay
    )
  }

  list(
    summary = .chw_summarise_groups(cells, n_total_cells),
    by_land_use = .chw_summarise_by_lu(cells),
    cells = cells,
    soc_comparison = soc_comp
  )
}

# -- Private helpers (.chw_*) -------------------------------------------------

.chw_valid_models <- function() {
  c("hsoc", "rothc", "icbm", "amg", "century", "lpjml")
}

.chw_validate_args <- function(
  c_inputs,
  cell_polity_march,
  model,
  climate,
  clay
) {
  if (!is.data.frame(c_inputs)) {
    cli::cli_abort(
      "{.arg c_inputs} must be a data frame or tibble.",
      class = "whep_chw_invalid_input"
    )
  }
  if (!is.data.frame(cell_polity_march)) {
    cli::cli_abort(
      "{.arg cell_polity_march} must be a data frame or tibble.",
      class = "whep_chw_invalid_input"
    )
  }
  ci <- .cb_to_polity_only(c_inputs)
  march <- .cb_to_polity_only(cell_polity_march, allow_static = TRUE)

  req_ci <- c(
    "lon",
    "lat",
    "polity_code",
    "year",
    "land_use",
    "c_input_mgc_ha_yr",
    "humified_fraction"
  )
  miss_ci <- setdiff(req_ci, names(ci))
  if (length(miss_ci) > 0L) {
    cli::cli_abort(
      "{.arg c_inputs} is missing required column{?s}: {.field {miss_ci}}.",
      class = "whep_chw_missing_cols"
    )
  }

  req_march <- c("lon", "lat", "polity_code")
  miss_march <- setdiff(req_march, names(march))
  if (length(miss_march) > 0L) {
    cli::cli_abort(
      "{.arg cell_polity_march} is missing required column{?s}:
       {.field {miss_march}}.",
      class = "whep_chw_missing_cols"
    )
  }

  mdl <- if (!is.null(model)) {
    rlang::arg_match(model, .chw_valid_models())
  } else if (!is.null(climate)) {
    "hsoc"
  }

  if (!is.null(climate)) {
    if (!is.data.frame(climate)) {
      cli::cli_abort(
        "{.arg climate} must be a data frame or tibble when supplied.",
        class = "whep_chw_invalid_input"
      )
    }
    if (is.null(clay) && !rlang::has_name(climate, "clay_pct")) {
      cli::cli_abort(
        c(
          "{.arg climate} lacks {.field clay_pct} and {.arg clay} is
           {.code NULL}.",
          i = "Supply {.field clay_pct} on {.arg climate} or pass {.arg clay}
               so the diagnostic stays offline."
        ),
        class = "whep_chw_missing_clay"
      )
    }
    if (!is.null(clay) && !is.data.frame(clay)) {
      cli::cli_abort(
        "{.arg clay} must be a data frame or tibble when supplied.",
        class = "whep_chw_invalid_input"
      )
    }
  }

  list(
    c_inputs = tibble::as_tibble(ci),
    march = tibble::as_tibble(march),
    model = mdl,
    climate = climate,
    clay = clay
  )
}

.chw_prepare_march_lu <- function(march, c_inputs) {
  has_lu <- rlang::has_name(march, "land_use")
  has_yr <- rlang::has_name(march, "year")
  has_area <- rlang::has_name(march, "area_ha") ||
    rlang::has_name(march, "land_area_ha")

  area_vec <- if (rlang::has_name(march, "area_ha")) {
    as.numeric(march$area_ha)
  } else if (rlang::has_name(march, "land_area_ha")) {
    as.numeric(march$land_area_ha)
  } else {
    rep(1, nrow(march))
  }

  if (has_lu && has_yr) {
    lu <- tibble::tibble(
      lon = march$lon,
      lat = march$lat,
      polity_code = as.character(march$polity_code),
      year = as.integer(march$year),
      land_use = as.character(march$land_use),
      area_ha = area_vec
    )
    return(list(
      land_use = lu,
      has_class_area = has_area,
      has_cell_area = has_area
    ))
  }

  if (nrow(march) == 0L || nrow(c_inputs) == 0L) {
    lu <- tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      polity_code = character(),
      year = integer(),
      land_use = character(),
      area_ha = numeric()
    )
    return(list(
      land_use = lu,
      has_class_area = FALSE,
      has_cell_area = has_area
    ))
  }

  ci_grid <- unique(data.table::data.table(
    lon = c_inputs$lon,
    lat = c_inputs$lat,
    year = as.integer(c_inputs$year),
    class_key = .cb_lu_class_key(c_inputs$land_use)
  ))

  m_dt <- data.table::data.table(
    lon = march$lon,
    lat = march$lat,
    polity_code = as.character(march$polity_code),
    area_ha = area_vec
  )
  if (has_yr) {
    data.table::set(m_dt, j = "year", value = as.integer(march$year))
  }
  if (has_lu) {
    data.table::set(m_dt, j = "land_use", value = as.character(march$land_use))
    data.table::set(
      m_dt,
      j = "class_key",
      value = .cb_lu_class_key(march$land_use)
    )
  }

  join_cols <- c(
    "lon",
    "lat",
    if (has_yr) "year",
    if (has_lu) "class_key"
  )
  expanded <- m_dt[
    ci_grid,
    on = join_cols,
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (!has_lu) {
    data.table::set(expanded, j = "land_use", value = expanded[["class_key"]])
  }
  lu <- tibble::tibble(
    lon = expanded[["lon"]],
    lat = expanded[["lat"]],
    polity_code = expanded[["polity_code"]],
    year = as.integer(expanded[["year"]]),
    land_use = expanded[["land_use"]],
    area_ha = as.numeric(expanded[["area_ha"]])
  )
  list(
    land_use = lu,
    has_class_area = has_lu && has_area,
    has_cell_area = has_area
  )
}

.chw_count_unique_cells <- function(c_inputs) {
  if (nrow(c_inputs) == 0L) {
    return(0L)
  }
  nrow(unique(data.table::data.table(lon = c_inputs$lon, lat = c_inputs$lat)))
}

# Replicate Stage 1 + Stage 2 of `.cb_align_c_inputs_to_march()` and extract
# multi-row Stage-3 pool groups without duplicating alignment rules.
.chw_extract_multi_groups <- function(c_inputs, land_use) {
  if (nrow(c_inputs) == 0L || nrow(land_use) == 0L) {
    return(NULL)
  }
  ci_ck <- .cb_lu_class_key(c_inputs$land_use)
  lu_ck <- .cb_lu_class_key(land_use$land_use)
  lu_dt <- data.table::data.table(
    lon = land_use$lon,
    lat = land_use$lat,
    polity_code = as.character(land_use$polity_code),
    year = as.integer(land_use$year),
    class_key = lu_ck,
    land_use = as.character(land_use$land_use),
    area_ha = as.numeric(land_use$area_ha)
  )
  lu_u <- unique(
    lu_dt[, c("lon", "lat", "polity_code", "year", "class_key"), with = FALSE]
  )
  ci_key <- data.table::data.table(
    lon = c_inputs$lon,
    lat = c_inputs$lat,
    polity_code = as.character(c_inputs$polity_code),
    year = as.integer(c_inputs$year),
    class_key = ci_ck
  )
  m_idx <- lu_u[
    ci_key,
    on = c("lon", "lat", "polity_code", "year", "class_key"),
    which = TRUE
  ]
  is_matched <- !is.na(m_idx)
  if (all(is_matched)) {
    return(NULL)
  }

  ci_unmatched <- vctrs::vec_slice(c_inputs, !is_matched)
  ci_unmatched$.cb_ck <- ci_ck[!is_matched]

  matched_keys <- unique(ci_key[is_matched])
  unmatched_cells <- unique(
    ci_key[!is_matched, c("lon", "lat", "year", "class_key"), with = FALSE]
  )
  t_sub <- lu_dt[
    unmatched_cells,
    on = c("lon", "lat", "year", "class_key"),
    nomatch = NULL
  ]
  if (nrow(matched_keys) > 0L) {
    t_sub <- t_sub[
      !matched_keys,
      on = c("lon", "lat", "polity_code", "year", "class_key")
    ]
  }
  if (nrow(t_sub) == 0L) {
    return(NULL)
  }
  targets <- t_sub[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("lon", "lat", "polity_code", "year", "class_key"),
    .SDcols = "area_ha"
  ]
  data.table::setnames(targets, "area_ha", "target_ha")

  fam_res <- .cb_align_family_stage(ci_unmatched, targets)
  ci_rem <- fam_res$rem_inputs
  targets_rem <- fam_res$rem_targets
  if (nrow(ci_rem) == 0L || nrow(targets_rem) == 0L) {
    return(NULL)
  }

  t_dt <- .cb_shallow_dt(targets_rem)
  tgt_cells <- unique(
    t_dt[, c("lon", "lat", "year", "class_key"), with = FALSE]
  )
  ci_c4 <- data.table::data.table(
    lon = ci_rem$lon,
    lat = ci_rem$lat,
    year = as.integer(ci_rem$year),
    class_key = ci_rem$.cb_ck
  )
  has_tgt <- !is.na(
    tgt_cells[ci_c4, on = c("lon", "lat", "year", "class_key"), which = TRUE]
  )
  if (!any(has_tgt)) {
    return(NULL)
  }
  hit_in <- vctrs::vec_slice(ci_rem, has_tgt)

  grp5 <- c("lon", "lat", "year", "class_key", "land_use")
  h_keys <- data.table::data.table(
    lon = hit_in$lon,
    lat = hit_in$lat,
    year = as.integer(hit_in$year),
    class_key = hit_in$.cb_ck,
    land_use = as.character(hit_in$land_use),
    polity_code = as.character(hit_in$polity_code)
  )
  d1 <- duplicated(h_keys, by = grp5)
  if (!any(d1)) {
    return(NULL)
  }
  is_dup <- d1 | duplicated(h_keys, by = grp5, fromLast = TRUE)
  multi_in <- vctrs::vec_slice(hit_in, is_dup)
  multi_keys <- h_keys[is_dup]

  list(
    hit_in = hit_in,
    multi_in = multi_in,
    multi_keys = multi_keys,
    targets_rem = t_dt,
    lu_pool = lu_dt[
      t_dt[,
        c("lon", "lat", "polity_code", "year", "class_key"),
        with = FALSE
      ],
      on = c("lon", "lat", "polity_code", "year", "class_key"),
      nomatch = NULL
    ]
  )
}

.chw_compute_group_diffs <- function(extracted, lu_prep) {
  multi_in <- extracted$multi_in
  multi_keys <- extracted$multi_keys
  grp5 <- c("lon", "lat", "year", "class_key", "land_use")
  has_ga <- rlang::has_name(multi_in, "group_area_ha")
  has_cn <- rlang::has_name(multi_in, "input_cn")

  w_raw <- if (has_ga) {
    data.table::fcoalesce(as.numeric(multi_in$group_area_ha), 0)
  } else {
    rep(1, nrow(multi_in))
  }
  c_in <- as.numeric(multi_in$c_input_mgc_ha_yr)
  hf <- as.numeric(multi_in$humified_fraction)
  ga_num <- if (has_ga) as.numeric(multi_in$group_area_ha) else NULL
  cn_num <- if (has_cn) as.numeric(multi_in$input_cn) else NULL

  w_dt <- data.table::copy(multi_keys[, grp5, with = FALSE])
  data.table::set(w_dt, j = ".w_raw", value = w_raw)
  w_sum_dt <- w_dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year", "class_key", "land_use"),
    .SDcols = ".w_raw"
  ]
  w_idx <- w_sum_dt[
    w_dt,
    on = c("lon", "lat", "year", "class_key", "land_use"),
    which = TRUE
  ]
  has_pos_ga_row <- w_sum_dt[[".w_raw"]][w_idx] > 0
  w_vec <- data.table::fifelse(has_pos_ga_row, w_raw, 1)

  # Invoke the production pooling kernel for both weightings
  pooled_area <- .cbp_pool_multi_rows(
    data.table::copy(multi_keys[, grp5, with = FALSE]),
    w_vec,
    c_in,
    hf,
    ga_num,
    cn_num,
    has_ga,
    has_cn,
    humified_weighting = "area"
  )
  pooled_cmass <- .cbp_pool_multi_rows(
    data.table::copy(multi_keys[, grp5, with = FALSE]),
    w_vec,
    c_in,
    hf,
    ga_num,
    cn_num,
    has_ga,
    has_cn,
    humified_weighting = "c_mass"
  )

  # Per-group exact humified-C sum, weights, and merged historical polities
  hcw_raw <- hf * c_in * w_vec
  meta_dt <- data.table::copy(multi_keys)
  data.table::set(meta_dt, j = ".w", value = w_vec)
  data.table::set(
    meta_dt,
    j = ".hcw",
    value = data.table::fifelse(is.na(hcw_raw), 0, hcw_raw)
  )
  data.table::set(meta_dt, j = ".one", value = rep(1L, nrow(meta_dt)))
  data.table::set(
    meta_dt,
    j = ".pos_ga",
    value = as.integer(has_ga & has_pos_ga_row)
  )

  sums_dt <- meta_dt[,
    lapply(.SD, sum),
    by = c("lon", "lat", "year", "class_key", "land_use"),
    .SDcols = c(".w", ".hcw", ".one", ".pos_ga")
  ]
  pol_dt <- meta_dt[,
    list(
      n_input_polities = data.table::uniqueN(polity_code),
      input_polities = paste(sort(unique(polity_code)), collapse = ";")
    ),
    by = c("lon", "lat", "year", "class_key", "land_use")
  ]

  tgt_meta <- extracted$targets_rem[,
    list(
      march_polities = paste(sort(unique(polity_code)), collapse = ";"),
      cell_target_ha = sum(target_ha, na.rm = TRUE)
    ),
    by = c("lon", "lat", "year", "class_key")
  ]

  # Combine onto one table keyed by grp5
  out_dt <- sums_dt[
    pol_dt,
    on = c("lon", "lat", "year", "class_key", "land_use")
  ]
  pa_idx <- pooled_area[
    out_dt,
    on = c("lon", "lat", "year", "class_key", "land_use"),
    which = TRUE
  ]
  pc_idx <- pooled_cmass[
    out_dt,
    on = c("lon", "lat", "year", "class_key", "land_use"),
    which = TRUE
  ]
  tm_idx <- tgt_meta[
    out_dt,
    on = c("lon", "lat", "year", "class_key"),
    which = TRUE
  ]

  c_agg <- pooled_area[["c_input_mgc_ha_yr"]][pa_idx]
  hf_a <- pooled_area[["humified_fraction"]][pa_idx]
  hf_c <- pooled_cmass[["humified_fraction"]][pc_idx]
  hf_diff <- hf_c - hf_a

  hc_a_ha <- data.table::fifelse(c_agg == 0, 0, hf_a * c_agg)
  hc_c_ha <- data.table::fifelse(c_agg == 0, 0, hf_c * c_agg)
  hc_diff_ha <- hc_c_ha - hc_a_ha

  w_sum <- out_dt[[".w"]]
  hc_true_w <- out_dt[[".hcw"]]
  hc_a_w <- hc_a_ha * w_sum
  hc_c_w <- hc_c_ha * w_sum
  disc_a_w <- hc_true_w - hc_a_w
  disc_c_w <- hc_true_w - hc_c_w

  target_ha <- .chw_resolve_target_area(
    out_dt = out_dt,
    cell_target_ha = tgt_meta[["cell_target_ha"]][tm_idx],
    extracted = extracted,
    lu_prep = lu_prep
  )
  hc_diff_mgc <- hc_diff_ha * target_ha
  hc_diff_tgc <- hc_diff_mgc / 1e6

  affected <- (!is.na(hf_diff) & abs(hf_diff) > 1e-12) |
    (!is.na(hc_diff_ha) & abs(hc_diff_ha) > 1e-12)

  res <- tibble::tibble(
    lon = out_dt[["lon"]],
    lat = out_dt[["lat"]],
    year = as.integer(out_dt[["year"]]),
    class_key = out_dt[["class_key"]],
    land_use = out_dt[["land_use"]],
    n_input_rows = as.integer(out_dt[[".one"]]),
    n_input_polities = as.integer(out_dt[["n_input_polities"]]),
    input_polities = out_dt[["input_polities"]],
    march_polities = tgt_meta[["march_polities"]][tm_idx],
    weight_sum = w_sum,
    target_area_ha = target_ha,
    c_input_mgc_ha_yr = c_agg,
    humified_frac_area = hf_a,
    humified_frac_cmass = hf_c,
    humified_frac_diff = hf_diff,
    humified_c_true_w = hc_true_w,
    humified_c_area_w = hc_a_w,
    humified_c_cmass_w = hc_c_w,
    discrepancy_area_w = disc_a_w,
    discrepancy_cmass_w = disc_c_w,
    humified_c_area_mgc_ha_yr = hc_a_ha,
    humified_c_cmass_mgc_ha_yr = hc_c_ha,
    humified_c_diff_mgc_ha_yr = hc_diff_ha,
    humified_c_diff_mgc_yr = hc_diff_mgc,
    humified_c_diff_tgc_yr = hc_diff_tgc,
    affected = affected
  )
  res |>
    dplyr::arrange(
      dplyr::desc(abs(.data$humified_c_diff_mgc_ha_yr)),
      .data$year,
      .data$lon,
      .data$lat,
      .data$land_use
    )
}

# Compute exact marched target area_ha per multi-row pool group, applying
# `.cb_split_cropland_groups()` when `cell_polity_march` carried per-class
# land-use areas and falling back to pooled `group_area_ha` or cell area on
# static cell-polity march grids.
.chw_resolve_target_area <- function(
  out_dt,
  cell_target_ha,
  extracted,
  lu_prep
) {
  if (!lu_prep$has_class_area) {
    pos_ga <- out_dt[[".pos_ga"]] > 0L
    cell_fallback <- if (lu_prep$has_cell_area) {
      cell_target_ha
    } else {
      rep(NA_real_, nrow(out_dt))
    }
    return(data.table::fifelse(pos_ga, out_dt[[".w"]], cell_fallback))
  }

  pool_lu <- tibble::tibble(
    lon = extracted$lu_pool[["lon"]],
    lat = extracted$lu_pool[["lat"]],
    polity_code = extracted$lu_pool[["polity_code"]],
    year = as.integer(extracted$lu_pool[["year"]]),
    land_use = extracted$lu_pool[["land_use"]],
    area_ha = as.numeric(extracted$lu_pool[["area_ha"]])
  )
  orig_cols <- setdiff(names(extracted$hit_in), ".cb_ck")
  aligned_pool <- .cb_align_pool_stage(
    extracted$hit_in,
    extracted$targets_rem,
    orig_cols,
    humified_weighting = "c_mass"
  )$mapped
  split_lu <- suppressMessages(
    .cb_split_cropland_groups(pool_lu, aligned_pool)
  )
  s_dt <- data.table::data.table(
    lon = split_lu$lon,
    lat = split_lu$lat,
    year = as.integer(split_lu$year),
    class_key = .cb_lu_class_key(split_lu$land_use),
    land_use = as.character(split_lu$land_use),
    area_ha = as.numeric(split_lu$area_ha)
  )
  area_agg <- s_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = c("lon", "lat", "year", "class_key", "land_use"),
    .SDcols = "area_ha"
  ]
  idx <- area_agg[
    out_dt,
    on = c("lon", "lat", "year", "class_key", "land_use"),
    which = TRUE
  ]
  area_agg[["area_ha"]][idx]
}

.chw_summarise_groups <- function(cells, n_total_cells) {
  if (nrow(cells) == 0L) {
    return(.chw_empty_summary(n_total_cells))
  }
  aff <- cells[cells$affected, , drop = FALSE]
  n_multi_cells <- nrow(unique(
    data.table::data.table(lon = cells$lon, lat = cells$lat)
  ))
  n_aff_cells <- if (nrow(aff) > 0L) {
    nrow(unique(data.table::data.table(lon = aff$lon, lat = aff$lat)))
  } else {
    0L
  }
  n_aff_cy <- if (nrow(aff) > 0L) {
    nrow(unique(data.table::data.table(
      lon = aff$lon,
      lat = aff$lat,
      year = aff$year
    )))
  } else {
    0L
  }

  ann <- cells |>
    dplyr::summarise(
      net_tgc = sum(.data$humified_c_diff_tgc_yr, na.rm = TRUE),
      abs_tgc = sum(abs(.data$humified_c_diff_tgc_yr), na.rm = TRUE),
      .by = "year"
    )
  has_tgc <- any(is.finite(cells$humified_c_diff_tgc_yr))

  tibble::tibble(
    n_total_input_cells = as.integer(n_total_cells),
    n_multi_row_groups = as.integer(nrow(cells)),
    n_multi_row_cells = as.integer(n_multi_cells),
    n_affected_groups = as.integer(nrow(aff)),
    n_affected_cells = as.integer(n_aff_cells),
    n_affected_cell_years = as.integer(n_aff_cy),
    max_abs_hf_diff = max(abs(cells$humified_frac_diff), na.rm = TRUE),
    mean_abs_hf_diff = mean(abs(cells$humified_frac_diff), na.rm = TRUE),
    mean_hf_diff = mean(cells$humified_frac_diff, na.rm = TRUE),
    max_abs_hc_diff_mgc_ha_yr = max(
      abs(cells$humified_c_diff_mgc_ha_yr),
      na.rm = TRUE
    ),
    mean_abs_hc_diff_mgc_ha_yr = mean(
      abs(cells$humified_c_diff_mgc_ha_yr),
      na.rm = TRUE
    ),
    mean_hc_diff_mgc_ha_yr = mean(
      cells$humified_c_diff_mgc_ha_yr,
      na.rm = TRUE
    ),
    total_discrepancy_area_w = sum(cells$discrepancy_area_w, na.rm = TRUE),
    max_abs_discrepancy_area_w = max(
      abs(cells$discrepancy_area_w),
      na.rm = TRUE
    ),
    max_abs_discrepancy_cmass_w = max(
      abs(cells$discrepancy_cmass_w),
      na.rm = TRUE
    ),
    net_hc_diff_tgc_yr = if (has_tgc) {
      sum(cells$humified_c_diff_tgc_yr, na.rm = TRUE)
    } else {
      NA_real_
    },
    abs_hc_diff_tgc_yr = if (has_tgc) {
      sum(abs(cells$humified_c_diff_tgc_yr), na.rm = TRUE)
    } else {
      NA_real_
    },
    max_abs_cell_hc_diff_tgc_yr = if (has_tgc) {
      max(abs(cells$humified_c_diff_tgc_yr), na.rm = TRUE)
    } else {
      NA_real_
    },
    mean_annual_net_hc_tgc_yr = if (has_tgc) mean(ann$net_tgc) else NA_real_,
    mean_annual_abs_hc_tgc_yr = if (has_tgc) mean(ann$abs_tgc) else NA_real_
  )
}

.chw_summarise_by_lu <- function(cells) {
  if (nrow(cells) == 0L) {
    return(.chw_empty_by_lu())
  }
  cells |>
    dplyr::summarise(
      n_multi_row_groups = dplyr::n(),
      n_affected_groups = sum(.data$affected),
      n_affected_cells = dplyr::n_distinct(
        paste(.data$lon[.data$affected], .data$lat[.data$affected])
      ),
      max_abs_hf_diff = max(abs(.data$humified_frac_diff), na.rm = TRUE),
      mean_abs_hf_diff = mean(abs(.data$humified_frac_diff), na.rm = TRUE),
      max_abs_hc_diff_mgc_ha_yr = max(
        abs(.data$humified_c_diff_mgc_ha_yr),
        na.rm = TRUE
      ),
      mean_abs_hc_diff_mgc_ha_yr = mean(
        abs(.data$humified_c_diff_mgc_ha_yr),
        na.rm = TRUE
      ),
      total_discrepancy_area_w = sum(.data$discrepancy_area_w, na.rm = TRUE),
      max_abs_discrepancy_cmass_w = max(
        abs(.data$discrepancy_cmass_w),
        na.rm = TRUE
      ),
      net_hc_diff_tgc_yr = if (any(is.finite(.data$humified_c_diff_tgc_yr))) {
        sum(.data$humified_c_diff_tgc_yr, na.rm = TRUE)
      } else {
        NA_real_
      },
      abs_hc_diff_tgc_yr = if (any(is.finite(.data$humified_c_diff_tgc_yr))) {
        sum(abs(.data$humified_c_diff_tgc_yr), na.rm = TRUE)
      } else {
        NA_real_
      },
      .by = "land_use"
    ) |>
    dplyr::arrange(dplyr::desc(.data$abs_hc_diff_tgc_yr), .data$land_use)
}

.chw_compare_soc_march <- function(c_inputs, land_use, model, climate, clay) {
  d <- list(
    c_inputs = c_inputs,
    land_use = land_use,
    climate = climate
  )
  if (!is.null(clay)) {
    d$clay <- clay
  }
  out_area <- build_carbon_balance(
    model = model,
    data = d,
    humified_weighting = "area",
    block_years = Inf
  )
  out_cmass <- build_carbon_balance(
    model = model,
    data = d,
    humified_weighting = "c_mass",
    block_years = Inf
  )
  keys <- c("lon", "lat", "polity_code", "land_use", "year")
  joined <- dplyr::inner_join(
    dplyr::select(
      out_area,
      dplyr::all_of(keys),
      "area_ha",
      stock_area_mgc_ha = "stock_mgc_ha",
      rate_area_mgc_ha = "rate_mgc_ha",
      son_area_kgn_ha = "son_change_kgn_ha"
    ),
    dplyr::select(
      out_cmass,
      dplyr::all_of(keys),
      stock_cmass_mgc_ha = "stock_mgc_ha",
      rate_cmass_mgc_ha = "rate_mgc_ha",
      son_cmass_kgn_ha = "son_change_kgn_ha"
    ),
    by = keys
  ) |>
    dplyr::mutate(
      stock_diff_mgc_ha = .data$stock_cmass_mgc_ha - .data$stock_area_mgc_ha,
      stock_diff_tgc = .data$stock_diff_mgc_ha * .data$area_ha / 1e6,
      rate_diff_mgc_ha = .data$rate_cmass_mgc_ha - .data$rate_area_mgc_ha,
      son_diff_kgn_ha = .data$son_cmass_kgn_ha - .data$son_area_kgn_ha
    )

  end_yr <- if (nrow(joined) > 0L) max(joined$year) else NA_integer_
  end_rows <- joined[joined$year == end_yr, , drop = FALSE]
  n_aff <- sum(
    abs(joined$stock_diff_mgc_ha) > 1e-12 |
      abs(joined$rate_diff_mgc_ha) > 1e-12
  )
  summary_tbl <- tibble::tibble(
    model = model,
    n_rows = as.integer(nrow(joined)),
    n_affected_rows = as.integer(n_aff),
    max_abs_stock_diff_mgc_ha = if (nrow(joined) > 0L) {
      max(abs(joined$stock_diff_mgc_ha), na.rm = TRUE)
    } else {
      0
    },
    mean_abs_stock_diff_mgc_ha = if (nrow(joined) > 0L) {
      mean(abs(joined$stock_diff_mgc_ha), na.rm = TRUE)
    } else {
      0
    },
    max_abs_rate_diff_mgc_ha = if (nrow(joined) > 0L) {
      max(abs(joined$rate_diff_mgc_ha), na.rm = TRUE)
    } else {
      0
    },
    max_abs_son_diff_kgn_ha = if (nrow(joined) > 0L) {
      max(abs(joined$son_diff_kgn_ha), na.rm = TRUE)
    } else {
      0
    },
    end_year = as.integer(end_yr),
    end_year_net_stock_diff_tgc = sum(end_rows$stock_diff_tgc, na.rm = TRUE),
    end_year_abs_stock_diff_tgc = sum(
      abs(end_rows$stock_diff_tgc),
      na.rm = TRUE
    )
  )
  list(model = model, summary = summary_tbl, rows = joined)
}

.chw_empty_cells <- function() {
  tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    class_key = character(),
    land_use = character(),
    n_input_rows = integer(),
    n_input_polities = integer(),
    input_polities = character(),
    march_polities = character(),
    weight_sum = numeric(),
    target_area_ha = numeric(),
    c_input_mgc_ha_yr = numeric(),
    humified_frac_area = numeric(),
    humified_frac_cmass = numeric(),
    humified_frac_diff = numeric(),
    humified_c_true_w = numeric(),
    humified_c_area_w = numeric(),
    humified_c_cmass_w = numeric(),
    discrepancy_area_w = numeric(),
    discrepancy_cmass_w = numeric(),
    humified_c_area_mgc_ha_yr = numeric(),
    humified_c_cmass_mgc_ha_yr = numeric(),
    humified_c_diff_mgc_ha_yr = numeric(),
    humified_c_diff_mgc_yr = numeric(),
    humified_c_diff_tgc_yr = numeric(),
    affected = logical()
  )
}

.chw_empty_summary <- function(n_total_cells) {
  tibble::tibble(
    n_total_input_cells = as.integer(n_total_cells),
    n_multi_row_groups = 0L,
    n_multi_row_cells = 0L,
    n_affected_groups = 0L,
    n_affected_cells = 0L,
    n_affected_cell_years = 0L,
    max_abs_hf_diff = 0,
    mean_abs_hf_diff = 0,
    mean_hf_diff = 0,
    max_abs_hc_diff_mgc_ha_yr = 0,
    mean_abs_hc_diff_mgc_ha_yr = 0,
    mean_hc_diff_mgc_ha_yr = 0,
    total_discrepancy_area_w = 0,
    max_abs_discrepancy_area_w = 0,
    max_abs_discrepancy_cmass_w = 0,
    net_hc_diff_tgc_yr = 0,
    abs_hc_diff_tgc_yr = 0,
    max_abs_cell_hc_diff_tgc_yr = 0,
    mean_annual_net_hc_tgc_yr = 0,
    mean_annual_abs_hc_tgc_yr = 0
  )
}

.chw_empty_by_lu <- function() {
  tibble::tibble(
    land_use = character(),
    n_multi_row_groups = integer(),
    n_affected_groups = integer(),
    n_affected_cells = integer(),
    max_abs_hf_diff = numeric(),
    mean_abs_hf_diff = numeric(),
    max_abs_hc_diff_mgc_ha_yr = numeric(),
    mean_abs_hc_diff_mgc_ha_yr = numeric(),
    total_discrepancy_area_w = numeric(),
    max_abs_discrepancy_cmass_w = numeric(),
    net_hc_diff_tgc_yr = numeric(),
    abs_hc_diff_tgc_yr = numeric()
  )
}
