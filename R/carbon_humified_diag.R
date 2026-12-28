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
    sc <- .chw_compare_soc_march(
      c_inputs = ci,
      land_use = lu_prep$land_use,
      model = checked$model,
      climate = checked$climate,
      clay = checked$clay
    )
    sc$summary <- whep_carry_access(
      sc$summary,
      c_inputs,
      cell_polity_march,
      climate,
      clay
    )
    sc$rows <- whep_carry_access(
      sc$rows,
      c_inputs,
      cell_polity_march,
      climate,
      clay
    )
    sc
  }

  list(
    summary = whep_carry_access(
      .chw_summarise_groups(cells, n_total_cells),
      c_inputs,
      cell_polity_march
    ),
    by_land_use = whep_carry_access(
      .chw_summarise_by_lu(cells),
      c_inputs,
      cell_polity_march
    ),
    cells = whep_carry_access(cells, c_inputs, cell_polity_march),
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

.chw_collapse_polities <- function(gid, codes, n_grp) {
  keep <- !is.na(codes)
  if (!any(keep)) {
    return(list(n = integer(n_grp), label = rep(NA_character_, n_grp)))
  }
  gid_k <- gid[keep]
  codes_k <- codes[keep]
  u_codes <- sort(unique(codes_k))
  rk <- data.table::chmatch(codes_k, u_codes)
  dt <- unique(data.table::data.table(.g = gid_k, .r = rk))
  data.table::setorderv(dt, c(".g", ".r"))

  dg <- dt[[".g"]]
  dr <- dt[[".r"]]
  counts <- tabulate(dg, nbins = n_grp)
  res <- rep(NA_character_, n_grp)
  non_empty <- which(counts > 0L)
  if (length(non_empty) == 0L) {
    return(list(n = counts, label = res))
  }

  starts <- integer(n_grp)
  ne_counts <- counts[non_empty]
  starts[non_empty] <- cumsum(c(1L, ne_counts[-length(ne_counts)]))

  g1 <- non_empty[ne_counts == 1L]
  if (length(g1) > 0L) {
    res[g1] <- u_codes[dr[starts[g1]]]
  }
  g2 <- non_empty[ne_counts == 2L]
  if (length(g2) > 0L) {
    st <- starts[g2]
    res[g2] <- paste0(u_codes[dr[st]], ";", u_codes[dr[st + 1L]])
  }
  g3 <- non_empty[ne_counts == 3L]
  if (length(g3) > 0L) {
    st <- starts[g3]
    res[g3] <- paste0(
      u_codes[dr[st]],
      ";",
      u_codes[dr[st + 1L]],
      ";",
      u_codes[dr[st + 2L]]
    )
  }
  gm <- non_empty[ne_counts >= 4L]
  if (length(gm) > 0L) {
    in_m <- dg %in% gm
    sp <- split(u_codes[dr[in_m]], dg[in_m])
    res[as.integer(names(sp))] <- vapply(
      sp,
      paste,
      character(1L),
      collapse = ";",
      USE.NAMES = FALSE
    )
  }
  list(n = counts, label = res)
}

.chw_compute_group_diffs <- function(extracted, lu_prep) {
  multi_in <- extracted$multi_in
  multi_keys <- extracted$multi_keys
  grp5 <- c("lon", "lat", "year", "class_key", "land_use")
  has_ga <- rlang::has_name(multi_in, "group_area_ha")

  n_in <- nrow(multi_in)
  gid <- vctrs::vec_group_id(multi_keys[, grp5, with = FALSE])
  first_row <- which(!duplicated(gid))
  n_grp <- length(first_row)

  w_raw <- if (has_ga) {
    data.table::fcoalesce(as.numeric(multi_in$group_area_ha), 0)
  } else {
    rep(1, n_in)
  }
  c_in <- as.numeric(multi_in$c_input_mgc_ha_yr)
  hf <- as.numeric(multi_in$humified_fraction)

  if (has_ga) {
    w_raw_dt <- data.table::data.table(.gid = gid, .w_raw = w_raw)
    w_sum_dt <- w_raw_dt[,
      lapply(.SD, sum),
      by = ".gid",
      .SDcols = ".w_raw"
    ]
    pos_ga_g <- logical(n_grp)
    pos_ga_g[w_sum_dt[[".gid"]]] <- w_sum_dt[[".w_raw"]] > 0
    has_pos_ga_row <- pos_ga_g[gid]
    w_vec <- data.table::fifelse(has_pos_ga_row, w_raw, 1)
  } else {
    pos_ga_g <- logical(n_grp)
    w_vec <- rep(1, n_in)
  }

  # Single GForce pass computing both "area" and "c_mass" pooling numerators
  # matching `.cbp_pool_multi_rows()` bit-for-bit.
  cw <- c_in * w_vec
  hfw <- hf * w_vec
  hcw <- hf * cw
  na_hf <- is.na(hf)
  agg_dt <- data.table::data.table(
    .gid = gid,
    .w = w_vec,
    .cw = data.table::fifelse(is.na(cw), 0, cw),
    .hfw = data.table::fifelse(is.na(hfw), 0, hfw),
    .hf_v = data.table::fifelse(na_hf, 0, hf),
    .hf_n = as.integer(!na_hf),
    .hcw = data.table::fifelse(is.na(hcw), 0, hcw),
    .w_hf = data.table::fifelse(na_hf, 0, w_vec)
  )
  agg <- agg_dt[,
    lapply(.SD, sum),
    by = ".gid",
    .SDcols = c(".w", ".cw", ".hfw", ".hf_v", ".hf_n", ".hcw", ".w_hf")
  ]
  g_ord <- match(seq_len(n_grp), agg[[".gid"]])

  w_sum <- agg[[".w"]][g_ord]
  c_mass <- agg[[".cw"]][g_ord]
  hfw_sum <- agg[[".hfw"]][g_ord]
  hf_v_sum <- agg[[".hf_v"]][g_ord]
  hf_n_sum <- agg[[".hf_n"]][g_ord]
  hc_true_w <- agg[[".hcw"]][g_ord]
  w_hf_sum <- agg[[".w_hf"]][g_ord]

  c_agg <- data.table::fifelse(w_sum > 0, c_mass / w_sum, 0)
  hf_mean <- hf_v_sum / hf_n_sum
  hf_a <- data.table::fifelse(
    c_mass > 0,
    hfw_sum * c_agg / c_mass,
    hf_mean
  )
  hf_area <- data.table::fifelse(w_hf_sum > 0, hfw_sum / w_hf_sum, 0)
  hf_c <- data.table::fifelse(
    c_mass > 0,
    hc_true_w / c_mass,
    hf_area
  )
  hf_diff <- hf_c - hf_a

  hc_a_ha <- data.table::fifelse(c_agg == 0, 0, hf_a * c_agg)
  hc_c_ha <- data.table::fifelse(c_agg == 0, 0, hf_c * c_agg)
  hc_diff_ha <- hc_c_ha - hc_a_ha

  hc_a_w <- hc_a_ha * w_sum
  hc_c_w <- hc_c_ha * w_sum
  disc_a_w <- hc_true_w - hc_a_w
  disc_c_w <- hc_true_w - hc_c_w

  pol_info <- .chw_collapse_polities(gid, multi_keys[["polity_code"]], n_grp)
  n_rows_g <- tabulate(gid, nbins = n_grp)

  tgt_dt <- extracted$targets_rem
  grp4 <- c("lon", "lat", "year", "class_key")
  tgid <- vctrs::vec_group_id(tgt_dt[, grp4, with = FALSE])
  t_first <- which(!duplicated(tgid))
  n_tgrp <- length(t_first)
  t_sum_dt <- data.table::data.table(
    .tgid = tgid,
    .tha = as.numeric(tgt_dt[["target_ha"]])
  )[,
    lapply(.SD, sum, na.rm = TRUE),
    by = ".tgid",
    .SDcols = ".tha"
  ]
  t_ord <- match(seq_len(n_tgrp), t_sum_dt[[".tgid"]])
  t_pol <- .chw_collapse_polities(tgid, tgt_dt[["polity_code"]], n_tgrp)
  tgt_meta <- data.table::data.table(
    lon = tgt_dt[["lon"]][t_first],
    lat = tgt_dt[["lat"]][t_first],
    year = tgt_dt[["year"]][t_first],
    class_key = tgt_dt[["class_key"]][t_first],
    march_polities = t_pol$label,
    cell_target_ha = t_sum_dt[[".tha"]][t_ord]
  )

  out_dt <- data.table::data.table(
    lon = multi_keys[["lon"]][first_row],
    lat = multi_keys[["lat"]][first_row],
    year = as.integer(multi_keys[["year"]][first_row]),
    class_key = multi_keys[["class_key"]][first_row],
    land_use = multi_keys[["land_use"]][first_row],
    .w = w_sum,
    .pos_ga = as.integer(pos_ga_g)
  )
  tm_idx <- tgt_meta[
    out_dt,
    on = c("lon", "lat", "year", "class_key"),
    which = TRUE
  ]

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

  out_yr <- out_dt[["year"]]
  out_lon <- out_dt[["lon"]]
  out_lat <- out_dt[["lat"]]
  out_lu <- out_dt[["land_use"]]
  ord <- order(
    -abs(hc_diff_ha),
    out_yr,
    out_lon,
    out_lat,
    out_lu,
    method = "radix",
    na.last = TRUE
  )

  tibble::new_tibble(
    list(
      lon = out_lon[ord],
      lat = out_lat[ord],
      year = out_yr[ord],
      class_key = out_dt[["class_key"]][ord],
      land_use = out_lu[ord],
      n_input_rows = as.integer(n_rows_g[ord]),
      n_input_polities = as.integer(pol_info$n[ord]),
      input_polities = pol_info$label[ord],
      march_polities = tgt_meta[["march_polities"]][tm_idx][ord],
      weight_sum = w_sum[ord],
      target_area_ha = target_ha[ord],
      c_input_mgc_ha_yr = c_agg[ord],
      humified_frac_area = hf_a[ord],
      humified_frac_cmass = hf_c[ord],
      humified_frac_diff = hf_diff[ord],
      humified_c_true_w = hc_true_w[ord],
      humified_c_area_w = hc_a_w[ord],
      humified_c_cmass_w = hc_c_w[ord],
      discrepancy_area_w = disc_a_w[ord],
      discrepancy_cmass_w = disc_c_w[ord],
      humified_c_area_mgc_ha_yr = hc_a_ha[ord],
      humified_c_cmass_mgc_ha_yr = hc_c_ha[ord],
      humified_c_diff_mgc_ha_yr = hc_diff_ha[ord],
      humified_c_diff_mgc_yr = hc_diff_mgc[ord],
      humified_c_diff_tgc_yr = hc_diff_tgc[ord],
      affected = affected[ord]
    ),
    nrow = n_grp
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

  u_lu <- unique(extracted$hit_in$land_use)
  has_grouped_crop <- rlang::has_name(extracted$hit_in, "group_area_ha") &&
    any(.soc_is_cropland(u_lu) & u_lu != "cropland")

  if (!has_grouped_crop) {
    s_dt <- extracted$lu_pool
  } else {
    pool_lu <- tibble::new_tibble(
      list(
        lon = extracted$lu_pool[["lon"]],
        lat = extracted$lu_pool[["lat"]],
        polity_code = extracted$lu_pool[["polity_code"]],
        year = as.integer(extracted$lu_pool[["year"]]),
        land_use = extracted$lu_pool[["land_use"]],
        area_ha = as.numeric(extracted$lu_pool[["area_ha"]])
      ),
      nrow = nrow(extracted$lu_pool)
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
  }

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

.chw_safe_max <- function(x) {
  fin <- x[is.finite(x)]
  if (length(fin) == 0L) NA_real_ else max(fin)
}

.chw_safe_mean <- function(x) {
  fin <- x[is.finite(x)]
  if (length(fin) == 0L) NA_real_ else mean(fin)
}

.chw_safe_sum <- function(x) {
  fin <- x[is.finite(x)]
  if (length(fin) == 0L) NA_real_ else sum(fin)
}

.chw_summarise_groups <- function(cells, n_total_cells) {
  if (nrow(cells) == 0L) {
    return(.chw_empty_summary(n_total_cells))
  }
  aff_mask <- cells$affected
  n_aff <- sum(aff_mask)
  n_multi_cells <- data.table::uniqueN(
    data.table::data.table(lon = cells$lon, lat = cells$lat)
  )
  n_aff_cells <- if (n_aff > 0L) {
    data.table::uniqueN(
      data.table::data.table(
        lon = cells$lon[aff_mask],
        lat = cells$lat[aff_mask]
      )
    )
  } else {
    0L
  }
  n_aff_cy <- if (n_aff > 0L) {
    data.table::uniqueN(
      data.table::data.table(
        lon = cells$lon[aff_mask],
        lat = cells$lat[aff_mask],
        year = cells$year[aff_mask]
      )
    )
  } else {
    0L
  }

  tgc <- cells$humified_c_diff_tgc_yr
  fin_tgc <- is.finite(tgc)
  if (any(fin_tgc)) {
    ann_dt <- data.table::data.table(
      year = cells$year[fin_tgc],
      net_tgc = tgc[fin_tgc],
      abs_tgc = abs(tgc[fin_tgc])
    )[,
      lapply(.SD, sum),
      by = "year",
      .SDcols = c("net_tgc", "abs_tgc")
    ]
    mean_ann_net <- mean(ann_dt[["net_tgc"]])
    mean_ann_abs <- mean(ann_dt[["abs_tgc"]])
  } else {
    mean_ann_net <- NA_real_
    mean_ann_abs <- NA_real_
  }

  hf_diff <- cells$humified_frac_diff
  hc_diff <- cells$humified_c_diff_mgc_ha_yr
  disc_a <- cells$discrepancy_area_w
  disc_c <- cells$discrepancy_cmass_w

  tibble::new_tibble(
    list(
      n_total_input_cells = as.integer(n_total_cells),
      n_multi_row_groups = as.integer(nrow(cells)),
      n_multi_row_cells = as.integer(n_multi_cells),
      n_affected_groups = as.integer(n_aff),
      n_affected_cells = as.integer(n_aff_cells),
      n_affected_cell_years = as.integer(n_aff_cy),
      max_abs_hf_diff = .chw_safe_max(abs(hf_diff)),
      mean_abs_hf_diff = .chw_safe_mean(abs(hf_diff)),
      mean_hf_diff = .chw_safe_mean(hf_diff),
      max_abs_hc_diff_mgc_ha_yr = .chw_safe_max(abs(hc_diff)),
      mean_abs_hc_diff_mgc_ha_yr = .chw_safe_mean(abs(hc_diff)),
      mean_hc_diff_mgc_ha_yr = .chw_safe_mean(hc_diff),
      total_discrepancy_area_w = .chw_safe_sum(disc_a),
      max_abs_discrepancy_area_w = .chw_safe_max(abs(disc_a)),
      max_abs_discrepancy_cmass_w = .chw_safe_max(abs(disc_c)),
      net_hc_diff_tgc_yr = .chw_safe_sum(tgc),
      abs_hc_diff_tgc_yr = .chw_safe_sum(abs(tgc)),
      max_abs_cell_hc_diff_tgc_yr = .chw_safe_max(abs(tgc)),
      mean_annual_net_hc_tgc_yr = mean_ann_net,
      mean_annual_abs_hc_tgc_yr = mean_ann_abs
    ),
    nrow = 1L
  )
}

.chw_summarise_by_lu <- function(cells) {
  if (nrow(cells) == 0L) {
    return(.chw_empty_by_lu())
  }
  lu_vec <- cells$land_use
  u_lu <- unique(lu_vec)
  n_lu <- length(u_lu)
  lu_id <- data.table::chmatch(lu_vec, u_lu)
  idx_list <- split(seq_len(nrow(cells)), lu_id)

  aff <- cells$affected
  aff_cells <- integer(n_lu)
  if (any(aff)) {
    aff_u <- unique(data.table::data.table(
      .lu = lu_id[aff],
      lon = cells$lon[aff],
      lat = cells$lat[aff]
    ))
    aff_cells <- tabulate(aff_u[[".lu"]], nbins = n_lu)
  }

  abs_hf <- abs(cells$humified_frac_diff)
  abs_hc <- abs(cells$humified_c_diff_mgc_ha_yr)
  disc_a <- cells$discrepancy_area_w
  abs_disc_c <- abs(cells$discrepancy_cmass_w)
  tgc <- cells$humified_c_diff_tgc_yr

  n_multi <- lengths(idx_list, use.names = FALSE)
  n_aff_g <- vapply(
    idx_list,
    function(i) as.integer(sum(aff[i])),
    integer(1L),
    USE.NAMES = FALSE
  )
  max_hf <- vapply(
    idx_list,
    function(i) .chw_safe_max(abs_hf[i]),
    numeric(1L),
    USE.NAMES = FALSE
  )
  mean_hf <- vapply(
    idx_list,
    function(i) .chw_safe_mean(abs_hf[i]),
    numeric(1L),
    USE.NAMES = FALSE
  )
  max_hc <- vapply(
    idx_list,
    function(i) .chw_safe_max(abs_hc[i]),
    numeric(1L),
    USE.NAMES = FALSE
  )
  mean_hc <- vapply(
    idx_list,
    function(i) .chw_safe_mean(abs_hc[i]),
    numeric(1L),
    USE.NAMES = FALSE
  )
  tot_da <- vapply(
    idx_list,
    function(i) .chw_safe_sum(disc_a[i]),
    numeric(1L),
    USE.NAMES = FALSE
  )
  max_dc <- vapply(
    idx_list,
    function(i) .chw_safe_max(abs_disc_c[i]),
    numeric(1L),
    USE.NAMES = FALSE
  )
  net_tgc <- vapply(
    idx_list,
    function(i) .chw_safe_sum(tgc[i]),
    numeric(1L),
    USE.NAMES = FALSE
  )
  abs_tgc <- vapply(
    idx_list,
    function(i) .chw_safe_sum(abs(tgc[i])),
    numeric(1L),
    USE.NAMES = FALSE
  )

  ord <- order(-abs_tgc, u_lu, method = "radix", na.last = TRUE)
  tibble::new_tibble(
    list(
      land_use = u_lu[ord],
      n_multi_row_groups = as.integer(n_multi[ord]),
      n_affected_groups = n_aff_g[ord],
      n_affected_cells = as.integer(aff_cells[ord]),
      max_abs_hf_diff = max_hf[ord],
      mean_abs_hf_diff = mean_hf[ord],
      max_abs_hc_diff_mgc_ha_yr = max_hc[ord],
      mean_abs_hc_diff_mgc_ha_yr = mean_hc[ord],
      total_discrepancy_area_w = tot_da[ord],
      max_abs_discrepancy_cmass_w = max_dc[ord],
      net_hc_diff_tgc_yr = net_tgc[ord],
      abs_hc_diff_tgc_yr = abs_tgc[ord]
    ),
    nrow = n_lu
  )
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
      abs(joined$rate_diff_mgc_ha) > 1e-12,
    na.rm = TRUE
  )
  summary_tbl <- tibble::tibble(
    model = model,
    n_rows = as.integer(nrow(joined)),
    n_affected_rows = as.integer(n_aff),
    max_abs_stock_diff_mgc_ha = if (nrow(joined) > 0L) {
      .chw_safe_max(abs(joined$stock_diff_mgc_ha))
    } else {
      0
    },
    mean_abs_stock_diff_mgc_ha = if (nrow(joined) > 0L) {
      .chw_safe_mean(abs(joined$stock_diff_mgc_ha))
    } else {
      0
    },
    max_abs_rate_diff_mgc_ha = if (nrow(joined) > 0L) {
      .chw_safe_max(abs(joined$rate_diff_mgc_ha))
    } else {
      0
    },
    max_abs_son_diff_kgn_ha = if (nrow(joined) > 0L) {
      .chw_safe_max(abs(joined$son_diff_kgn_ha))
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
  list(
    model = model,
    summary = whep_carry_access(summary_tbl, out_area, out_cmass),
    rows = whep_carry_access(joined, out_area, out_cmass)
  )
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
