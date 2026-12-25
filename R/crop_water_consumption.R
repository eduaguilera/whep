# Per-CFT consumptive water and net irrigation requirement, kept per band.
#
# build_water_balance() reads the same three per-CFT LPJmL cubes and sums
# their bands to a whole-cell depth before anything can use them, so the crop
# identity is gone by the time a consumer sees `blue_consump_mm` (#916). This
# builder applies the identical stand-fraction weighting
# (.wb_band_consump(), shared with build_water_balance()) and stops one step
# short of that sum. Summed over bands it reproduces build_water_balance()'s
# three per-CFT columns exactly; that identity is what the tests pin.
#
# It stays at LPJmL CFT grain on purpose. Attributing a band to WHEP items
# through cft_mapping is many-to-one (35 of the 58 crop CBS commodities fall
# into "others"), and how to split a band between the items sharing it is a
# methodological choice this function does not make.

#' Build per-crop consumptive water from an LPJmL run, one row per band.
#'
#' @description
#' Returns the LPJmL per-crop-functional-type (CFT) consumptive blue and green
#' water and net irrigation requirement **per band**, rather than summed to the
#' cell as [build_water_balance()] reports them. Each value is the band's
#' water expressed as a depth over the whole cell (mm/yr): the per-stand
#' density LPJmL writes, multiplied by the band's stand fraction. That is the
#' same weighting [build_water_balance()] applies before summing, so summing
#' this output over bands per cell-year returns its `blue_consump_mm`,
#' `green_consump_mm` and `cft_nir_mm` exactly.
#'
#' It is the annual, consumptive counterpart of [build_crop_water_use()],
#' which keeps the *applied* irrigation (`cft_airrig_month`) per crop and
#' month. The two read different LPJmL outputs and answer different
#' questions (water evaporated by a crop versus water delivered to it), and
#' share the band vocabulary and the `crop_group` column.
#'
#' The crop dimension is LPJmL's, not WHEP's: a run distinguishes about 16
#' CFTs (each rainfed and irrigated), and many WHEP items share one CFT --
#' wheat and barley are both `temperate cereals`, and most fruit, vegetable,
#' fibre and stimulant crops fall into `others`. Water is therefore resolved
#' **per CFT band**, never per WHEP item. Mapping a band to items (for
#' example through `cft_mapping`) and deciding how to split it among the
#' items that share it are left to the caller; neither is done here.
#'
#' Two cautions carried over from the reader. On an LPJmL 6.x run without the
#' green/blue fix (lbm364dl/LPJmL#3) the blue/green split of the consumptive
#' cubes is unusable; the same data check [build_water_balance()] runs warns
#' when rainfed bands carry blue water (class `whep_rainfed_blue_water`),
#' while `blue + green` stays valid. And `cft_nir_mm` is the net irrigation
#' *requirement*, not the gross water applied; which of the two a footprint
#' should charge is a methodological choice.
#'
#' @param resolution `"grid"` (per cell and band, depths in mm/yr, default)
#'   or `"polity"` (per `area_code`, `year` and band, volumes in m3/yr).
#' @param years Optional integer vector of calendar years to read. `NULL`
#'   reads every year the files carry; each per-CFT cube is about 3 GB for a
#'   full run, so restrict it when reading from disk.
#' @param bands Optional character vector of band names (e.g.
#'   `"rainfed grassland"`) to keep. `NULL` keeps every band. Matched on the
#'   `band_name` the file carries, as in [build_water_balance()]; an unknown
#'   name aborts.
#' @param data Optional named list of pre-loaded inputs, each falling back to
#'   [read_lpjml_hydrology()] (restricted to `years`) when absent:
#'   `cft_consump_water_b`, `cft_consump_water_g` and `cft_nir` (each `lon`,
#'   `lat`, `year`, `band` and/or `band_name`, `value` mm/yr per stand),
#'   `stand_frac` (the same key, `value` the stand fraction of the cell) and,
#'   for `resolution = "polity"` only, the required `cell_polity` crosswalk
#'   (`lon`, `lat`, `area_code`, `polity_frac`, `cell_area_ha`).
#' @param example If `TRUE`, run on a small built-in fixture instead of
#'   reading data. Defaults to `FALSE`.
#' @return A tibble. For `resolution = "grid"`: `lon`, `lat`, `year`, `band`
#'   (when the input carries it), `band_name`, `crop_group` (the soil-carbon
#'   crop group of the band, as in [build_crop_water_use()]: `NA` for the
#'   `others`, grassland and bioenergy bands), `stand_frac`, and
#'   `blue_consump_mm`, `green_consump_mm` and `cft_nir_mm` (mm/yr over the
#'   whole cell; `NA` where that cube does not carry the band or was not
#'   supplied). Divide by `stand_frac` for a per-hectare-of-crop intensity.
#'   Band rows NA in every term (cells LPJmL did not simulate) are dropped;
#'   they carry no water, so no band sum changes. For `resolution = "polity"`: `year`, `area_code`, the band
#'   columns, `stand_area_ha`, and `blue_consump_m3`, `green_consump_m3` and
#'   `cft_nir_m3`, each the depth times `polity_frac * cell_area_ha` (the
#'   weight [build_water_balance()] uses for its polity means) summed over
#'   the polity's cells, plus the polity columns below.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_crop_water_consumption(example = TRUE)
#' build_crop_water_consumption(resolution = "polity", example = TRUE)
build_crop_water_consumption <- function(
  resolution = c("grid", "polity"),
  years = NULL,
  bands = NULL,
  data = list(),
  example = FALSE
) {
  resolution <- rlang::arg_match(resolution)
  if (isTRUE(example)) {
    data <- .example_cft_water_inputs()
  }
  data <- .cwc_read_inputs(data, years)
  grid <- .cwc_grid(data, bands)
  if (resolution == "grid") {
    return(grid)
  }
  .cwc_aggregate_polity(grid, data$cell_polity) |>
    .balance_polity_tail() |>
    whep_carry_access(grid, data$cell_polity)
}

# ---- Private helpers --------------------------------------------------

# Names of the per-CFT water cubes and the output column each becomes.
.cwc_cubes <- function() {
  c(
    cft_consump_water_b = "blue_consump_mm",
    cft_consump_water_g = "green_consump_mm",
    cft_nir = "cft_nir_mm"
  )
}

# Fill each absent cube from the reader, then the stand fractions for the
# years those cubes cover.
.cwc_read_inputs <- function(data, years) {
  for_read <- setdiff(names(.cwc_cubes()), names(data))
  read <- purrr::map(
    rlang::set_names(for_read),
    \(var) read_lpjml_hydrology(var, years = years, monthly = FALSE)
  )
  data <- c(data, read)
  data$stand_frac <- .wb_stand_frac(data)
  data
}

# Weight each cube per band and join the three on the cell-year-band key.
.cwc_grid <- function(data, bands) {
  .cnwp_warn_rainfed_blue(data$cft_consump_water_b, data$cft_consump_water_g)
  cubes <- .cwc_cubes()
  raws <- list()
  for (var in names(cubes)) {
    raw <- data[[var]]
    if (!is.null(raw)) {
      raws[[var]] <- .cnwp_cwc_filter_bands(raw, bands)
    }
  }
  if (length(raws) == 0L) {
    cli::cli_abort("No per-CFT water cube supplied or readable.")
  }
  sf <- data$stand_frac
  if (is.null(sf)) {
    first_var <- names(raws)[[1L]]
    .wb_weight_by_stand(raws[[first_var]], cubes[[first_var]], NULL)
  }
  sf_use <- if (!is.null(bands) && rlang::has_name(sf, "band_name")) {
    bn <- sf[["band_name"]]
    sf[!is.na(bn) & bn %in% bands, , drop = FALSE]
  } else {
    sf
  }
  key <- .wb_band_key(raws[[1L]], sf_use)
  .check_columns(
    sf_use,
    c("lon", "lat", "year", key, "value"),
    "data$stand_frac"
  )
  if (.cnwp_cwc_is_aligned(raws, sf_use, key)) {
    grid <- .cnwp_cwc_grid_aligned(raws, sf_use, cubes, key)
  } else {
    grid <- .cnwp_cwc_grid_joined(raws, sf_use, cubes)
  }
  grid |>
    .cwc_complete_columns(cubes) |>
    .cwc_drop_unsimulated(cubes) |>
    .cwc_label_bands() |>
    whep_carry_access(
      data$cft_consump_water_b,
      data$cft_consump_water_g,
      data$cft_nir,
      data$stand_frac
    )
}

.cnwp_rainfed_sum <- function(raw) {
  if (is.null(raw) || !rlang::has_name(raw, "band_name")) {
    return(NULL)
  }
  bn <- raw[["band_name"]]
  u <- unique(bn)
  rf <- u[!is.na(u) & startsWith(as.character(u), "rainfed")]
  if (length(rf) == 0L) {
    return(NULL)
  }
  mask <- bn %in% rf
  if (!any(mask)) {
    return(NULL)
  }
  sum(raw[["value"]][mask], na.rm = TRUE)
}

.cnwp_warn_rainfed_blue <- function(blue, green, tol = 0.10) {
  b_sum <- .cnwp_rainfed_sum(blue)
  if (is.null(b_sum)) {
    return(invisible(NULL))
  }
  g_sum <- .cnwp_rainfed_sum(green)
  if (is.null(g_sum)) {
    return(invisible(NULL))
  }
  tot <- b_sum + g_sum
  if (tot <= 0 || (b_sum / tot) <= tol) {
    return(invisible(NULL))
  }
  .wb_warn_rainfed_blue(blue, green, tol = tol)
}

.cnwp_cwc_filter_bands <- function(raw, bands) {
  if (is.null(bands)) {
    return(raw)
  }
  if (!rlang::has_name(raw, "band_name")) {
    return(.wb_filter_bands(raw, bands))
  }
  u <- unique(raw[["band_name"]])
  if (length(setdiff(bands, u)) > 0L) {
    return(.wb_filter_bands(raw, bands))
  }
  bn <- raw[["band_name"]]
  raw[!is.na(bn) & bn %in% bands, , drop = FALSE]
}

.cnwp_cwc_is_aligned <- function(raws, sf, key) {
  n <- nrow(sf)
  sf_lon <- sf[["lon"]]
  sf_lat <- sf[["lat"]]
  sf_yr <- sf[["year"]]
  sf_k <- sf[[key]]
  first <- raws[[1L]]
  has_band <- rlang::has_name(first, "band")
  has_bn <- rlang::has_name(first, "band_name")
  for (r in raws) {
    if (
      nrow(r) != n ||
        !identical(r[["lon"]], sf_lon) ||
        !identical(r[["lat"]], sf_lat) ||
        !identical(r[["year"]], sf_yr) ||
        !identical(r[[key]], sf_k) ||
        !identical(rlang::has_name(r, "band"), has_band) ||
        !identical(rlang::has_name(r, "band_name"), has_bn)
    ) {
      return(FALSE)
    }
    if (has_band && !identical(r[["band"]], first[["band"]])) {
      return(FALSE)
    }
    if (has_bn && !identical(r[["band_name"]], first[["band_name"]])) {
      return(FALSE)
    }
  }
  TRUE
}

.cnwp_cwc_check_stand <- function(raw, sf_val, out_col, key) {
  val <- raw[["value"]]
  pos_idx <- which(val > 0)
  if (length(pos_idx) > 0L) {
    sf_pos <- sf_val[pos_idx]
    if (!any(!is.na(sf_pos) & sf_pos > 0)) {
      .wb_check_stand_supplied(
        tibble::tibble(value = val[pos_idx], stand_frac = sf_pos),
        out_col
      )
    }
    if (anyNA(sf_pos)) {
      bad_idx <- pos_idx[is.na(sf_pos)]
      bad_tbl <- tibble::tibble(
        year = raw[["year"]][bad_idx],
        value = val[bad_idx],
        stand_frac = NA_real_
      )
      bad_tbl[[key]] <- raw[[key]][bad_idx]
      .wb_check_stand_match(bad_tbl, out_col, key)
    }
  }
  invisible(NULL)
}

.cnwp_cwc_grid_aligned <- function(raws, sf, cubes, key) {
  first <- raws[[1L]]
  sf_raw <- sf[["value"]]
  sf_clean <- data.table::fcoalesce(as.double(sf_raw), 0)
  out_list <- list(
    lon = first[["lon"]],
    lat = first[["lat"]],
    year = first[["year"]]
  )
  if (rlang::has_name(first, "band")) {
    out_list[["band"]] <- first[["band"]]
  }
  if (rlang::has_name(first, "band_name")) {
    bn_first <- first[["band_name"]]
    out_list[["band_name"]] <- if (is.factor(bn_first)) {
      as.character(bn_first)
    } else {
      bn_first
    }
  }
  out_list[["stand_frac"]] <- sf_clean
  for (var in names(raws)) {
    out_col <- cubes[[var]]
    r <- raws[[var]]
    .cnwp_cwc_check_stand(r, sf_raw, out_col, key)
    out_list[[out_col]] <- r[["value"]] * sf_clean
  }
  tibble::new_tibble(out_list, nrow = nrow(first))
}

.cnwp_cwc_grid_joined <- function(raws, sf, cubes) {
  parts <- list()
  sf_cache <- list()
  first_has_band <- rlang::has_name(raws[[1L]], "band")
  first_has_bn <- rlang::has_name(raws[[1L]], "band_name")
  same_band_cols <- all(vapply(
    raws,
    function(r) {
      identical(rlang::has_name(r, "band"), first_has_band) &&
        identical(rlang::has_name(r, "band_name"), first_has_bn)
    },
    logical(1L)
  ))
  for (var in names(raws)) {
    out_col <- cubes[[var]]
    r <- raws[[var]]
    if (same_band_cols) {
      keep_val <- !is.na(r[["value"]])
      if (!all(keep_val)) {
        r <- r[keep_val, , drop = FALSE]
      }
    }
    key <- .wb_band_key(r, sf)
    .check_columns(
      sf,
      c("lon", "lat", "year", key, "value"),
      "data$stand_frac"
    )
    if (is.null(sf_cache[[key]])) {
      sf_dt <- data.table::data.table(
        lon = as.double(sf[["lon"]]),
        lat = as.double(sf[["lat"]]),
        year = sf[["year"]],
        stand_frac = as.double(sf[["value"]])
      )
      sf_k <- sf[[key]]
      if (identical(key, "band_name") && is.factor(sf_k)) {
        sf_k <- as.character(sf_k)
      }
      data.table::set(sf_dt, j = key, value = sf_k)
      data.table::setkeyv(sf_dt, c("lon", "lat", "year", key))
      sf_cache[[key]] <- sf_dt
    }
    sf_dt <- sf_cache[[key]]
    r_dt <- data.table::setDT(as.list(r))
    if (
      rlang::has_name(r_dt, "band_name") &&
        is.factor(r_dt[["band_name"]])
    ) {
      data.table::set(
        r_dt,
        j = "band_name",
        value = as.character(r_dt[["band_name"]])
      )
    }
    if (!is.double(r_dt[["lon"]])) {
      data.table::set(r_dt, j = "lon", value = as.double(r_dt[["lon"]]))
    }
    if (!is.double(r_dt[["lat"]])) {
      data.table::set(r_dt, j = "lat", value = as.double(r_dt[["lat"]]))
    }
    if (is.integer(r_dt[["year"]]) && !is.integer(sf_dt[["year"]])) {
      data.table::set(
        sf_dt,
        j = "year",
        value = as.integer(sf_dt[["year"]])
      )
      data.table::setkeyv(sf_dt, c("lon", "lat", "year", key))
    } else if (is.double(r_dt[["year"]]) && !is.double(sf_dt[["year"]])) {
      data.table::set(
        sf_dt,
        j = "year",
        value = as.double(sf_dt[["year"]])
      )
      data.table::setkeyv(sf_dt, c("lon", "lat", "year", key))
    }
    joined <- sf_dt[
      r_dt,
      on = c("lon", "lat", "year", key),
      allow.cartesian = TRUE
    ]
    sf_raw <- joined[["stand_frac"]]
    .cnwp_cwc_check_stand(joined, sf_raw, out_col, key)
    sf_clean <- data.table::fcoalesce(sf_raw, 0)
    keep_cols <- c(
      "lon",
      "lat",
      "year",
      intersect(c("band", "band_name"), names(joined))
    )
    part <- joined[, keep_cols, with = FALSE]
    data.table::set(part, j = "stand_frac", value = sf_clean)
    data.table::set(part, j = out_col, value = joined[["value"]] * sf_clean)
    parts[[var]] <- part
  }
  res <- parts[[1L]]
  if (length(parts) > 1L) {
    for (i in seq.int(2L, length(parts))) {
      y <- parts[[i]]
      jkey <- intersect(
        c("lon", "lat", "year", "band", "band_name"),
        intersect(names(res), names(y))
      )
      if (!any(c("band", "band_name") %in% jkey)) {
        cli::cli_abort(
          c(
            "Cannot join per-CFT cubes without a shared band key.",
            i = "Supplied per-CFT cubes must share {.field band_name} or
                 {.field band}."
          ),
          class = "whep_cwc_band_key"
        )
      }
      data.table::setkeyv(res, jkey)
      data.table::setkeyv(y, jkey)
      res <- merge(
        res,
        y,
        by = jkey,
        all = TRUE,
        sort = FALSE,
        suffixes = c("", ".y")
      )
      data.table::set(
        res,
        j = "stand_frac",
        value = data.table::fcoalesce(
          res[["stand_frac"]],
          res[["stand_frac.y"]]
        )
      )
      data.table::set(res, j = "stand_frac.y", value = NULL)
    }
  }
  tibble::new_tibble(.subset(res, seq_along(res)), nrow = nrow(res))
}

# Drop band rows where every term is NA: the cubes span the full 720 x 277
# grid, and a cell LPJmL did not simulate (ocean, ice) carries NA on every
# band -- 4,500,640 of 6,382,080 rows on the 2010 global run. They hold no
# water, so dropping them changes no band sum; a row where only one cube is
# NA is kept, so a missing term stays visibly NA.
.cwc_drop_unsimulated <- function(grid, cubes) {
  cols <- unname(cubes)
  keep <- !is.na(grid[[cols[[1L]]]])
  if (length(cols) > 1L) {
    for (col in cols[-1L]) {
      keep <- keep | !is.na(grid[[col]])
    }
  }
  if (all(keep)) {
    return(grid)
  }
  grid[keep, , drop = FALSE]
}

# Add an all-NA column for every cube that was not supplied, so the output
# schema does not depend on which inputs were present.
.cwc_complete_columns <- function(grid, cubes) {
  cube_cols <- unname(cubes)
  missing <- setdiff(cube_cols, names(grid))
  if (length(missing) > 0L) {
    n <- nrow(grid)
    for (col in missing) {
      grid[[col]] <- rep(NA_real_, n)
    }
  }
  base_cols <- setdiff(names(grid), cube_cols)
  sf_pos <- match("stand_frac", base_cols)
  if (!is.na(sf_pos)) {
    order_cols <- c(
      base_cols[seq_len(sf_pos)],
      cube_cols,
      base_cols[seq_along(base_cols) > sf_pos]
    )
    grid <- grid[order_cols]
  }
  grid
}

# The soil-carbon crop group of each band, in build_crop_water_use()'s
# vocabulary so the two per-crop water layers share it.
.cwc_label_bands <- function(grid) {
  if (!rlang::has_name(grid, "band_name")) {
    grid$band_name <- rep(NA_character_, nrow(grid))
  }
  grid$crop_group <- .cwu_band_group(grid[["band_name"]])
  nms <- setdiff(names(grid), "crop_group")
  bn_pos <- match("band_name", nms)
  order_cols <- c(
    nms[seq_len(bn_pos)],
    "crop_group",
    nms[seq_along(nms) > bn_pos]
  )
  tibble::as_tibble(grid[order_cols])
}

# Aggregate the per-band depths to per-polity volumes: mm over a cell times
# its polity-allocated hectares, times 10 (1 mm over 1 ha is 10 m3).
.cwc_aggregate_polity <- function(grid, crosswalk) {
  cw_in <- crosswalk
  crosswalk <- .wb_normalize_cell_polity(
    crosswalk,
    c("polity_frac", "cell_area_ha")
  )
  .cwc_check_polity_join(grid, crosswalk)
  keys <- intersect(c("band", "band_name", "crop_group"), names(grid))
  is_native <- rlang::has_name(crosswalk, "polity_code") &&
    !rlang::has_name(crosswalk, "area_code")
  if (is_native) {
    cw_entered <- .nb_enter_polity(
      crosswalk,
      year_col = NULL,
      legacy = FALSE
    )
    cw_use <- cw_entered$data
    entered <- list(legacy = FALSE, map = NULL)
  } else {
    cw_use <- crosswalk
    entered <- NULL
  }
  if (nrow(grid) == 0L) {
    out <- tibble::tibble(
      year = grid[["year"]][0L],
      polity_code = character()
    )
    for (k in keys) {
      out[[k]] <- grid[[k]][0L]
    }
    out$stand_area_ha <- numeric()
    out$blue_consump_m3 <- numeric()
    out$green_consump_m3 <- numeric()
    out$cft_nir_m3 <- numeric()
    if (!is_native) {
      entered <- .nb_enter_polity(
        dplyr::inner_join(grid, cw_use, by = c("lon", "lat"))
      )
      return(whep_carry_access(.nb_exit_polity(out, entered), grid, cw_in))
    }
    return(whep_carry_access(out, grid, cw_in))
  }
  g_dt <- data.table::setDT(as.list(grid))
  cw_dt <- data.table::setDT(as.list(cw_use))
  if (!is.double(g_dt[["lon"]])) {
    data.table::set(g_dt, j = "lon", value = as.double(g_dt[["lon"]]))
  }
  if (!is.double(g_dt[["lat"]])) {
    data.table::set(g_dt, j = "lat", value = as.double(g_dt[["lat"]]))
  }
  if (!is.double(cw_dt[["lon"]])) {
    data.table::set(cw_dt, j = "lon", value = as.double(cw_dt[["lon"]]))
  }
  if (!is.double(cw_dt[["lat"]])) {
    data.table::set(cw_dt, j = "lat", value = as.double(cw_dt[["lat"]]))
  }
  joined <- cw_dt[
    g_dt,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  if (!is_native) {
    if (
      rlang::has_name(joined, "area_code") &&
        !rlang::has_name(joined, "polity_code") &&
        !rlang::has_name(joined, "reporting_polity_code")
    ) {
      ya_dt <- unique(data.table::data.table(
        year = joined[["year"]],
        area_code = joined[["area_code"]]
      ))
      entered <- .nb_enter_polity(tibble::as_tibble(ya_dt))
      ya_map <- data.table::data.table(
        year = ya_dt[["year"]],
        area_code = ya_dt[["area_code"]],
        polity_code = entered$data[["polity_code"]]
      )
      pol_vec <- ya_map[
        joined,
        on = c("year", "area_code")
      ][["polity_code"]]
      data.table::set(joined, j = "polity_code", value = pol_vec)
      data.table::set(joined, j = "area_code", value = NULL)
    } else {
      data.table::setDF(joined)
      entered <- .nb_enter_polity(tibble::as_tibble(joined))
      joined <- data.table::as.data.table(entered$data)
    }
  }
  w_ha <- as.double(joined[["polity_frac"]]) *
    as.double(joined[["cell_area_ha"]])
  sa_cell <- as.double(joined[["stand_frac"]]) * w_ha
  blue_d <- as.double(joined[["blue_consump_mm"]])
  green_d <- as.double(joined[["green_consump_mm"]])
  nir_d <- as.double(joined[["cft_nir_mm"]])

  has_sa_na <- anyNA(sa_cell)
  has_w_na <- anyNA(w_ha)
  agg_dt <- data.table::data.table(
    year = joined[["year"]],
    polity_code = joined[["polity_code"]]
  )
  for (k in keys) {
    data.table::set(agg_dt, j = k, value = joined[[k]])
  }
  data.table::set(agg_dt, j = "..cnwp_sa", value = sa_cell)
  data.table::set(agg_dt, j = "..cnwp_b", value = blue_d * w_ha * 10)
  data.table::set(agg_dt, j = "..cnwp_g", value = green_d * w_ha * 10)
  data.table::set(agg_dt, j = "..cnwp_n", value = nir_d * w_ha * 10)
  data.table::set(agg_dt, j = "..cnwp_nb", value = as.integer(!is.na(blue_d)))
  data.table::set(agg_dt, j = "..cnwp_ng", value = as.integer(!is.na(green_d)))
  data.table::set(agg_dt, j = "..cnwp_nn", value = as.integer(!is.na(nir_d)))
  sd_cols <- c(
    "..cnwp_sa",
    "..cnwp_b",
    "..cnwp_g",
    "..cnwp_n",
    "..cnwp_nb",
    "..cnwp_ng",
    "..cnwp_nn"
  )
  if (has_sa_na) {
    data.table::set(
      agg_dt,
      j = "..cnwp_nsa",
      value = as.integer(is.na(sa_cell))
    )
    sd_cols <- c(sd_cols, "..cnwp_nsa")
  }
  if (has_w_na) {
    data.table::set(
      agg_dt,
      j = "..cnwp_nw",
      value = as.integer(is.na(w_ha))
    )
    sd_cols <- c(sd_cols, "..cnwp_nw")
  }
  grp_cols <- c("year", "polity_code", keys)
  res <- agg_dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = grp_cols,
    .SDcols = sd_cols
  ]
  sa_out <- res[["..cnwp_sa"]]
  if (has_sa_na) {
    sa_out[res[["..cnwp_nsa"]] > 0L] <- NA_real_
  }
  b_out <- res[["..cnwp_b"]]
  b_out[res[["..cnwp_nb"]] == 0L] <- NA_real_
  g_out <- res[["..cnwp_g"]]
  g_out[res[["..cnwp_ng"]] == 0L] <- NA_real_
  n_out <- res[["..cnwp_n"]]
  n_out[res[["..cnwp_nn"]] == 0L] <- NA_real_
  if (has_w_na) {
    w_na_grp <- res[["..cnwp_nw"]] > 0L
    b_out[w_na_grp] <- NA_real_
    g_out[w_na_grp] <- NA_real_
    n_out[w_na_grp] <- NA_real_
  }

  out_list <- list(
    year = res[["year"]],
    polity_code = res[["polity_code"]]
  )
  for (k in keys) {
    out_list[[k]] <- res[[k]]
  }
  out_list[["stand_area_ha"]] <- sa_out
  out_list[["blue_consump_m3"]] <- b_out
  out_list[["green_consump_m3"]] <- g_out
  out_list[["cft_nir_m3"]] <- n_out
  out <- tibble::new_tibble(out_list, nrow = nrow(res))
  .nb_exit_polity(out, entered) |>
    whep_carry_access(grid, cw_in)
}

# A crosswalk on shifted coordinates silently empties the inner join, while an
# all-zero or all-NA polity_frac / cell_area_ha collapses .cwc_volume() to
# literal zero m3 via sum(..., na.rm = TRUE) even on positive depths
# (whep#1034). Checked on distinct grid cells so memory stays O(n_cells).
.cwc_check_polity_join <- function(grid, crosswalk) {
  if (nrow(grid) == 0L) {
    return(invisible(NULL))
  }
  cell_dt <- unique(data.table::data.table(
    lon = as.double(grid[["lon"]]),
    lat = as.double(grid[["lat"]])
  ))
  cw_dt <- data.table::data.table(
    lon = as.double(crosswalk[["lon"]]),
    lat = as.double(crosswalk[["lat"]]),
    polity_frac = crosswalk[["polity_frac"]],
    cell_area_ha = crosswalk[["cell_area_ha"]]
  )
  joined <- cw_dt[
    cell_dt,
    on = c("lon", "lat"),
    allow.cartesian = TRUE
  ]
  cells <- tibble::tibble(
    lon = joined[["lon"]],
    lat = joined[["lat"]],
    polity_frac = joined[["polity_frac"]],
    cell_area_ha = joined[["cell_area_ha"]],
    weight_ha = joined[["polity_frac"]] * joined[["cell_area_ha"]]
  )
  check_inputs_supplied(
    cells,
    c(
      "polity_frac",
      "cell_area_ha",
      polity_area_weight = "weight_ha"
    ),
    details = c(
      i = "No {.field cell_polity} row matched the simulated grid with
           positive {.field polity_frac} and {.field cell_area_ha}, so polity
           consumptive-water volumes would collapse to zero or an empty table.",
      i = "Key {.code data$cell_polity} on the same {.field lon} and
           {.field lat} grid as the per-CFT cubes."
    )
  )
  invisible(NULL)
}
