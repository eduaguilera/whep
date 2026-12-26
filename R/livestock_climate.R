# Per-cell climate zone for the IPCC livestock emission models.
#
# CONFIRMED FACTS (checked in this repo; do not re-derive):
# - CRU TS `tmp` sits on the SAME global 0.5-degree grid the livestock
#   spatializer uses (lon -179.75..179.75, lat -89.75..89.75), so cell centres
#   match `spatialize-country-grid` exactly and no regridding is needed.
# - `.climate_zone_from_mat()` (R/manure_to_soil_coefs.R) already holds the
#   verified IPCC 2006 GL Vol.4 Ch.3 decision-tree cuts (Cool <= 10 degC,
#   Temperate 10-18 degC, Warm > 18 degC) that `climate_mcf` is keyed on. It is
#   called from here, never forked.
# - `climate_mcf` carries three zones (Cool / Temperate / Warm) plus "All".
#   whep does NOT ship the ten-zone IPCC MCF table; do not build against one.
# - Monthly CRU is never materialised: each year is reduced to its annual
#   quantity inside the read loop. Annual MAT is ~67k land cells x 122 years;
#   the monthly table is twelve times that and is the memory cliff.
# - `.cru_annual()` reduces four CRU variables to one annual value per cell.
#   The monthly units were read from the `units` attribute of each variable in
#   cru_ts4.09.1901.2024.<var>.dat.nc, and the reduction follows from them:
#     tmp  "degrees Celsius"  mean of the 12 monthly means -> MAT (degC);
#     pre  "mm/month"         sum of the 12 monthly totals   -> mm per year;
#     pet  "mm/day"           each month's mean daily rate times the days in
#                             that month (leap-aware), then summed -> mm per
#                             year, as `get_soc_climate_drivers()` does monthly;
#     frs  "days"             days of ground frost in the month; the 12 months
#                             are summed -> frost days per year.
#   `frs` is synthetic: CRU derives it from the gridded minimum temperature
#   (global attribute `source` of the frs file), so it is a modelled count,
#   not a station record.

#' Build the per-cell IPCC climate zone from CRU mean annual temperature.
#'
#' @description
#' Reduce CRU TS monthly near-surface temperature to a mean annual temperature
#' (MAT) per 0.5-degree land cell and year, and classify each cell into the
#' IPCC manure-management climate zone (`"Cool"`, `"Temperate"`, `"Warm"`) that
#' [climate_mcf] is keyed on. This is the per-cell replacement for the single
#' hardcoded `"Temperate"` zone the manure CH4 model falls back to when no zone
#' is supplied.
#'
#' CRU TS covers 1901 onwards, so years outside its span cannot be measured.
#' They are not dropped and not silently given a measured year's value: the
#' 30-year climatology at the nearest end of the record is held constant across
#' them and stamped in `method_climate_zone` with its own label (for example
#' `"climatology_1901_1930"`), so a reader can tell a backcast zone from a
#' measured one without reading this code. Holding an early-record climatology
#' constant backwards is an assumption, not an observation.
#'
#' @param years Integer vector of calendar years to return. `NULL` (default)
#'   returns every year the CRU record covers. Years before the record are
#'   backcast and years after it are forward-held, both from the nearest
#'   30-year climatology.
#' @param cru_dir Path to the CRU TS NetCDF directory. Defaults to
#'   `Sys.getenv("WHEP_CRU_DIR")`; aborts when neither is set. Ignored when
#'   `data` is supplied.
#' @param data Optional pre-read tibble of annual means (`lon`, `lat`, `year`,
#'   `mean_annual_temp_c`) used in place of reading CRU, for testing. The years
#'   it carries are treated as the measured record, so the backcast and
#'   forward-hold logic still applies to `years` outside them.
#' @param example If `TRUE`, return a small fixture instead of reading CRU
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with one row per cell and year:
#' - `lon`, `lat`: Cell centre coordinates (0.5-degree grid).
#' - `year`: Calendar year.
#' - `mean_annual_temp_c`: Mean annual near-surface air temperature (degrees
#'   Celsius), the mean of the twelve monthly CRU values.
#' - `climate_zone`: IPCC zone, `"Cool"`, `"Temperate"` or `"Warm"`.
#' - `method_climate_zone`: `"cru_ts_annual"` for a measured year, or
#'   `"climatology_<first>_<last>"` for a held climatology.
#'
#' @source CRU TS (Climatic Research Unit, University of East Anglia; Harris,
#'   Osborn & Jones 2020, Scientific Data,
#'   \doi{10.1038/s41597-020-0453-3}). Zone cuts: IPCC 2006 Guidelines Vol.4
#'   Ch.3, adopted by the 2019 Refinement Vol.4 Ch.10.
#' @export
#'
#' @examples
#' build_cell_climate_zone(example = TRUE)
build_cell_climate_zone <- function(
  years = NULL,
  cru_dir = NULL,
  data = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_cell_climate_zone())
  }
  if (is.null(data)) {
    dir <- .resolve_cru_dir(cru_dir)
    covered <- .cru_covered_years(dir)
    plan <- .climate_year_plan(.resolve_climate_years(years, covered), covered)
    annual <- .cru_annual(dir, plan$read_years, "tmp")
  } else {
    annual <- .check_supplied_mat(data)
    covered <- sort(unique(annual[["year"]]))
    plan <- .climate_year_plan(.resolve_climate_years(years, covered), covered)
    keep <- annual[["year"]] %in% plan$read_years
    if (!all(keep)) {
      annual <- whep_carry_access(annual[keep, , drop = FALSE], annual)
    }
  }
  out <- .clim_assemble_core(annual, plan, stamp_zone = TRUE)
  if (!is.null(data)) {
    return(whep_carry_access(out, data))
  }
  out
}

# Private helpers ----

# Calendar years present on a CRU variable's time axis (`tmp` unless named).
# Metadata only: the file is opened and closed without reading a data slab.
.cru_covered_years <- function(cru_dir, var = "tmp") {
  rlang::check_installed("ncdf4")
  nc <- ncdf4::nc_open(.cru_file(var, cru_dir))
  on.exit(ncdf4::nc_close(nc))
  sort(unique(.cru_time_stamps(nc)$year))
}

# The years to return: everything the record covers when the caller named none.
.resolve_climate_years <- function(years, covered) {
  if (is.null(years)) {
    return(covered)
  }
  if (!is.numeric(years)) {
    cli::cli_abort(
      "{.arg years} must be {.code NULL} or a numeric vector of whole years."
    )
  }
  if (length(years) == 0L) {
    cli::cli_abort("{.arg years} must name at least one year.")
  }
  if (
    any(!is.finite(years)) ||
      any(years != trunc(years)) ||
      any(years < -.Machine$integer.max | years > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "{.arg years} must contain finite whole-number years within integer
       range."
    )
  }
  sort(unique(as.integer(years)))
}

# Split the requested years into measured, backcast and forward-held sets, and
# name the climatology window each held set is taken from. A requested year that
# falls INSIDE the record's span but is absent from it is an interior hole,
# which CRU does not have: that can only mean a truncated or wrong file, so it
# aborts rather than being quietly climatologised.
.climate_year_plan <- function(years, covered) {
  if (length(covered) == 0L) {
    return(list(
      measured = integer(),
      back = integer(),
      forward = integer(),
      back_window = integer(),
      forward_window = integer(),
      read_years = integer()
    ))
  }
  measured <- intersect(years, covered)
  back <- years[years < min(covered)]
  forward <- years[years > max(covered)]
  interior <- setdiff(years, c(measured, back, forward))
  if (length(interior) > 0L) {
    cli::cli_abort(c(
      "The CRU record has no data for {length(interior)} requested
       year{?s} inside its own span: {.val {interior}}.",
      i = "Expected a continuous record over
           {.val {min(covered)}}-{.val {max(covered)}}."
    ))
  }
  back_window <- utils::head(covered, 30L)
  forward_window <- utils::tail(covered, 30L)
  list(
    measured = measured,
    back = back,
    forward = forward,
    back_window = back_window,
    forward_window = forward_window,
    read_years = sort(unique(c(
      measured,
      if (length(back) > 0L) back_window,
      if (length(forward) > 0L) forward_window
    )))
  )
}

# How one CRU variable reduces to a single annual value per cell: the output
# column, the function that collapses the twelve monthly values, and whether
# those values are a daily rate that must first become a monthly total. The
# units behind each entry are stated in the header comment of this file.
.cru_annual_spec <- function(var) {
  switch(
    var,
    tmp = list(column = "mean_annual_temp_c", combine = mean, per_day = FALSE),
    pre = list(column = "annual_precip_mm", combine = sum, per_day = FALSE),
    pet = list(column = "annual_pet_mm", combine = sum, per_day = TRUE),
    frs = list(column = "annual_frost_days", combine = sum, per_day = FALSE)
  )
}

# One CRU variable reduced to an annual value per land cell for each requested
# year, inside the read loop so only one year of monthly slabs is ever in
# memory. The value column is named by `.cru_annual_spec()`, so the four
# variables join on lon, lat and year without suffixes.
.cru_annual <- function(cru_dir, years, var = c("tmp", "pre", "pet", "frs")) {
  var <- rlang::arg_match(var)
  rlang::check_installed("ncdf4")
  nc <- ncdf4::nc_open(.cru_file(var, cru_dir))
  on.exit(ncdf4::nc_close(nc))
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  stamps <- .cru_time_stamps(nc)
  spec <- .cru_annual_spec(var)
  purrr::map(
    years,
    \(yr) .cru_year_annual(nc, var, spec, lon, lat, stamps, yr),
    .progress = length(years) > 5L
  ) |>
    data.table::rbindlist() |>
    data.table::setnames("value", spec$column) |>
    .dt_to_tibble()
}

# One year: read its twelve monthly slabs, reduce them per cell, and keep only
# cells with a complete year. A partial cell would carry a seasonal bias into
# the annual value (and hence into any cut taken on it). A daily rate is
# multiplied by the days of its own month first, so a leap February counts 29.
.cru_year_annual <- function(nc, var, spec, lon, lat, stamps, yr) {
  idx <- which(stamps$year == yr)
  if (length(idx) == 0L) {
    cli::cli_abort(
      "The CRU {.val {var}} file has no time steps for {.val {yr}}."
    )
  }
  months <- purrr::map(
    idx,
    \(ti) .cru_slice_to_long(nc, var, lon, lat, ti, yr, stamps$month[ti])
  )
  m1 <- months[[1L]]
  lon0 <- m1[["lon"]]
  lat0 <- m1[["lat"]]
  n0 <- length(lon0)
  aligned <- length(idx) == 12L && n0 > 0L
  if (aligned) {
    for (k in seq.int(2L, 12L)) {
      mk <- months[[k]]
      if (!identical(mk[["lon"]], lon0) || !identical(mk[["lat"]], lat0)) {
        aligned <- FALSE
        break
      }
    }
  }
  if (aligned) {
    if (spec$per_day) {
      w <- .days_in_month(yr, stamps$month[idx])
      acc <- m1[["value"]] * w[[1L]]
      for (k in seq.int(2L, 12L)) {
        acc <- acc + months[[k]][["value"]] * w[[k]]
      }
    } else if (identical(spec$combine, mean)) {
      acc <- m1[["value"]]
      for (k in seq.int(2L, 12L)) {
        acc <- acc + months[[k]][["value"]]
      }
      mu <- acc / 12
      corr <- m1[["value"]] - mu
      for (k in seq.int(2L, 12L)) {
        corr <- corr + (months[[k]][["value"]] - mu)
      }
      acc <- mu + corr / 12
    } else {
      acc <- m1[["value"]]
      for (k in seq.int(2L, 12L)) {
        acc <- acc + months[[k]][["value"]]
      }
    }
    return(data.table::data.table(
      lon = lon0,
      lat = lat0,
      year = yr,
      value = acc
    ))
  }
  dt <- data.table::rbindlist(months)
  if (spec$per_day) {
    m_days <- .days_in_month(yr, seq_len(12L))
    data.table::set(
      dt,
      j = "value",
      value = dt[["value"]] * m_days[dt[["month"]]]
    )
  }
  out <- if (identical(spec$combine, mean)) {
    dt[, list(value = mean(value), n_months = .N), by = list(lon, lat)]
  } else {
    dt[, list(value = sum(value), n_months = .N), by = list(lon, lat)]
  }
  .drop_partial_cru_years(out, yr)
}

# Drop cells whose year is not complete, saying how many went.
.drop_partial_cru_years <- function(annual, yr) {
  partial <- sum(annual$n_months < 12L)
  if (partial > 0L) {
    cli::cli_warn(
      "Dropping {partial} cell{?s} with fewer than 12 CRU months in {yr}."
    )
  }
  annual[annual$n_months == 12L, ][, list(lon, lat, year = yr, value)]
}

# Stitch the measured years together with the held climatologies. Every column
# other than lon, lat and year is a per-cell annual quantity and is held the
# same way, so the same fill serves temperature, precipitation, PET and frost
# days. `climate_record` says which rows were measured and which were held.
.assemble_cell_climate <- function(annual, plan) {
  .clim_assemble_core(annual, plan, stamp_zone = FALSE)
}

.clim_assemble_core <- function(annual, plan, stamp_zone = FALSE) {
  cand_cols <- setdiff(names(annual), c("lon", "lat", "year", "data_access"))
  val_cols <- cand_cols[vapply(annual[cand_cols], is.numeric, logical(1L))]
  col_order <- if (stamp_zone) {
    c(
      "lon",
      "lat",
      "year",
      "mean_annual_temp_c",
      "climate_zone",
      "method_climate_zone"
    )
  } else {
    c("lon", "lat", "year", val_cols, "climate_record")
  }
  rec_col <- if (stamp_zone) "method_climate_zone" else "climate_record"
  parts <- list()
  if (length(plan$back) > 0L) {
    back_part <- .clim_expand_window(
      annual,
      plan$back_window,
      plan$back,
      val_cols,
      stamp_zone = stamp_zone
    )
    if (nrow(back_part) > 0L) {
      parts[[length(parts) + 1L]] <- back_part
    }
  }
  yr_all <- annual[["year"]]
  keep_m <- yr_all %in% plan$measured
  if (any(keep_m)) {
    all_keep <- all(keep_m)
    meas_names <- if (stamp_zone) {
      c("lon", "lat", "year", "mean_annual_temp_c")
    } else {
      c("lon", "lat", "year", val_cols)
    }
    meas_cols <- lapply(
      stats::setNames(meas_names, meas_names),
      \(nm) if (all_keep) annual[[nm]] else annual[[nm]][keep_m]
    )
    n_m <- length(meas_cols[["year"]])
    if (
      !.clim_is_block_sorted(
        meas_cols[["year"]],
        meas_cols[["lon"]],
        meas_cols[["lat"]]
      )
    ) {
      dt_m <- data.table::as.data.table(meas_cols)
      data.table::setorderv(dt_m, c("year", "lon", "lat"), na.last = TRUE)
      data.table::setDF(dt_m)
      attr(dt_m, ".internal.selfref") <- NULL
      meas_cols <- as.list(dt_m)
    }
    if (stamp_zone) {
      meas_cols[["climate_zone"]] <- .climate_zone_from_mat(
        meas_cols[["mean_annual_temp_c"]]
      )
    }
    meas_cols[[rec_col]] <- rep("cru_ts_annual", n_m)
    parts[[length(parts) + 1L]] <- tibble::new_tibble(meas_cols, nrow = n_m)
  }
  if (length(plan$forward) > 0L) {
    fwd_part <- .clim_expand_window(
      annual,
      plan$forward_window,
      plan$forward,
      val_cols,
      stamp_zone = stamp_zone
    )
    if (nrow(fwd_part) > 0L) {
      parts[[length(parts) + 1L]] <- fwd_part
    }
  }
  if (length(parts) == 0L) {
    empty_cols <- lapply(
      stats::setNames(col_order, col_order),
      function(nm) {
        if (
          nm %in% c("climate_zone", "climate_record", "method_climate_zone")
        ) {
          character(0L)
        } else {
          annual[[nm]][0L]
        }
      }
    )
    return(whep_carry_access(tibble::new_tibble(empty_cols, nrow = 0L), annual))
  }
  if (length(parts) == 1L) {
    p1 <- parts[[1L]]
    out_cols <- lapply(stats::setNames(col_order, col_order), \(nm) p1[[nm]])
    return(whep_carry_access(
      tibble::new_tibble(out_cols, nrow = nrow(p1)),
      annual
    ))
  }
  total_n <- sum(vapply(parts, nrow, integer(1L)))
  out_cols <- lapply(
    stats::setNames(col_order, col_order),
    \(nm) do.call(c, lapply(parts, `[[`, nm))
  )
  # `.climate_year_plan()` guarantees back < measured < forward; verify order
  # in case a caller passed custom overlapping plan vectors.
  need_sort <- FALSE
  if (length(plan$back) > 0L && length(plan$measured) > 0L) {
    need_sort <- need_sort || max(plan$back) >= min(plan$measured)
  }
  if (length(plan$measured) > 0L && length(plan$forward) > 0L) {
    need_sort <- need_sort || max(plan$measured) >= min(plan$forward)
  }
  if (length(plan$back) > 0L && length(plan$forward) > 0L) {
    need_sort <- need_sort || max(plan$back) >= min(plan$forward)
  }
  if (need_sort) {
    dt_all <- data.table::as.data.table(out_cols)
    data.table::setorderv(dt_all, c("year", "lon", "lat"), na.last = TRUE)
    data.table::setDF(dt_all)
    attr(dt_all, ".internal.selfref") <- NULL
    return(whep_carry_access(
      tibble::new_tibble(dt_all, nrow = total_n),
      annual
    ))
  }
  whep_carry_access(tibble::new_tibble(out_cols, nrow = total_n), annual)
}

# Fast O(N) check for regular per-year blocks already sorted by (year, lon, lat).
.clim_is_block_sorted <- function(yr, lon, lat) {
  n <- length(yr)
  if (n <= 1L) {
    return(TRUE)
  }
  if (!isFALSE(is.unsorted(yr))) {
    return(FALSE)
  }
  first_yr <- yr[[1L]]
  n0 <- match(FALSE, yr == first_yr, nomatch = n + 1L) - 1L
  if (n0 <= 0L || (n %% n0) != 0L) {
    return(FALSE)
  }
  n_blk <- n %/% n0
  if (n_blk > 1L) {
    blk_yrs <- yr[seq.int(1L, n, by = n0)]
    if (
      any(diff(blk_yrs) <= 0L) ||
        !identical(yr, rep(blk_yrs, each = n0)) ||
        !identical(lon[seq_len(n - n0)], lon[seq.int(n0 + 1L, n)]) ||
        !identical(lat[seq_len(n - n0)], lat[seq.int(n0 + 1L, n)])
    ) {
      return(FALSE)
    }
  }
  if (n0 == 1L) {
    return(TRUE)
  }
  lon0 <- lon[seq_len(n0)]
  lat0 <- lat[seq_len(n0)]
  if (anyNA(lon0) || anyNA(lat0) || !isFALSE(is.unsorted(lon0))) {
    return(FALSE)
  }
  same_lon <- lon0[-1L] == lon0[-n0]
  !any(same_lon & (lat0[-1L] < lat0[-n0]))
}

# Compute per-(lon, lat) climatology means over `window`, using a fast matrix
# two-pass mean when years share an aligned grid and falling back to data.table
# GForce otherwise.
.clim_window_mean <- function(annual, window, val_cols) {
  yr_all <- annual[["year"]]
  keep <- yr_all %in% window
  n_w <- sum(keep)
  n_win <- length(window)
  if (n_w == 0L) {
    vals <- lapply(
      stats::setNames(val_cols, val_cols),
      \(nm) annual[[nm]][0L]
    )
    return(list(
      lon = annual[["lon"]][0L],
      lat = annual[["lat"]][0L],
      vals = vals
    ))
  }
  all_keep <- n_w == length(yr_all)
  lon_w <- if (all_keep) annual[["lon"]] else annual[["lon"]][keep]
  lat_w <- if (all_keep) annual[["lat"]] else annual[["lat"]][keep]
  yr_w <- if (all_keep) yr_all else yr_all[keep]
  if (n_win > 1L && (n_w %% n_win) == 0L) {
    n0 <- n_w %/% n_win
    blk_yrs <- yr_w[seq.int(1L, n_w, by = n0)]
    aligned <- !anyDuplicated(blk_yrs) &&
      identical(yr_w, rep(blk_yrs, each = n0)) &&
      identical(lon_w[seq_len(n_w - n0)], lon_w[seq.int(n0 + 1L, n_w)]) &&
      identical(lat_w[seq_len(n_w - n0)], lat_w[seq.int(n0 + 1L, n_w)])
    if (aligned) {
      lon0 <- lon_w[seq_len(n0)]
      lat0 <- lat_w[seq_len(n0)]
      if (!anyNA(lon0) && !anyNA(lat0)) {
        dt0 <- data.table::data.table(lon = lon0, lat = lat0, .i = seq_len(n0))
        data.table::setorderv(dt0, c("lon", "lat"), na.last = TRUE)
        no_dup <- n0 == 1L ||
          !any(
            dt0[["lon"]][-1L] == dt0[["lon"]][-n0] &
              dt0[["lat"]][-1L] == dt0[["lat"]][-n0]
          )
        if (no_dup) {
          ord0 <- dt0[[".i"]]
          same_ord <- identical(ord0, seq_len(n0))
          vals <- lapply(
            stats::setNames(val_cols, val_cols),
            function(vc) {
              v_w <- if (all_keep) annual[[vc]] else annual[[vc]][keep]
              mat <- matrix(v_w, nrow = n0, ncol = n_win)
              mu <- rowMeans(mat)
              mu <- mu + rowMeans(mat - mu)
              if (same_ord) mu else mu[ord0]
            }
          )
          return(list(lon = dt0[["lon"]], lat = dt0[["lat"]], vals = vals))
        }
      }
    }
  }
  sub_cols <- c("lon", "lat", val_cols)
  dt <- data.table::as.data.table(
    lapply(
      stats::setNames(sub_cols, sub_cols),
      \(nm) if (all_keep) annual[[nm]] else annual[[nm]][keep]
    )
  )
  clim <- dt[,
    lapply(.SD, mean),
    keyby = list(lon, lat),
    .SDcols = val_cols
  ]
  vals <- lapply(stats::setNames(val_cols, val_cols), \(vc) clim[[vc]])
  list(lon = clim[["lon"]], lat = clim[["lat"]], vals = vals)
}

.clim_expand_window <- function(
  annual,
  window,
  years,
  val_cols,
  stamp_zone = FALSE
) {
  use_cols <- if (stamp_zone) "mean_annual_temp_c" else val_cols
  if (length(window) == 0L || length(years) == 0L) {
    empty_cols <- if (stamp_zone) {
      list(
        lon = annual[["lon"]][0L],
        lat = annual[["lat"]][0L],
        year = annual[["year"]][0L],
        mean_annual_temp_c = annual[["mean_annual_temp_c"]][0L],
        climate_zone = character(0L),
        method_climate_zone = character(0L)
      )
    } else {
      c(
        list(
          lon = annual[["lon"]][0L],
          lat = annual[["lat"]][0L],
          year = annual[["year"]][0L]
        ),
        lapply(stats::setNames(use_cols, use_cols), \(nm) annual[[nm]][0L]),
        list(climate_record = character(0L))
      )
    }
    return(tibble::new_tibble(empty_cols, nrow = 0L))
  }
  label <- paste0("climatology_", min(window), "_", max(window))
  clim <- .clim_window_mean(annual, window, use_cols)
  n_cells <- length(clim$lon)
  yrs_sorted <- sort(years)
  n_yrs <- length(yrs_sorted)
  n_out <- n_cells * n_yrs
  if (stamp_zone) {
    zones_cell <- .climate_zone_from_mat(clim$vals[["mean_annual_temp_c"]])
    out_cols <- list(
      lon = rep(clim$lon, times = n_yrs),
      lat = rep(clim$lat, times = n_yrs),
      year = rep(yrs_sorted, each = n_cells),
      mean_annual_temp_c = rep(
        clim$vals[["mean_annual_temp_c"]],
        times = n_yrs
      ),
      climate_zone = rep(zones_cell, times = n_yrs),
      method_climate_zone = rep(label, n_out)
    )
    return(tibble::new_tibble(out_cols, nrow = n_out))
  }
  out_cols <- vector("list", length(use_cols) + 4L)
  names(out_cols) <- c("lon", "lat", "year", use_cols, "climate_record")
  out_cols[["lon"]] <- rep(clim$lon, times = n_yrs)
  out_cols[["lat"]] <- rep(clim$lat, times = n_yrs)
  out_cols[["year"]] <- rep(yrs_sorted, each = n_cells)
  for (vc in use_cols) {
    out_cols[[vc]] <- rep(clim$vals[[vc]], times = n_yrs)
  }
  out_cols[["climate_record"]] <- rep(label, n_out)
  tibble::new_tibble(out_cols, nrow = n_out)
}

# Validate a caller-supplied annual-mean table before it stands in for CRU.
.check_supplied_mat <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  out <- if (data.table::is.data.table(data)) {
    dt_copy <- data.table::copy(data)
    tibble::new_tibble(
      .subset(dt_copy, seq_along(dt_copy)),
      nrow = nrow(dt_copy)
    )
  } else {
    tibble::as_tibble(data)
  }
  required <- c("lon", "lat", "year", "mean_annual_temp_c")
  missing <- setdiff(required, names(out))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg data} is missing required column{?s}: {.field {missing}}."
    )
  }
  non_num <- required[!vapply(out[required], is.numeric, logical(1L))]
  if (length(non_num) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {non_num}} in {.arg data} must be numeric."
    )
  }
  n_bad_mat <- sum(!is.finite(out[["mean_annual_temp_c"]]))
  if (n_bad_mat > 0L) {
    cli::cli_abort(c(
      "{.arg data} carries {n_bad_mat} missing or non-finite
       {.field mean_annual_temp_c} value{?s}.",
      i = "A missing or non-finite temperature would become an invalid climate
           zone, which the manure CH4 model cannot resolve."
    ))
  }
  bad_coord <- c("lon", "lat")[
    vapply(out[c("lon", "lat")], \(x) any(!is.finite(x)), logical(1L))
  ]
  if (length(bad_coord) > 0L) {
    cli::cli_abort(
      "Column{?s} {.field {bad_coord}} in {.arg data} must contain only
       finite, non-missing coordinates."
    )
  }
  yr_vals <- out[["year"]]
  if (
    any(!is.finite(yr_vals)) ||
      any(yr_vals != trunc(yr_vals)) ||
      any(yr_vals < -.Machine$integer.max | yr_vals > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "Column {.field year} in {.arg data} must contain finite whole-number
       years within integer range."
    )
  }
  if (!is.integer(yr_vals)) {
    out[["year"]] <- as.integer(yr_vals)
  }
  if (nrow(out) > 1L) {
    key_dt <- data.table::data.table(
      lon = out[["lon"]],
      lat = out[["lat"]],
      year = out[["year"]]
    )
    if (anyDuplicated(key_dt) > 0L) {
      cli::cli_abort(
        "{.arg data} contains {sum(duplicated(key_dt))} duplicate
         {.field (lon, lat, year)} key{?s}."
      )
    }
  }
  whep_carry_access(out, data)
}
