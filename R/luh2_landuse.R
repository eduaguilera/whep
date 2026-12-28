# Gridded yearly land-use-class areas for the historical carbon balance, read
# from the LUH2 v2h "states" product (Hurtt et al. 2020 GMD). LUH2 v2h reports
# the FRACTION (0..1) of each grid cell occupied by each of 12 subgrid land-use
# states, natively at 0.25 degrees from 850 CE on. The 12 states are aggregated
# here into the four carbon-balance classes (cropland, grassland, natural,
# urban) and converted to areas via the spherical 0.5-degree cell area; finer
# native cells are area-aggregated to the 0.5-degree grid. The output matches
# the land_use input contract of build_carbon_balance(): (lon, lat, polity_code,
# year, land_use, fraction, area_ha) with lowercase class names.
#
# WHERE states.nc COMES FROM (issue #457, settled 2026-08-04): the reference
# payload is the states asset of Zenodo record 15556812 (LUH2-GCB2022, CC-BY-4.0,
# doi:10.5281/zenodo.15556812), 6,657,587,367 bytes, MD5
# 411ef3d657c3108942954c895f658a17. It is fetched on demand into
# rappdirs::user_cache_dir("whep")/luh2 and verified against that MD5. The
# retired "luh2_v2h_states" SACO pin was a byte-identical mirror of this same
# file (confirmed by MD5), so the pin added a second, unversioned copy with no
# checksum and no stated reason -- see the PR for #457.
#
# luh.umd.edu serves the same bytes at LUH2/LUH2_GCB_2022/states.nc, but its TLS
# chain does not verify (hence the -k workaround in
# inst/scripts/download/download_luh2.R), which is why Zenodo is the source of
# record and where the MD5 comes from.
#
# The reference vintage is LUH2-GCB2022 (source_id
# "UofMD-landState-LUH2-GCB2022", 1173 yearly steps, 850-2022), NOT the base v2h
# release (1166 steps, 850-2015, and a different byte size). Both trees exist in
# the wild and give different results, so the vintage actually read is recorded
# on the output via attach_provenance(), and a local WHEP_LUH2_DIR tree that is
# not the reference vintage warns. .luh2_nc_years() derives the calendar span
# from the file's own time axis, so either vintage reads correctly.

#' Read gridded yearly LUH2 land-use-class fractions and areas.
#'
#' @description
#' Read the LUH2 v2h gridded land-use "states" product and aggregate its 12
#' subgrid states into the four carbon-balance classes (cropland, grassland,
#' natural, urban). Per cell-year-class the `fraction` is the sum of the member
#' states' grid-cell fractions (0..1), LUH2's own share of the **whole** cell.
#' `area_ha` is that class's area inside one polycell: by default the class's
#' share of the cell's LUH2 land, spread over the polycell's own measured land
#' (`area_basis = "polycell_land"`), so the four classes tile the polycell's land
#' exactly and the carbon path uses the same land definition as the nitrogen
#' path. At `resolution = "polity"` the areas are summed to each overlapping
#' polity; a border cell keeps every polity it overlaps.
#'
#' The cell-to-polity assignment is a **static snapshot**, because LUH2 carries
#' no territorial history: a pre-modern year is the snapshot polity's territory
#' holding that year's land-use composition.
#'
#' The states grid comes from a `WHEP_LUH2_DIR` tree when there is one, else the
#' reference LUH2-GCB2022 `states.nc` is downloaded on demand from Zenodo
#' (doi:10.5281/zenodo.15556812, CC-BY-4.0), verified against its published MD5
#' and cached. Whichever is read, the vintage (the NetCDF `source_id`, e.g.
#' `"UofMD-landState-LUH2-GCB2022"`) is recorded on the result with
#' [attach_provenance()], and a local tree that is not the reference vintage
#' warns: the base v2h release and the annual Global Carbon Budget variants cover
#' different years and do not agree.
#'
#' @param resolution `"grid"` (default, per cell and class) or `"polity"`
#'   (aggregated to `polity_code` per year and class).
#' @param area_basis Which land definition the class areas are measured on:
#'   `"polycell_land"` (default) spreads each class's share of the cell's LUH2
#'   land over the polycell's measured `land_area_ha`; `"luh2_fraction"` keeps
#'   LUH2's own land total (`fraction` times the spherical cell area) and splits
#'   it between the polycells of a cell by their share of the cell's land. Both
#'   partition the cell identically and differ only in the total spread
#'   (~12.78 Gha against ~12.99 Gha globally). The choice is recorded in the
#'   `method_land_area` output column.
#' @param years Optional integer vector of calendar years to keep. `NULL` keeps
#'   every year present in the source.
#' @param states_source Which states source to read: `"auto"` (default, a
#'   `WHEP_LUH2_DIR` tree when present, else the Zenodo download), `"local"`
#'   (`WHEP_LUH2_DIR` only, an error without it) or `"zenodo"` (the
#'   checksum-verified reference vintage only, ignoring any local tree). Recorded
#'   in the provenance record's `input_origin`.
#' @param beyond_horizon Policy when `years` requests calendar years past the
#'   last year present in the LUH2 archive (`2022` for reference LUH2-GCB2022):
#'   `"error"` (default) aborts with a `whep_luh2_horizon` error naming the
#'   requested years and archive range; `"hold_last"` reuses the last available
#'   slice, emits a `whep_luh2_horizon_held` warning naming the held years,
#'   stamps `method_luh2 = "luh2_held"` on held rows, and records the held
#'   years in `attr(result, "held_years")` and (for NetCDF reads) in
#'   [get_provenance()]. Years preceding the archive start (`850`) always abort.
#' @param data Named list of pre-loaded inputs bypassing the readers: `states`
#'   (raw per-cell-year-state fractions with `lon`, `lat`, `year`, `land_use`,
#'   `fraction`) and `country_grid`, the polycell support resolved to one row
#'   per cell and `polity_code` (columns `lon`, `lat`, `polity_code`,
#'   `cell_area_frac` and, for `area_basis = "polycell_land"`, `land_area_ha`).
#'   Each falls back to its reader when absent. A support carrying more than one
#'   row per cell and territory, or an `NA` key, is refused rather than folded
#'   (DA-23).
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#' @return A tibble with columns `lon`, `lat`, `polity_code`, `year`,
#'   `land_use`, `fraction`, `area_ha`, `method_land_area` and `method_luh2`
#'   (`"luh2"` for in-horizon years, `"luh2_held"` for years held past the
#'   archive end under `beyond_horizon = "hold_last"`) at `"grid"` resolution;
#'   at `"polity"` resolution `lon` and `lat` are dropped and `area_ha` is
#'   summed per `(polity_code, year, land_use)`. `fraction` stays LUH2's share
#'   of the whole cell and is repeated on every polycell of that cell, so under
#'   `"polycell_land"` it is a source datum rather than a factor `area_ha` can
#'   be recovered from. Both resolutions carry the polity columns below,
#'   resolved from the territorial key the support assigns and the row's
#'   `year`; the cell-to-area assignment itself is a static snapshot, which is
#'   what LUH2 has, so a pre-modern year is the snapshot cell's area read at
#'   that year. Any held years are recorded on `attr(result, "held_years")`
#'   (`integer(0)` when none were held). When the states grid was read from a
#'   NetCDF, a provenance record naming the vintage and held years is attached;
#'   read it back with [get_provenance()].
#' @inheritSection whep_polity_columns Polity columns
#' @source LUH2 v2h, Hurtt, G. C. et al. (2020). Harmonization of global land
#'   use change and management for the period 850-2100 (LUH2) for CMIP6.
#'   Geoscientific Model Development 13, 5425-5464. \doi{10.5194/gmd-13-5425-2020}.
#'   The reference payload is the Global Carbon Budget vintage of that release:
#'   Chini, L. et al. (2021). Land-use harmonization datasets for annual global
#'   carbon budgets. Earth System Science Data 13, 4175-4189.
#'   \doi{10.5194/essd-13-4175-2021}. Data: LUH2-GCB2022,
#'   \doi{10.5281/zenodo.15556812} (CC-BY-4.0).
#' @export
#' @examples
#' read_luh2_landuse(example = TRUE)
read_luh2_landuse <- function(
  resolution = c("grid", "polity"),
  years = NULL,
  states_source = c("auto", "local", "zenodo"),
  area_basis = c("polycell_land", "luh2_fraction"),
  beyond_horizon = c("error", "hold_last"),
  data = NULL,
  example = FALSE
) {
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  if (isTRUE(example)) {
    out <- dplyr::mutate(.example_luh2_landuse(), method_luh2 = "luh2")
    attr(out, "held_years") <- integer(0L)
    return(out)
  }
  resolution <- rlang::arg_match(resolution)
  states_source <- rlang::arg_match(states_source)
  area_basis <- rlang::arg_match(area_basis)
  if (!is.null(data) && (!is.list(data) || is.data.frame(data))) {
    cli::cli_abort("{.arg data} must be {.code NULL} or a named list.")
  }
  data <- data %||% list()
  if (!is.null(data$states)) {
    states <- .luh2_resolve_states_years(data$states, years, beyond_horizon)
  } else {
    rlang::check_installed("ncdf4", "to read the LUH2 states NetCDF.")
    states <- if (beyond_horizon == "error") {
      .luh2_read_states_source(
        years = years,
        states_source = states_source
      )
    } else {
      .luh2_read_states_source(
        years = years,
        states_source = states_source,
        beyond_horizon = beyond_horizon
      )
    }
  }
  prov <- get_provenance(states)
  held_years <- as.integer(attr(states, "held_years") %||% integer(0L))
  country_grid <- data$country_grid %||%
    .sci_read_country_grid(geographic_key = "polity")

  grid <- .luh2_map_classes(states)
  grid$area_ha <- grid$fraction * .app_cell_area_ha_lat(grid$lat)

  # attach_provenance() and held_years go last: .add_reporting_polity_columns()
  # reshapes the table, and attributes set before it would not survive.
  out <- .luh2_to_polity(
    grid,
    country_grid,
    resolution,
    area_basis,
    held_years
  ) |>
    .add_reporting_polity_columns() |>
    whep_carry_access(states, country_grid)
  attr(out, "held_years") <- held_years
  attach_provenance(out, prov)
}

# Aggregate the 12 LUH2 states into the four lowercase carbon-balance classes,
# summing member-state fractions per (cell, year, class).
.luh2_map_classes <- function(states) {
  .luh2_check_df(
    states,
    c("lon", "lat", "year", "land_use", "fraction"),
    "states"
  )
  .luh2_check_coords(states, "states")
  .luh2_validate_years(states[["year"]], arg = "states$year")
  classes <- .luh2_class_lookup()
  lu <- states[["land_use"]]
  unknown <- setdiff(unique(lu), classes$state)
  if (length(unknown) > 0L) {
    cli::cli_warn("Unmapped LUH2 state{?s} dropped: {unknown}.")
  }
  cls_idx <- match(lu, classes$state)
  keep <- !is.na(cls_idx)
  if (!any(keep)) {
    return(whep_carry_access(
      tibble::new_tibble(
        list(
          lon = states[["lon"]][0L],
          lat = states[["lat"]][0L],
          year = states[["year"]][0L],
          land_use = character(0L),
          fraction = states[["fraction"]][0L]
        ),
        nrow = 0L
      ),
      states
    ))
  }
  lon_k <- if (all(keep)) states[["lon"]] else states[["lon"]][keep]
  lat_k <- if (all(keep)) states[["lat"]] else states[["lat"]][keep]
  year_k <- if (all(keep)) states[["year"]] else states[["year"]][keep]
  lu_k <- if (all(keep)) lu else lu[keep]
  frac_k <- if (all(keep)) states[["fraction"]] else states[["fraction"]][keep]
  .luh2_check_nonneg_finite(frac_k, "fraction", "states")
  key_tbl <- tibble::new_tibble(
    list(
      lon = as.double(lon_k),
      lat = as.double(lat_k),
      year = as.integer(year_k),
      land_use = as.character(lu_k)
    ),
    nrow = length(lon_k)
  )
  if (vctrs::vec_duplicate_any(key_tbl)) {
    cli::cli_abort(
      "{.arg states} must hold at most one row per (lon, lat, year, land_use).",
      class = "whep_luh2_duplicate_states"
    )
  }
  dt <- data.table::setDT(list(
    lon = lon_k,
    lat = lat_k,
    year = year_k,
    land_use = classes$class[if (all(keep)) cls_idx else cls_idx[keep]],
    fraction = frac_k
  ))
  agg <- dt[,
    list(fraction = sum(fraction, na.rm = TRUE)),
    by = c("lon", "lat", "year", "land_use")
  ]
  whep_carry_access(.app_dt_to_tibble(agg), states)
}

# The LUH2 v2h state -> carbon-balance class lookup (Hurtt et al. 2020).
.luh2_class_lookup <- function() {
  tibble::tribble(
    ~state, ~class,
    "c3ann", "cropland",
    "c4ann", "cropland",
    "c3per", "cropland",
    "c4per", "cropland",
    "c3nfx", "cropland",
    "pastr", "grassland",
    "range", "grassland",
    "primf", "natural",
    "secdf", "natural",
    "primn", "natural",
    "secdn", "natural",
    "urban", "urban"
  )
}

# Assign each cell to its overlapping polities via the support table and, for
# resolution "polity", sum area_ha to (polity_code, year, land_use). A border
# cell keeps every polity it overlaps.
.luh2_to_polity <- function(
  grid,
  country_grid,
  resolution,
  area_basis,
  held_years = integer(0L)
) {
  if (!is.data.frame(country_grid)) {
    cli::cli_abort("{.arg country_grid} must be a data frame.")
  }
  cg_in <- country_grid
  if (data.table::is.data.table(country_grid)) {
    country_grid <- .app_dt_to_tibble(country_grid)
  }
  if (
    !rlang::has_name(country_grid, "polity_code") &&
      rlang::has_name(country_grid, "reporting_polity_code")
  ) {
    country_grid <- .ensure_polity_key(
      country_grid,
      year_col = NULL,
      area_col = NULL
    )
  }
  .check_columns(country_grid, "polity_code", "country_grid")
  cg <- .normalize_carbon_support(country_grid)
  .luh2_check_coords(cg, "country_grid")
  .luh2_check_coords(grid, "grid")
  if (vctrs::vec_duplicate_any(cg[c("lon", "lat", "polity_code")])) {
    cli::cli_abort(
      "{.arg country_grid} must hold one row per cell and {.field polity_code}.",
      class = "whep_polity_grid_duplicate"
    )
  }
  joined <- .luh2_class_areas(grid, cg, area_basis)

  out <- if (resolution == "grid") {
    n_out <- nrow(joined)
    m_luh2 <- if (length(held_years) == 0L) {
      rep.int("luh2", n_out)
    } else {
      data.table::fifelse(joined[["year"]] %in% held_years, "luh2_held", "luh2")
    }
    tibble::new_tibble(
      list(
        lon = joined[["lon"]],
        lat = joined[["lat"]],
        polity_code = joined[["polity_code"]],
        year = joined[["year"]],
        land_use = joined[["land_use"]],
        fraction = joined[["fraction"]],
        area_ha = joined[["area_ha"]],
        method_land_area = rep.int(area_basis, n_out),
        method_luh2 = m_luh2
      ),
      nrow = n_out
    )
  } else {
    agg <- joined[,
      list(area_ha = sum(area_ha, na.rm = TRUE)),
      by = c("polity_code", "year", "land_use")
    ]
    n_out <- nrow(agg)
    m_luh2 <- if (length(held_years) == 0L) {
      rep.int("luh2", n_out)
    } else {
      data.table::fifelse(agg[["year"]] %in% held_years, "luh2_held", "luh2")
    }
    tibble::new_tibble(
      list(
        polity_code = agg[["polity_code"]],
        year = agg[["year"]],
        land_use = agg[["land_use"]],
        area_ha = agg[["area_ha"]],
        method_land_area = rep.int(area_basis, n_out),
        method_luh2 = m_luh2
      ),
      nrow = n_out
    )
  }
  whep_carry_access(out, grid, cg_in)
}

# Dispatch the class area onto the chosen land definition. The two bases split
# the SAME cell between the same polities and differ only in the total they
# spread: LUH2's own land (~12.99 Gha) or the support's measured land
# (~12.78 Gha).
.luh2_class_areas <- function(grid, cg, area_basis) {
  if (area_basis == "polycell_land") {
    return(.luh2_areas_polycell_land(grid, cg))
  }
  .luh2_areas_luh2_fraction(grid, cg)
}

# DA-26. The class keeps its share of the cell's LUH2 land and that share is
# spread over the polycell's own measured land, so cropland, grassland, natural
# and urban tile the polycell's land exactly and the carbon path lands on the
# same land definition as the nitrogen path.
#
# A cell whose LUH2 states carry no land at all has no composition to rescale;
# its polycell land is emitted as zero class area rather than being handed an
# invented composition, and the magnitude is reported.
.luh2_areas_polycell_land <- function(grid, cg) {
  .check_columns(cg, "land_area_ha", "country_grid")
  .luh2_check_nonneg_finite(
    cg[["land_area_ha"]],
    "land_area_ha",
    "country_grid"
  )
  dt <- data.table::setDT(list(
    lon = as.double(grid[["lon"]]),
    lat = as.double(grid[["lat"]]),
    year = grid[["year"]],
    land_use = grid[["land_use"]],
    fraction = grid[["fraction"]],
    area_ha = grid[["area_ha"]]
  ))
  tot <- dt[,
    list(luh2_land_ha = sum(area_ha, na.rm = TRUE)),
    by = c("lon", "lat", "year")
  ]
  shares <- tot[dt, on = c("lon", "lat", "year")]
  luh2_land <- shares[["luh2_land_ha"]]
  class_share <- data.table::fifelse(
    luh2_land > 0,
    shares[["area_ha"]] / luh2_land,
    0
  )
  data.table::set(shares, j = "class_share", value = class_share)
  cg_sub <- data.table::setDT(list(
    lon = as.double(cg[["lon"]]),
    lat = as.double(cg[["lat"]]),
    polity_code = cg[["polity_code"]],
    land_area_ha = cg[["land_area_ha"]]
  ))
  out <- cg_sub[
    shares,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  data.table::set(
    out,
    j = "area_ha",
    value = out[["class_share"]] * out[["land_area_ha"]]
  )
  .luh2_warn_composition_gap(tot, cg_sub)
  out
}

# The transitional basis: LUH2's own land total, split between the polycells of
# a cell by their share of that cell's land. Reproduces the pre-DA-26 arithmetic
# exactly on a support whose `cell_area_frac` is the crosswalk's, so the two
# bases isolate the area change from the crosswalk change.
.luh2_areas_luh2_fraction <- function(grid, cg) {
  dt <- data.table::setDT(list(
    lon = as.double(grid[["lon"]]),
    lat = as.double(grid[["lat"]]),
    year = grid[["year"]],
    land_use = grid[["land_use"]],
    fraction = grid[["fraction"]],
    area_ha = grid[["area_ha"]]
  ))
  cg_sub <- data.table::setDT(list(
    lon = as.double(cg[["lon"]]),
    lat = as.double(cg[["lat"]]),
    polity_code = cg[["polity_code"]],
    cell_area_frac = cg[["cell_area_frac"]]
  ))
  out <- cg_sub[
    dt,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  data.table::set(
    out,
    j = "area_ha",
    value = out[["area_ha"]] * out[["cell_area_frac"]]
  )
  out
}

# Polycell land the LUH2 states describe no composition for. Reported per year,
# never renormalised away: it is land the carbon balance cannot model, not land
# that does not exist. Counts both cells present in LUH2 with zero LUH2 land and
# support cells absent from LUH2 (which the inner join drops).
.luh2_warn_composition_gap <- function(tot, cg_sub) {
  by_yr <- .luh2_composition_gap_by_year(tot, cg_sub)
  if (is.null(by_yr)) {
    return(invisible(NULL))
  }
  keep <- (by_yr[["n_zero"]] + by_yr[["n_absent"]]) > 0L
  if (!any(keep)) {
    return(invisible(NULL))
  }
  by_yr <- by_yr[keep, , drop = FALSE]
  n_gap_rows <- sum(by_yr[["n_zero"]] + by_yr[["n_absent"]])
  n_gap_years <- nrow(by_yr)
  gap_yr <- by_yr[["year"]][[1L]]
  mean_mha <- round(mean(by_yr[["land_area_ha"]]) / 1e6, 2)
  n_zero <- sum(by_yr[["n_zero"]])
  n_absent <- sum(by_yr[["n_absent"]])

  headline <- if (n_gap_years == 1L) {
    "{n_gap_rows} polycell-year{?s} ({mean_mha} Mha in {gap_yr})
     hold land the LUH2 states give no land-use composition for."
  } else {
    "{n_gap_rows} polycell-year{?s} across {n_gap_years} years
     ({mean_mha} Mha/yr mean) hold land the LUH2 states give no land-use
     composition for."
  }
  detail <- if (n_zero > 0L && n_absent > 0L) {
    "{n_zero} with zero LUH2 land (class areas are zero) and {n_absent} absent
     from LUH2 states (omitted from output); the land is not redistributed to
     the classes LUH2 does describe."
  } else if (n_absent > 0L) {
    "Absent from LUH2 states (omitted from output); the land is not
     redistributed to the classes LUH2 does describe."
  } else {
    "Their class areas are zero; the land is not redistributed to the
     classes LUH2 does describe."
  }
  cli::cli_warn(
    c("!" = headline, i = detail),
    class = "whep_luh2_composition_gap"
  )
}

# Per-year breakdown of positive-land support polycells lacking LUH2 land-use
# composition, partitioning cells with zero LUH2 land from cells absent from
# LUH2 in that year without constructing the full support x years Cartesian grid.
.luh2_composition_gap_by_year <- function(tot, cg_sub) {
  years <- sort(unique(tot[["year"]]))
  n_years <- length(years)
  if (n_years == 0L) {
    return(NULL)
  }
  pos_cg <- cg_sub[cg_sub[["land_area_ha"]] > 0]
  if (nrow(pos_cg) == 0L) {
    return(NULL)
  }
  cg_cells <- pos_cg[,
    list(n_poly = .N, land_area_ha = sum(land_area_ha)),
    by = c("lon", "lat")
  ]
  zero_tot <- tot[!(tot[["luh2_land_ha"]] > 0), list(lon, lat, year)]
  zero_dt <- if (nrow(zero_tot) > 0L) {
    cg_cells[zero_tot, on = c("lon", "lat"), nomatch = NULL]
  } else {
    NULL
  }
  present_n <- tot[, list(n_yr = .N), by = c("lon", "lat")]
  always_abs <- cg_cells[!present_n, on = c("lon", "lat")]
  part_dt <- .luh2_partial_absent_gap(cg_cells, present_n, tot, years)

  by_yr <- tibble::new_tibble(
    list(
      year = years,
      n_zero = integer(n_years),
      n_absent = rep.int(as.integer(sum(always_abs[["n_poly"]])), n_years),
      land_area_ha = rep.int(
        as.double(sum(always_abs[["land_area_ha"]])),
        n_years
      )
    ),
    nrow = n_years
  )
  by_yr <- .luh2_accumulate_gap_year(by_yr, zero_dt, "n_zero")
  .luh2_accumulate_gap_year(by_yr, part_dt, "n_absent")
}

.luh2_partial_absent_gap <- function(cg_cells, present_n, tot, years) {
  partial_keys <- present_n[present_n[["n_yr"]] < length(years), list(lon, lat)]
  if (nrow(partial_keys) == 0L) {
    return(NULL)
  }
  part_cells <- cg_cells[partial_keys, on = c("lon", "lat"), nomatch = NULL]
  if (nrow(part_cells) == 0L) {
    return(NULL)
  }
  grid_idx <- data.table::CJ(idx = seq_len(nrow(part_cells)), year = years)
  idx_v <- grid_idx[["idx"]]
  expanded <- data.table::setDT(list(
    lon = part_cells[["lon"]][idx_v],
    lat = part_cells[["lat"]][idx_v],
    year = grid_idx[["year"]],
    n_poly = part_cells[["n_poly"]][idx_v],
    land_area_ha = part_cells[["land_area_ha"]][idx_v]
  ))
  expanded[!tot[, list(lon, lat, year)], on = c("lon", "lat", "year")]
}

.luh2_accumulate_gap_year <- function(by_yr, dt, count_col) {
  if (is.null(dt) || nrow(dt) == 0L) {
    return(by_yr)
  }
  idx <- match(dt[["year"]], by_yr[["year"]])
  agg <- rowsum(
    cbind(as.double(dt[["n_poly"]]), dt[["land_area_ha"]]),
    idx,
    reorder = FALSE
  )
  pos <- as.integer(rownames(agg))
  by_yr[[count_col]][pos] <- by_yr[[count_col]][pos] + as.integer(agg[, 1L])
  by_yr[["land_area_ha"]][pos] <- by_yr[["land_area_ha"]][pos] + agg[, 2L]
  by_yr
}

# -- States source dispatch ---------------------------------------------------

# Choose the states source. "auto" prefers a local WHEP_LUH2_DIR tree, because a
# local file costs nothing and its vintage is identified from the NetCDF's own
# source_id, then falls back to the Zenodo cache. "zenodo" ignores the local tree
# and insists on the checksum-verified reference vintage, which is the lever for
# a reproducible run; "local" insists on the local tree and aborts without one.
.luh2_read_states_source <- function(
  years = NULL,
  states_source = c("auto", "local", "zenodo"),
  beyond_horizon = c("error", "hold_last")
) {
  states_source <- rlang::arg_match(states_source)
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  local_nc <- if (states_source == "zenodo") NULL else .luh2_local_states_nc()
  if (!is.null(local_nc)) {
    return(.luh2_read_states_nc(
      local_nc,
      years = years,
      origin = "local",
      beyond_horizon = beyond_horizon
    ))
  }
  if (states_source == "local") {
    cli::cli_abort(c(
      "No local LUH2 states tree is available.",
      i = "Set {.envvar WHEP_LUH2_DIR} to a directory holding
           {.file states.nc}, or use {.code states_source = \"zenodo\"}."
    ))
  }
  .luh2_read_states_nc(
    .luh2_zenodo_states(),
    years = years,
    origin = "zenodo",
    beyond_horizon = beyond_horizon
  )
}

# WHEP_LUH2_DIR/states.nc when it exists, else NULL. An unset variable must not
# resolve to a bare "states.nc" in the working directory.
.luh2_local_states_nc <- function() {
  states_dir <- .luh2_states_dir()
  if (!.has_path(states_dir)) {
    return(NULL)
  }
  nc_path <- file.path(states_dir, "states.nc")
  if (file.exists(nc_path) && !dir.exists(nc_path)) nc_path else NULL
}

.luh2_states_dir <- function() {
  .resolve_whep_path(NULL, "WHEP_LUH2_DIR", required = FALSE) %||% ""
}

# -- states.nc reader (pin payload and local fallback alike) ------------------

# Read the 12 LUH2 v2h state fractions for the requested years from a states.nc
# and area-aggregate the 0.25-degree native grid to the 0.5-degree carbon grid.
# Returns long (lon, lat, year, land_use, fraction) on the 0.5-degree cell
# centres, carrying the vintage record. LUH2 v2h time index 1 = year 850 CE.
.luh2_read_states_nc <- function(
  nc_path,
  years = NULL,
  origin = "local",
  beyond_horizon = c("error", "hold_last")
) {
  rlang::check_installed("ncdf4", "to read the LUH2 states NetCDF.")
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  provenance <- .luh2_states_provenance(nc_path, origin)
  vintage <- provenance$input_source_id
  span <- paste(
    provenance$input_first_year,
    provenance$input_last_year,
    sep = "-"
  )
  cli::cli_alert_info("LUH2 v2h states ({origin}): {.val {vintage}}, {span}.")
  .luh2_warn_off_vintage(provenance)
  avail_years <- seq.int(
    provenance$input_first_year,
    provenance$input_last_year
  )
  plan <- .luh2_plan_years(years, avail_years, beyond_horizon)
  if (length(plan$req_years) == 0L) {
    out <- .luh2_empty_states()
  } else {
    unique_src <- unique(plan$src_years)
    cache <- rlang::set_names(
      lapply(unique_src, \(yr) .luh2_read_states_nc_year(nc_path, yr)),
      as.character(unique_src)
    )
    layers <- purrr::map2(plan$req_years, plan$src_years, \(req_yr, src_yr) {
      layer <- cache[[as.character(src_yr)]]
      layer$year <- rep.int(as.integer(req_yr), nrow(layer))
      layer
    })
    out <- .app_dt_to_tibble(data.table::rbindlist(layers))
  }
  provenance$beyond_horizon <- beyond_horizon
  provenance$held_years <- list(plan$held_years)
  attr(out, "held_years") <- plan$held_years
  attach_provenance(out, provenance)
}

# Record which LUH2 product a states.nc actually is, in the record_provenance()
# column shape so get_provenance() reads the same either way. The base v2h
# release (850-2015) and the annual Global Carbon Budget variants (850-2022 for
# GCB2022) are different products that reproduce different residual statistics,
# so a result must carry the one that produced it instead of citing the base
# release by assumption. `input_version` names the Zenodo record only for the
# checksum-verified download; a local tree is identified by its own source_id.
.luh2_states_provenance <- function(nc_path, origin) {
  years <- .luh2_nc_years(nc_path)
  tibble::tibble(
    recorded_at = Sys.time(),
    whep_version = as.character(utils::packageVersion("whep")),
    r_version = as.character(getRversion()),
    input_alias = "luh2_states",
    input_version = if (origin == "zenodo") {
      .luh2_states_doi()
    } else {
      NA_character_
    },
    input_origin = origin,
    input_source_id = .luh2_nc_source_id(nc_path),
    input_first_year = min(years),
    input_last_year = max(years)
  )
}

.luh2_states_doi <- function() "10.5281/zenodo.15556812"

# Warn when a local tree is not the reference vintage. Not an error: pointing
# WHEP_LUH2_DIR at the base v2h release is a legitimate choice, it just has to be
# a visible one, since that is the substitution issue #457 could not detect.
.luh2_warn_off_vintage <- function(provenance) {
  if (provenance$input_origin != "local") {
    return(invisible(NULL))
  }
  found <- provenance$input_source_id
  reference <- .luh2_reference_source_id()
  if (identical(found, reference)) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "{.envvar WHEP_LUH2_DIR} holds {.val {found}}, not the reference vintage
     {.val {reference}}.",
    i = "Results are not comparable across vintages. Use
         {.code states_source = \"zenodo\"} for the verified reference."
  ))
}

# The LUH2 vintage a states.nc declares in its CF global attributes. The
# CMIP6-style releases carry "source_id" ("UofMD-landState-LUH2-GCB2022"); older
# trees only set "dataset_version_number" or "source".
.luh2_nc_source_id <- function(nc_path) {
  rlang::check_installed("ncdf4", "to read LUH2 NetCDF metadata.")
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc))
  named <- ncdf4::ncatt_get(nc, 0)[
    c("source_id", "dataset_version_number", "source")
  ]
  found <- purrr::detect(
    named,
    \(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  )
  found %||% NA_character_
}

# Full calendar-year sequence the states.nc covers. LUH2 v2h time index 1 =
# year 850 CE, so the series spans 850 .. 850 + time_len - 1 (2015 for the base
# v2h release, 2022 for the pinned GCB2022 vintage). Derived from time_len, not
# a hardcoded end year, so every vintage reads correctly.
.luh2_nc_years <- function(nc_path) {
  n <- .luh2_validate_time_len(.luh2_time_len_nc(nc_path))
  850L + seq_len(n) - 1L
}

# Read one year's 12 states from states.nc and aggregate to 0.5 degrees.
.luh2_read_states_nc_year <- function(
  nc_path,
  year,
  beyond_horizon = c("error", "hold_last")
) {
  rlang::check_installed("ncdf4", "to read the LUH2 states NetCDF.")
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  vars <- .luh2_class_lookup()$state
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc))
  missing_dims <- setdiff(c("lon", "lat", "time"), names(nc$dim))
  if (length(missing_dims) > 0L) {
    cli::cli_abort(
      "Missing LUH2 NetCDF {cli::qty(missing_dims)}dimension{?s} in
       {.file {nc_path}}: {.val {missing_dims}}."
    )
  }
  missing_vars <- setdiff(vars, names(nc$var))
  if (length(missing_vars) > 0L) {
    cli::cli_abort(
      "Missing LUH2 state {cli::qty(missing_vars)}variable{?s} in
       {.file {nc_path}}: {.val {missing_vars}}."
    )
  }
  lat <- ncdf4::ncvar_get(nc, "lat")
  time_idx <- .luh2_clamped_time_idx(
    nc_path,
    year,
    beyond_horizon = beyond_horizon,
    time_len = nc$dim$time$len
  )
  lon <- ncdf4::ncvar_get(nc, "lon")
  long <- data.table::rbindlist(lapply(vars, \(v) {
    .luh2_slice_to_cells(
      ncdf4::ncvar_get(
        nc,
        v,
        start = c(1L, 1L, time_idx),
        count = c(-1L, -1L, 1L)
      ),
      lon,
      lat,
      v
    )
  }))
  .luh2_aggregate_half_degree(long, year)
}

# Turn a native [lon, lat] fraction slice into a long table of native cells,
# dropping NA (ocean) fractions, tagged with the state name. Ocean sub-cells
# carry no cropland and must contribute 0 to the aggregate: dropping them here
# is corrected by dividing by the FULL 0.5-degree cell area downstream (not by
# the summed weights of the present sub-cells only).
.luh2_slice_to_cells <- function(vals, lon, lat, state) {
  if (
    !is.character(state) ||
      length(state) != 1L ||
      is.na(state) ||
      !nzchar(state)
  ) {
    cli::cli_abort("{.arg state} must be a single non-empty character string.")
  }
  if (!is.numeric(lon) || any(!is.finite(lon))) {
    cli::cli_abort("{.arg lon} must be finite numeric.")
  }
  if (!is.numeric(lat) || any(!is.finite(lat)) || any(lat < -90 | lat > 90)) {
    cli::cli_abort("{.arg lat} must be finite numeric in [-90, 90].")
  }
  # vals is the [lon, lat] slice from ncvar_get: as.vector() runs lon fastest.
  v <- as.vector(vals)
  expected_len <- as.double(length(lon)) * as.double(length(lat))
  if (length(v) != expected_len) {
    cli::cli_abort(
      "Slice dimension mismatch: {.arg vals} has length {length(v)}, expected {expected_len}."
    )
  }
  keep <- which(!is.na(v))
  n_keep <- length(keep)
  if (n_keep == 0L) {
    return(tibble::new_tibble(
      list(
        lat = lat[0L],
        lon = lon[0L],
        fraction = v[0L],
        land_use = character(0L)
      ),
      nrow = 0L
    ))
  }
  vals_keep <- v[keep]
  .luh2_check_nonneg_finite(vals_keep, "fraction", "vals")
  n_lon <- length(lon)
  lon_i <- ((keep - 1L) %% n_lon) + 1L
  lat_i <- ((keep - 1L) %/% n_lon) + 1L
  tibble::new_tibble(
    list(
      lat = lat[lat_i],
      lon = lon[lon_i],
      fraction = vals_keep,
      land_use = rep.int(state, n_keep)
    ),
    nrow = n_keep
  )
}

# Area-aggregate native 0.25-degree fractions to the 0.5-degree carbon grid.
# Per (0.5-cell, state) the aggregated fraction is the native-area-weighted
# cropland/grass/etc. area summed over the member native sub-cells divided by
# the FULL 0.5-degree cell area, so ocean (dropped-NA) sub-cells contribute 0.
# This conserves the native land area exactly.
.luh2_aggregate_half_degree <- function(long, year) {
  .luh2_check_df(long, c("lon", "lat", "land_use", "fraction"), "long")
  year <- .luh2_validate_years(year, arg = "year", scalar = TRUE)
  if (nrow(long) == 0L) {
    return(whep_carry_access(.luh2_empty_states(), long))
  }
  .luh2_check_coords(long, "long")
  .luh2_check_nonneg_finite(long[["fraction"]], "fraction", "long")
  lon_v <- long[["lon"]]
  lat_v <- long[["lat"]]
  native_area <- .app_cell_area_ha_lat(lat_v, step_deg = 0.25)
  dt <- data.table::setDT(list(
    lon = floor((lon_v + 180) / 0.5) * 0.5 - 180 + 0.25,
    lat = floor((lat_v + 90) / 0.5) * 0.5 - 90 + 0.25,
    land_use = long[["land_use"]],
    area_ha = long[["fraction"]] * native_area
  ))
  agg <- dt[,
    list(area_ha = sum(area_ha)),
    by = c("lon", "lat", "land_use")
  ]
  n_out <- nrow(agg)
  agg_lat <- agg[["lat"]]
  out <- tibble::new_tibble(
    list(
      lon = agg[["lon"]],
      lat = agg_lat,
      year = rep.int(year, n_out),
      land_use = agg[["land_use"]],
      fraction = agg[["area_ha"]] / .app_cell_area_ha_lat(agg_lat)
    ),
    nrow = n_out
  )
  whep_carry_access(out, long)
}

.luh2_time_len_nc <- function(nc_path) {
  rlang::check_installed("ncdf4", "to inspect LUH2 NetCDF time length.")
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc))
  if (is.null(nc$dim$time)) {
    cli::cli_abort("Missing {.field time} dimension in {.file {nc_path}}.")
  }
  .luh2_validate_time_len(nc$dim$time$len)
}

# Resolve a calendar year to a 1-based LUH2 v2h time index under the unified
# beyond_horizon policy (whep#1822): abort by default past the archive end,
# reuse the last available slice with a warning when beyond_horizon =
# "hold_last" is requested explicitly, and always abort before 850 CE.
# LUH2 v2h time index 1 is year 850 CE ("years since 850-01-01", time[1] == 0),
# so `year - 850 + 1` is exact for every vintage; only the record length
# differs (1166 steps to 2015 for base v2h, 1173 to 2022 for GCB2022).
.luh2_clamped_time_idx <- function(
  nc_path,
  year,
  beyond_horizon = c("error", "hold_last"),
  time_len = .luh2_time_len_nc(nc_path),
  warn = TRUE
) {
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  year <- .luh2_validate_years(year, arg = "year", scalar = TRUE)
  first_year <- 850L
  time_len <- .luh2_validate_time_len(time_len)
  last_year <- first_year + time_len - 1L
  time_idx <- year - first_year + 1L
  if (time_idx < 1L) {
    cli::cli_abort(
      c(
        "Year {year} precedes the LUH2 v2h record, which starts at
         {first_year}.",
        i = "Archive covers {first_year}-{last_year}; no earlier slice exists
             to reuse."
      ),
      class = "whep_luh2_horizon",
      requested_years = year,
      first_year = first_year,
      last_year = last_year
    )
  }
  if (time_idx > time_len) {
    if (beyond_horizon == "error") {
      cli::cli_abort(
        c(
          "Year {year} is outside the LUH2 v2h range
           {first_year}-{last_year}.",
          i = "Pass {.code beyond_horizon = \"hold_last\"} to reuse the
               {last_year} slice explicitly."
        ),
        class = "whep_luh2_horizon",
        requested_years = year,
        first_year = first_year,
        last_year = last_year
      )
    }
    if (isTRUE(warn)) {
      cli::cli_warn(
        c(
          "LUH2 v2h covers up to year {last_year}.",
          i = "Year {year} requested; reusing the {last_year} slice."
        ),
        class = "whep_luh2_horizon_held",
        held_years = year,
        last_year = last_year
      )
    }
    return(time_len)
  }
  as.integer(time_idx)
}

# Shared LUH2 year-horizon planner used by .luh2_read_states_nc(),
# read_luh2_landuse(), and build_ag_land_support() (whep#1822).
.luh2_plan_years <- function(
  years,
  available_years,
  beyond_horizon = c("error", "hold_last")
) {
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  if (length(available_years) == 0L) {
    cli::cli_abort("{.arg available_years} must not be empty.")
  }
  avail <- .luh2_validate_years(available_years, arg = "available_years")
  first_year <- min(avail)
  last_year <- max(avail)
  if (is.null(years)) {
    return(list(
      req_years = avail,
      src_years = avail,
      held_years = integer(0L)
    ))
  }
  req_years <- sort(unique(.luh2_validate_years(years, arg = "years")))
  if (length(req_years) == 0L) {
    return(list(
      req_years = integer(0L),
      src_years = integer(0L),
      held_years = integer(0L)
    ))
  }
  before <- req_years[req_years < first_year]
  if (length(before) > 0L) {
    n_before <- length(before)
    cli::cli_abort(
      c(
        "Requested LUH2 {cli::qty(n_before)}year{?s} {.val {before}}
         {cli::qty(n_before)}{?precedes/precede} the LUH2 v2h record
         ({first_year}-{last_year}).",
        i = "No earlier slice exists to reuse before {first_year}."
      ),
      class = "whep_luh2_horizon",
      requested_years = before,
      first_year = first_year,
      last_year = last_year
    )
  }
  beyond <- req_years[req_years > last_year]
  if (length(beyond) > 0L) {
    n_beyond <- length(beyond)
    if (beyond_horizon == "error") {
      cli::cli_abort(
        c(
          "Requested LUH2 {cli::qty(n_beyond)}year{?s} {.val {beyond}}
           {cli::qty(n_beyond)}{?exceeds/exceed} the LUH2 v2h range
           {first_year}-{last_year}.",
          i = "Pass {.code beyond_horizon = \"hold_last\"} to reuse the
               {last_year} slice explicitly."
        ),
        class = "whep_luh2_horizon",
        requested_years = beyond,
        first_year = first_year,
        last_year = last_year
      )
    }
    cli::cli_warn(
      c(
        "LUH2 v2h covers up to year {last_year}; holding the {last_year}
         slice for {cli::qty(n_beyond)}year{?s} {.val {beyond}}.",
        i = "Held rows are stamped {.code method_luh2 = \"luh2_held\"}."
      ),
      class = "whep_luh2_horizon_held",
      held_years = beyond,
      last_year = last_year
    )
  }
  src_years <- dplyr::if_else(req_years > last_year, last_year, req_years)
  list(
    req_years = as.integer(req_years),
    src_years = as.integer(src_years),
    held_years = as.integer(beyond)
  )
}

# Apply the unified LUH2 beyond_horizon policy to an injected `data$states`
# table (shared between read_luh2_landuse() and build_ag_land_support()).
.luh2_resolve_states_years <- function(
  states,
  years,
  beyond_horizon = c("error", "hold_last")
) {
  beyond_horizon <- rlang::arg_match(beyond_horizon)
  .luh2_check_df(
    states,
    c("lon", "lat", "year", "land_use", "fraction"),
    "states"
  )
  states_in <- states
  prov <- get_provenance(states_in)
  prior_held <- as.integer(attr(states_in, "held_years") %||% integer(0L))
  states <- .app_dt_to_tibble(states_in)
  .luh2_validate_years(states[["year"]], arg = "states$year")
  if (!is.null(years)) {
    .luh2_validate_years(years, arg = "years")
  }
  if (is.null(years) || nrow(states) == 0L) {
    held_out <- if (nrow(states) == 0L && !is.null(years)) {
      integer(0L)
    } else {
      prior_held
    }
    out <- whep_carry_access(states, states_in)
    attr(out, "held_years") <- held_out
    return(attach_provenance(out, prov))
  }
  avail_years <- sort(unique(as.integer(states[["year"]])))
  plan <- .luh2_plan_years(years, avail_years, beyond_horizon)
  if (length(plan$req_years) == 0L) {
    out <- whep_carry_access(states[0L, , drop = FALSE], states_in)
    attr(out, "held_years") <- integer(0L)
    return(attach_provenance(out, prov))
  }
  last_year <- max(avail_years)
  in_range <- plan$req_years[plan$req_years <= last_year]
  yr_vec <- states[["year"]]
  idx_in <- which(yr_vec %in% in_range)
  n_held <- length(plan$held_years)
  state_cols <- .subset(states, seq_along(states))
  if (n_held > 0L) {
    idx_last <- which(yr_vec == last_year)
    n_in <- length(idx_in)
    n_last <- length(idx_last)
    all_idx <- c(idx_in, rep.int(idx_last, n_held))
    cols <- lapply(state_cols, `[`, all_idx)
    if (n_last > 0L) {
      cols[["year"]][seq.int(n_in + 1L, length(all_idx))] <- rep(
        plan$held_years,
        each = n_last
      )
    }
    out <- tibble::new_tibble(cols, nrow = length(all_idx))
  } else if (length(idx_in) == nrow(states)) {
    out <- states
  } else {
    out <- tibble::new_tibble(
      lapply(state_cols, `[`, idx_in),
      nrow = length(idx_in)
    )
  }
  out <- whep_carry_access(out, states_in)
  kept_prior <- intersect(prior_held, plan$req_years)
  attr(out, "held_years") <- sort(unique(as.integer(c(
    kept_prior,
    plan$held_years
  ))))
  attach_provenance(out, prov)
}

.app_dt_to_tibble <- function(dt) {
  tibble::new_tibble(.subset(dt, seq_along(dt)), nrow = nrow(dt)) |>
    whep_carry_access(dt)
}

.luh2_check_df <- function(x, cols, arg) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg {arg}} must be a data frame.")
  }
  .check_columns(x, cols, arg)
}

.luh2_check_coords <- function(df, arg) {
  lon <- df[["lon"]]
  lat <- df[["lat"]]
  if (!is.numeric(lon) || any(!is.finite(lon))) {
    cli::cli_abort("{.arg {arg}} column {.field lon} must be finite numeric.")
  }
  if (!is.numeric(lat) || any(!is.finite(lat)) || any(lat < -90 | lat > 90)) {
    cli::cli_abort(
      "{.arg {arg}} column {.field lat} must be finite numeric in [-90, 90]."
    )
  }
  invisible(NULL)
}

.luh2_check_nonneg_finite <- function(vals, field, arg) {
  if (!is.numeric(vals) || any(!is.finite(vals)) || any(vals < 0)) {
    cli::cli_abort(
      "{.arg {arg}} column {.field {field}} must be finite and non-negative."
    )
  }
  invisible(NULL)
}

.luh2_validate_years <- function(years, arg = "years", scalar = FALSE) {
  if (!is.numeric(years) || any(!is.finite(years))) {
    cli::cli_abort("{.arg {arg}} must be finite numeric with no {.val NA}.")
  }
  if (scalar && length(years) != 1L) {
    cli::cli_abort("{.arg {arg}} must be a single whole calendar year.")
  }
  int_max <- .Machine$integer.max
  if (any(years != trunc(years) | abs(years) > int_max)) {
    cli::cli_abort(
      "{.arg {arg}} must contain whole calendar years in integer range."
    )
  }
  as.integer(years)
}

.luh2_validate_time_len <- function(time_len) {
  if (
    !is.numeric(time_len) ||
      length(time_len) != 1L ||
      !is.finite(time_len) ||
      time_len != trunc(time_len) ||
      time_len < 1 ||
      time_len > .Machine$integer.max
  ) {
    cli::cli_abort("{.arg time_len} must be a positive whole integer.")
  }
  as.integer(time_len)
}

.app_cell_area_ha_lat <- function(lat, step_deg = 0.5) {
  if (length(lat) == 0L) {
    return(numeric(0L))
  }
  u_lat <- unique(lat)
  u_area <- .cell_area_ha_lat(u_lat, step_deg = step_deg)
  u_area[match(lat, u_lat)]
}

.luh2_empty_states <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    year = integer(),
    land_use = character(),
    fraction = double()
  )
}

# -- Zenodo states cache ------------------------------------------------------

# Path to the reference states.nc, downloading it into the WHEP cache on first
# use. Same download-on-demand pattern read_critical_n() and
# .provinces_shapefile() use, with the size raising the stakes: 6.7 GB, fetched
# once and kept. `download` is injected so the cache-hit path is testable
# without touching the network.
.luh2_zenodo_states <- function(
  dir = .luh2_cache_dir(),
  download = .luh2_download_states
) {
  path <- file.path(dir, "states.nc")
  if (.luh2_cached_size_ok(path)) {
    return(path)
  }
  download(path)
}

.luh2_cache_dir <- function() {
  file.path(rappdirs::user_cache_dir("whep"), "luh2")
}

# The states asset of Zenodo record 15556812 (LUH2-GCB2022, Chini et al. 2021,
# CC-BY-4.0), its published MD5 and byte size, all read off the record's API
# metadata. luh.umd.edu serves the same bytes at LUH2/LUH2_GCB_2022/states.nc,
# but over a chain that fails verification, so Zenodo is the source of record.
.luh2_states_url <- function() {
  paste0(
    "https://zenodo.org/api/records/15556812/files/",
    "states4.nc/content"
  )
}

.luh2_states_md5 <- function() "411ef3d657c3108942954c895f658a17"

.luh2_states_bytes <- function() 6657587367

# The vintage the reference payload is, for comparison against a local tree.
.luh2_reference_source_id <- function() "UofMD-landState-LUH2-GCB2022"

# A cache hit is checked by byte size, not by MD5: re-hashing 6.7 GB would cost
# ~20 s on every read. The size catches the realistic failure (a truncated
# download); the full MD5 runs once, when the download completes.
.luh2_cached_size_ok <- function(path) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path)
  ) {
    return(FALSE)
  }
  file.exists(path) &&
    !dir.exists(path) &&
    isTRUE(file.size(path) == .luh2_states_bytes())
}

# Fetch states.nc into the cache and verify it against the published MD5. A
# partial file is discarded rather than kept, so a failed download cannot leave
# something that later passes the size check. `fetch` is injected so the timeout
# and failure handling are testable without moving 6.7 GB.
.luh2_download_states <- function(path, fetch = .luh2_fetch_states) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  # R's download timeout defaults to 60 s, which aborts a 6.7 GB fetch long
  # before it can finish. Any finite budget is really a guess about someone
  # else's bandwidth, so lift it entirely for the duration and put it back
  # after. Verified: options(timeout = 0) is unlimited, not a fallback to 60 --
  # a 75 s drip completes under 0 and is cut off at exactly 60.0 s under 60.
  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout), add = TRUE)
  options(timeout = .luh2_download_timeout())
  cli::cli_alert_info(
    "Downloading LUH2-GCB2022 states.nc (6.7 GB) from Zenodo; this is cached
     at {.path {dirname(path)}} and fetched only once."
  )
  ok <- tryCatch(fetch(path), error = function(e) e)
  .luh2_verify_download(path, ok)
  path
}

# No timeout: 0 disables it in libcurl, so a slow link is slow rather than
# broken. A stalled connection therefore hangs instead of erroring, which is the
# deliberate trade -- an interrupted download is resumed by re-running, whereas a
# timeout that fires on a merely-slow link can never be got past.
.luh2_download_timeout <- function() 0L

.luh2_fetch_states <- function(path) {
  utils::download.file(.luh2_states_url(), path, mode = "wb", quiet = FALSE)
}

# Verify the fetched payload, removing it when it does not match so the next call
# re-downloads instead of reading a corrupt grid.
.luh2_verify_download <- function(path, download_result) {
  is_err <- inherits(download_result, "error")
  bad_status <- !is_err &&
    is.numeric(download_result) &&
    !isTRUE(download_result == 0)
  missing_file <- !is_err &&
    !bad_status &&
    (!file.exists(path) || dir.exists(path))
  digest <- if (is_err || bad_status || missing_file) {
    NA_character_
  } else {
    unname(tools::md5sum(path))
  }
  if (
    is_err ||
      bad_status ||
      missing_file ||
      !identical(digest, .luh2_states_md5())
  ) {
    unlink(path)
    # cli >= 3.4 reads a leading dot in {} as a style, so the URL has to reach
    # the message through a local binding rather than a dotted call.
    url <- .luh2_states_url()
    detail <- if (is_err) {
      conditionMessage(download_result)
    } else if (bad_status) {
      paste0("Download returned non-zero status ", download_result, ".")
    } else if (missing_file) {
      "The downloaded file is missing."
    } else {
      "The downloaded file does not match the published MD5."
    }
    cli::cli_abort(c(
      "Could not download the LUH2-GCB2022 states grid.",
      x = detail,
      i = "Download {.url {url}} by hand and point {.envvar WHEP_LUH2_DIR} at
           the directory holding it, or run
           {.file inst/scripts/download/download_luh2.R}."
    ))
  }
  cli::cli_alert_success("LUH2-GCB2022 states.nc verified against its MD5.")
  invisible(path)
}
