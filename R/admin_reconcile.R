# NSE globals for admin_reconcile.R (#1000, T14) -- reconciliation
# diagnostics over the tables `allocate_level_crops()` returns. These 36
# symbols are read bare here and are NOT yet in `utils::globalVariables()`,
# so they are the block to append in `R/utils.R` (verified with
# `codetools::checkUsage()` against the namespace's declared list; the
# other symbols this file names are either already declared or passed as
# strings):
#   admin_sum, area_share_renorm, area_sum, basis, beyond_tolerance,
#   breach_national_ha, breach_unit_ha, common, coverage_complete,
#   cropping_intensity, discrepancy_frac, first_observed, floor_binding,
#   floor_binding_ha, interior, irrigation_clipped_ha, last_observed,
#   longest_interior_run, mc_basis, mc_factor_national, n_common,
#   n_indicators, n_years_observed, national_total, national_total_ha,
#   observed, over_ha, prod_sum, production_basis, production_raw,
#   run_end, run_start, share_divergence, sown_ha, target_ha, usable
#
# `n_valued`, `value_sum` and `n_declared` are read bare too, but only
# inside `dplyr::case_when()` formulas, which `codetools` does not walk --
# so `R CMD check` never sees them and they need no declaration.

#' Reconcile a level allocation against the national totals that bind
#'
#' @description
#' The diagnostic half of [allocate_level_crops()]. The allocation itself
#' decides nothing here: this reads the tables that function returns and
#' says, per container and per unit, how far the administrative statistics
#' sat from the national total they were never allowed to move, what the
#' discarded production series would have implied, and where a unit's
#' target outran the land under it.
#'
#' Two things it deliberately does not do. It never re-derives a share, so
#' a number in this report is the number the allocator used; and it reads
#' the breach as the **table** `allocate_level_crops()` returns, never by
#' parsing the warning the engine also emits.
#'
#' @section What binds and what is only measured:
#' The national total binds and the reported area shares set the shape
#' within the country (decisions 2 and 8). So a difference between the
#' national total and the sum of the reported units is a property of the
#' evidence, not of the allocation: it is reported, and past both
#' tolerances it refuses the run, but it never moves a national total.
#'
#' `discrepancy` is `national_total - admin_sum` and `discrepancy_frac`
#' divides it by the national total, which is `NA` where that total is
#' zero -- the absolute hectares stay beside it, because a zero total is
#' exactly the case where the fraction says nothing and the level does.
#' A group whose fraction cannot be evaluated is never refused: refusal
#' asks for BOTH tolerances, and one of them has no value.
#'
#' `admin_sum` is `NA`, not `0`, where no unit reported an absolute area
#' (`basis` is `"pattern"` or `"share_normalised"`). The sum of nothing is
#' zero and would read as a discrepancy of the whole national total, which
#' would refuse every consented shares-only family in the pin while
#' nothing at all had been measured against it. Hectares can only be
#' compared with hectares.
#'
#' `admin_sum` is also the point where a failure to harmonise units
#' becomes visible: the readers convert to hectares, tonnes and heads
#' before the pin (Eurostat serves thousands of each), so a source left in
#' its native unit shows up here as a discrepancy three orders of
#' magnitude wide rather than as a quietly wrong shape.
#'
#' @section Refusal:
#' A group is refused when `|discrepancy_frac| > tolerance_relative` AND
#' `|discrepancy| > tolerance_absolute`, and only where coverage is
#' complete -- every unit of the layer reported an absolute area, so the
#' two sides are comparable. Under partial coverage the same difference is
#' the residual pseudo-unit's own target and is not a discrepancy at all
#' (decision T31(a)), so it is reported as `beyond_tolerance` and left to
#' the reader rather than being refused or hidden.
#'
#' Both tolerances are arguments. Their defaults, 10% and 1,000 ha or
#' head, are decision T31(d), and [build_level_crop_targets()] applies the
#' same rule while the targets are built. The rule is restated here so
#' that a report assembled from stored coverage rows is gated too, and so
#' that a run can be re-scored at a different tolerance without being
#' allocated again.
#'
#' @section The production-implied divergence:
#' Production never anchors (decision T31(i)): `t0` is the first observed
#' AREA year and a production row is dropped by the allocator. The
#' information is not therefore worthless, so it is reported here.
#'
#' Per unit, `production_share` is the unit's share of its group's
#' reported production and `area_share_renorm` is the binding area share
#' on the same denominator: both are renormalised over the **common set**,
#' the units carrying both quantities, because a share over one unit set
#' and a share over another are not comparable. `share_divergence` is
#' their difference, `implied_yield_ratio` their ratio -- the unit's yield
#' over the common set's mean yield -- and `production_divergence_tvd` on
#' the group is half the summed absolute divergence, the fraction of the
#' crop the two shapes place in different units.
#'
#' A unit with production and no area share has no yield ratio: the
#' quotient is undefined and is left `NA` rather than reported as `Inf`,
#' while its whole production share stands in `share_divergence`, which is
#' where that case is meant to be read. A common set of fewer than two
#' units supports no comparison at all, and every column is `NA`.
#'
#' `production_share` comes from reported production values where the
#' group has any (`production_basis` is `"value"`), and otherwise from the
#' producers' own declared shares (`"declared"`), which is what a
#' consented shares-only family ships.
#'
#' @section Interior bridges:
#' Decision T31(e) admits a LUH2 proxy bridge across an interior gap of
#' any length, with no refusal threshold, so the length is the only thing
#' that makes a 60-year bridge legible rather than merely legal.
#'
#' A year of a `(container, item)` series is observed when any unit's row
#' that year is `treatment == "observed"`, and carried otherwise. A run of
#' consecutive carried years is a **bridge** when the series has an
#' observed year both before and after it: the leading run that a
#' pre-seam back-cast produces is not a bridge, and reporting the longer
#' of the two would claim the series was interpolated across years it was
#' never observed in at all. `longest_run` keeps the unrestricted maximum
#' beside `longest_interior_run` so the difference is visible.
#'
#' @section The implied cropping intensity:
#' Per unit-year, the whole allocated harvested area over the unit's
#' cropland: `sown_ha / cropland_ha`, flagged where it exceeds the
#' national multi-cropping factor, which is the ceiling a level-0 run
#' would have imposed. Both inputs are supplied by the caller through
#' `intensity` and neither is guessed: with no extent the intensity is
#' `NA`, and with no factor the flag is `NA`. [unit_cropland_extent()]
#' builds the extent from the same layer and cropland the allocation ran
#' on, weighting each cell by `cell_area_frac` exactly as the capacity
#' ceiling does.
#'
#' @param allocation The list [allocate_level_crops()] returns. Its
#'   `targets`, `coverage` and `breach` elements are read; the others are
#'   ignored, so a stored subset of the three is a valid input.
#' @param admin_shares The resolved admin shares the allocation was given,
#'   BEFORE the allocator drops non-area indicators: the production rows
#'   it discards are what the divergence diagnostic reads. `NULL` leaves
#'   the indicator, production and bridge columns empty or `NA`, and a
#'   table matching no `(container, item)` of the allocation warns
#'   rather than degrading to that same empty report in silence.
#' @param intensity Named list for the cropping-intensity diagnostic, with
#'   `unit_cropland` (`year`, `polity_code`, `level_polity_code`,
#'   `cropland_ha`, as [unit_cropland_extent()] returns) and `mc_national`
#'   (either a single number or a tibble of `year`, `polity_code`,
#'   `mc_factor`). Legacy `area_code` inputs are resolved at entry via
#'   `.ensure_polity_key()`. Any other name is refused rather than ignored.
#' @param tolerance_relative Relative discrepancy above which a
#'   complete-coverage group is refused; `0.10` by decision T31(d).
#' @param tolerance_absolute Absolute discrepancy, in hectares or head,
#'   above which the same group is refused; `1000` by decision T31(d).
#'   BOTH must be breached.
#'
#' @return A list of three tibbles:
#'
#' - `groups`: one row per `(year, polity_code, item_prod_code)` with the
#'   binding `indicator`, `national_total`, `admin_sum`,
#'   `n_units_reporting`, `n_units_valid`, `coverage`,
#'   `coverage_complete`, the allocator's `basis`, `residual_target`,
#'   `discrepancy`, `discrepancy_frac`, `beyond_tolerance`,
#'   `n_units_production` and `production_divergence_tvd`.
#'   `n_units_valid` is `allocate_level_crops()`'s own `n_units`: the
#'   units of the allocation layer valid for that year, which is the
#'   denominator its coverage decision -- and so its choice between
#'   rescaling and a residual -- actually used. Decision T31(b)'s pattern
#'   extension gives every granted unit a row even where the crop has no
#'   gridded pattern inside it, so a unit is not quietly dropped from the
#'   denominator for lacking one.
#' - `units`: one row per `(year, polity_code, level_polity_code,
#'   item_prod_code)` with `area_share`, `production_share`,
#'   `area_share_renorm`, `share_divergence`, `implied_yield_ratio`,
#'   `production_basis`, the irrigation-floor binding and its per-unit-year
#'   count, `sown_ha`, `cropland_ha`, `cropping_intensity`,
#'   `mc_factor_national`, `intensity_exceeds_mc`, and the capacity breach
#'   at both multi-cropping factors.
#' - `bridges`: one row per `(polity_code, item_prod_code)` that carried any
#'   year, with `n_years_observed`, `n_years_carried`, `longest_run`,
#'   `longest_interior_run` and the longest interior run's span and
#'   treatments.
#'
#' @seealso [allocate_level_crops()], [build_level_crop_targets()],
#'   [unit_cropland_extent()].
#' @export
#'
#' @examples
#' allocation <- list(
#'   coverage = tibble::tibble(
#'     year = 2000L, polity_code = "ARM-1991-2025", item_prod_code = 15L,
#'     n_units = 2L, n_units_reporting = 2L, coverage = 1,
#'     basis = "admin_sum", national_total_ha = 250, admin_sum = 225
#'   ),
#'   targets = tibble::tibble(
#'     year = 2000L, polity_code = "ARM-1991-2025",
#'     level_polity_code = c("A1", "A2"), item_prod_code = 15L,
#'     share = c(0.6, 0.4), target_ha = c(150, 100),
#'     irrigation_clipped_ha = 0, method_crop_alloc = "admin_area_shares"
#'   ),
#'   breach = tibble::tibble(
#'     year = integer(), polity_code = character(),
#'     level_polity_code = character(), item_prod_code = integer(),
#'     mc_basis = character(), in_force = logical(), over_ha = numeric()
#'   )
#' )
#' shares <- tibble::tibble(
#'   year = 2000L, polity_code = "ARM-1991-2025",
#'   level_polity_code = c("A1", "A2"), item_prod_code = 15L,
#'   indicator_used = "area_harvested", value = c(135, 90),
#'   treatment = "observed"
#' )
#' reconcile_admin_allocation(allocation, shares)$groups
reconcile_admin_allocation <- function(
  allocation,
  admin_shares = NULL,
  intensity = list(),
  tolerance_relative = 0.1,
  tolerance_absolute = 1000
) {
  .recon_check_tolerance(tolerance_relative, "tolerance_relative")
  .recon_check_tolerance(tolerance_absolute, "tolerance_absolute")
  alloc <- .recon_prepare_allocation(allocation)
  extras <- .recon_split_intensity(intensity)
  shares <- .recon_prepare_shares(admin_shares)
  .recon_check_shares_match(shares, alloc$coverage)
  unit_tables <- .recon_unit_tables(
    alloc$targets,
    alloc$breach,
    .recon_production_shares(shares),
    extras
  )
  groups <- .recon_groups(
    alloc$coverage,
    shares,
    unit_tables$production,
    tolerance_relative,
    tolerance_absolute
  )
  .recon_refuse(groups, tolerance_relative, tolerance_absolute)
  bridges <- .recon_bridges(shares)
  list(
    groups = whep_carry_access(
      groups,
      allocation$coverage,
      allocation$targets,
      admin_shares
    ),
    units = whep_carry_access(
      unit_tables$units,
      allocation$targets,
      allocation$breach,
      admin_shares,
      intensity$unit_cropland,
      intensity$mc_national
    ),
    bridges = whep_carry_access(bridges, admin_shares)
  )
}

#' The cropland each unit holds, on the basis the capacity ceiling uses
#'
#' @description
#' Sum a gridded cropland extent onto the units of an allocation layer,
#' weighting every cell by `cell_area_frac`. This is the denominator
#' `reconcile_admin_allocation()`'s implied cropping intensity divides by,
#' and it is deliberately the same quantity `.capacity_bases()` multiplies
#' by the multi-cropping factor: an intensity taken against any other
#' land basis would not be comparable with the ceiling it is flagged
#' against.
#'
#' A physical cell shared by two units contributes its cropland to each in
#' proportion, so the units' extents inside one cell add up to that cell's
#' own cropland and nothing is double counted. Rows are selected per year
#' by the layer's own validity convention, so an interval-keyed layer
#' returns the unit that existed in each cropland year.
#'
#' @param allocation_layer The country grid the allocation ran on, from
#'   [build_allocation_layer()]: `lon`, `lat`, `polity_code` (or legacy
#'   `area_code`), `cell_area_frac` and, where a depth is granted,
#'   `level_polity_code`.
#' @param gridded_cropland Per-cell cropland extent, as
#'   [build_gridded_landuse()] takes it: `lon`, `lat`, `year`,
#'   `cropland_ha`.
#'
#' @return A tibble of `year`, `polity_code`, `level_polity_code`,
#'   `cropland_ha` and `n_cells`.
#'
#' @seealso [reconcile_admin_allocation()].
#' @export
#'
#' @examples
#' layer <- tibble::tibble(
#'   lon = c(0.25, 0.75, 0.75), lat = 50.25, polity_code = "ARM-1991-2025",
#'   level_polity_code = c("A1", "A1", "A2"), level = 1L,
#'   cell_area_frac = c(1, 0.25, 0.75)
#' )
#' cropland <- tibble::tibble(
#'   lon = c(0.25, 0.75), lat = 50.25, year = 2000L,
#'   cropland_ha = c(100, 400)
#' )
#' unit_cropland_extent(layer, cropland)
unit_cropland_extent <- function(allocation_layer, gridded_cropland) {
  # A level-0 grid carries no `level_polity_code` at all, and the extent of
  # a container is still a well-formed answer: the column is completed to
  # `NA` rather than the call failing on a grouping key that is not there.
  layer <- .normalize_country_grid(allocation_layer, "allocation_layer") |>
    ensure_columns(tibble::tibble(level_polity_code = character()))
  .check_columns(
    gridded_cropland,
    c("lon", "lat", "year", "cropland_ha"),
    "gridded_cropland"
  )
  cropland <- tibble::as_tibble(gridded_cropland)
  crop_yr <- as.integer(cropland$year)
  years <- sort(unique(crop_yr[!is.na(crop_yr)]))
  if (length(years) == 0L) {
    return(whep_carry_access(
      .recon_empty_extent(),
      allocation_layer,
      gridded_cropland
    ))
  }

  out <- .recon_unit_cropland_dt(layer, cropland, crop_yr, years)
  whep_carry_access(out, allocation_layer, gridded_cropland)
}

.recon_empty_extent <- function() {
  tibble::tibble(
    year = integer(),
    polity_code = character(),
    level_polity_code = character(),
    cropland_ha = numeric(),
    n_cells = integer()
  )
}

.recon_unit_cropland_dt <- function(layer, cropland, crop_yr, years) {
  empty_out <- .recon_empty_extent()
  if (nrow(layer) == 0L) {
    return(empty_out)
  }

  is_native <- rlang::has_name(layer, "polity_code") &&
    !rlang::has_name(layer, "area_code")
  if (is_native) {
    layer <- .admin_to_polity(layer, year_col = NULL)
  }

  crop_dt <- data.table::data.table(
    lon = cropland$lon,
    lat = cropland$lat,
    year = crop_yr,
    cropland_ha = as.numeric(cropland$cropland_ha)
  )
  has_yr <- "year" %in% names(layer)
  start_col <- intersect(
    c("valid_from", "start_year", "from_year"),
    names(layer)
  )
  end_col <- intersect(
    c("valid_to", "end_year", "to_year"),
    names(layer)
  )
  has_interval <- !has_yr && (length(start_col) > 0L || length(end_col) > 0L)

  # Fast path for static native-polity layers: one join + one GForce sum.
  if (is_native && !has_yr && !has_interval) {
    layer_dt <- data.table::data.table(
      lon = layer$lon,
      lat = layer$lat,
      polity_code = as.character(layer$polity_code),
      level_polity_code = as.character(layer$level_polity_code),
      cell_area_frac = as.numeric(layer$cell_area_frac)
    )
    valid_crop <- crop_dt[!is.na(year)]
    out_dt <- .recon_extent_join_sum(layer_dt, valid_crop)
    if (is.null(out_dt) || nrow(out_dt) == 0L) {
      return(empty_out)
    }
    data.table::setorderv(out_dt, "year")
    return(tibble::new_tibble(as.list(out_dt), nrow = nrow(out_dt)))
  }

  if (is_native && has_interval) {
    start_vals <- if (length(start_col) > 0L) {
      layer[[start_col[[1L]]]]
    } else {
      -Inf
    }
    end_vals <- if (length(end_col) > 0L) {
      layer[[end_col[[1L]]]]
    } else {
      Inf
    }
    start_vals[is.na(start_vals)] <- -Inf
    end_vals[is.na(end_vals)] <- Inf
    start_vals <- rep_len(start_vals, nrow(layer))
    end_vals <- rep_len(end_vals, nrow(layer))
    layer_dt <- data.table::data.table(
      lon = layer$lon,
      lat = layer$lat,
      polity_code = as.character(layer$polity_code),
      level_polity_code = as.character(layer$level_polity_code),
      cell_area_frac = as.numeric(layer$cell_area_frac)
    )
    # Partition `years` at every interval breakpoint so the active layer slice
    # is constant inside each regime and joined once across all years in it.
    min_y <- years[[1L]]
    max_y <- years[[length(years)]]
    cuts <- sort(unique(c(
      start_vals[start_vals > min_y & start_vals <= max_y],
      end_vals[end_vals > min_y & end_vals <= max_y]
    )))
    regimes <- split(years, findInterval(years, cuts))
    valid_crop <- crop_dt[!is.na(year)]
    parts <- lapply(regimes, function(yrs_r) {
      yr_lo <- yrs_r[[1L]]
      yr_hi <- yrs_r[[length(yrs_r)]]
      ly_r <- layer_dt[start_vals <= yr_lo & yr_lo < end_vals]
      if (nrow(ly_r) == 0L) {
        return(NULL)
      }
      cells_r <- valid_crop[year >= yr_lo & year <= yr_hi]
      if (nrow(cells_r) == 0L) {
        return(NULL)
      }
      .recon_extent_join_sum(ly_r, cells_r)
    })
    parts <- parts[!vapply(parts, is.null, logical(1L))]
    if (length(parts) == 0L) {
      return(empty_out)
    }
    out_dt <- data.table::rbindlist(parts, use.names = TRUE)
    ord_y <- order(out_dt$year, method = "radix")
    out_cols <- lapply(as.list(out_dt), `[`, ord_y)
    return(tibble::new_tibble(out_cols, nrow = length(ord_y)))
  }

  # Pre-split cropland rows by year once for year-keyed or legacy area_code layers.
  ok_yr <- which(!is.na(crop_yr))
  yr_splits <- split(ok_yr, crop_yr[ok_yr])
  parts <- lapply(years, function(yr) {
    ly <- .filter_country_grid_year(layer, yr)
    if (nrow(ly) == 0L) {
      return(NULL)
    }
    cells_yr <- crop_dt[yr_splits[[as.character(yr)]]]
    if (!is_native) {
      ly <- .recon_resolve_layer_polity(ly, yr)
    }
    ly_dt <- data.table::data.table(
      lon = ly$lon,
      lat = ly$lat,
      polity_code = as.character(ly$polity_code),
      level_polity_code = as.character(ly$level_polity_code),
      cell_area_frac = as.numeric(ly$cell_area_frac)
    )
    .recon_extent_join_sum(ly_dt, cells_yr)
  })

  parts <- parts[!vapply(parts, is.null, logical(1L))]
  if (length(parts) == 0L) {
    return(empty_out)
  }
  out_dt <- data.table::rbindlist(parts, use.names = TRUE)
  tibble::new_tibble(as.list(out_dt), nrow = nrow(out_dt))
}

.recon_resolve_layer_polity <- function(ly, yr) {
  if (
    !rlang::has_name(ly, "polity_code") &&
      !rlang::has_name(ly, "reporting_polity_code") &&
      rlang::has_name(ly, "area_code")
  ) {
    u_codes <- unique(ly$area_code)
    lkp <- .admin_to_polity(
      tibble::tibble(
        area_code = u_codes,
        year = rep(as.integer(yr), length(u_codes))
      ),
      year_col = "year",
      drop_area = FALSE
    )
    ly$polity_code <- lkp$polity_code[match(ly$area_code, lkp$area_code)]
    return(ly)
  }
  ly$year <- rep(as.integer(yr), nrow(ly))
  .admin_to_polity(ly, year_col = "year")
}

.recon_extent_join_sum <- function(layer_dt, cells_dt) {
  joined <- cells_dt[
    layer_dt,
    on = c("lon", "lat"),
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  if (nrow(joined) == 0L) {
    return(NULL)
  }
  w_ha <- joined$cropland_ha * joined$cell_area_frac
  w_ha[is.na(w_ha)] <- 0
  data.table::set(joined, j = "cropland_ha", value = w_ha)
  joined[,
    list(cropland_ha = sum(cropland_ha), n_cells = .N),
    by = c("year", "polity_code", "level_polity_code")
  ]
}

# --- Input contract ----------------------------------------------------------

.recon_check_tolerance <- function(value, arg_name) {
  if (
    !is.numeric(value) ||
      length(value) != 1L ||
      !is.finite(value) ||
      value < 0
  ) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a single finite non-negative number.",
      class = "whep_recon_bad_tolerance"
    )
  }
  invisible(value)
}

.recon_prepare_allocation <- function(allocation) {
  needed <- c("targets", "coverage", "breach")
  missing <- needed[!rlang::has_name(allocation, needed)]
  if (!is.list(allocation) || length(missing) > 0L) {
    cli::cli_abort(
      c(
        "{.arg allocation} must hold the tables
         {.fn allocate_level_crops} returns.",
        x = "Missing element{?s}: {.field {missing}}.",
        i = "Pass its return value, or the stored {.field targets},
             {.field coverage} and {.field breach} tables."
      ),
      class = "whep_recon_missing_table"
    )
  }
  bad_tbl <- needed[
    !vapply(needed, \(k) is.data.frame(allocation[[k]]), logical(1L))
  ]
  if (length(bad_tbl) > 0L) {
    cli::cli_abort(
      c(
        "{.arg allocation} element{?s} {.field {bad_tbl}} must be data
         frame{?s}.",
        i = "Pass the return value of {.fn allocate_level_crops}, or stored
             {.field targets}, {.field coverage} and {.field breach} tables."
      ),
      class = "whep_recon_missing_table"
    )
  }
  .check_columns(
    allocation$coverage,
    c(
      "year",
      "item_prod_code",
      "n_units",
      "n_units_reporting",
      "coverage",
      "basis",
      "national_total_ha",
      "admin_sum"
    ),
    "allocation$coverage"
  )
  coverage <- .admin_to_polity(allocation$coverage)
  .check_columns(
    allocation$targets,
    c(
      "year",
      "level_polity_code",
      "item_prod_code",
      "share",
      "target_ha",
      "irrigation_clipped_ha",
      "method_crop_alloc"
    ),
    "allocation$targets"
  )
  targets <- .admin_to_polity(allocation$targets)
  breach <- allocation$breach
  if (nrow(breach) > 0L) {
    .check_columns(
      breach,
      c(
        "year",
        "level_polity_code",
        "item_prod_code",
        "mc_basis",
        "in_force",
        "over_ha"
      ),
      "allocation$breach"
    )
    breach <- .admin_to_polity(breach)
  }
  list(coverage = coverage, targets = targets, breach = breach)
}

.recon_group_cols <- function() {
  c("year", "polity_code", "item_prod_code")
}

.recon_unit_cols <- function() {
  c("year", "polity_code", "level_polity_code", "item_prod_code")
}

.recon_unit_year_cols <- function() {
  c("year", "polity_code", "level_polity_code")
}

.recon_split_intensity <- function(intensity) {
  defaults <- list(unit_cropland = NULL, mc_national = NULL)
  unnamed <- length(intensity) > 0L && is.null(names(intensity))
  if (!is.list(intensity) || unnamed) {
    cli::cli_abort(
      "{.arg intensity} must be a named list.",
      class = "whep_recon_bad_intensity"
    )
  }
  unknown <- setdiff(names(intensity), names(defaults))
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "Unknown {.arg intensity} key{?s}: {.field {unknown}}.",
        i = "Known key{?s}: {.field {names(defaults)}}."
      ),
      class = "whep_recon_unknown_key"
    )
  }
  out <- utils::modifyList(defaults, intensity)
  if (!is.null(out$unit_cropland)) {
    .check_columns(
      out$unit_cropland,
      c("year", "level_polity_code", "cropland_ha"),
      "intensity$unit_cropland"
    )
    out$unit_cropland <- .admin_to_polity(out$unit_cropland)
  }
  out$mc_national <- .recon_prepare_mc(out$mc_national)
  out
}

# A single number is the whole-run factor; a table gives one per container
# and year. Anything else would have to be guessed at, and the factor is a
# ceiling a unit is judged against, so it is never invented.
.recon_prepare_mc <- function(mc) {
  if (is.null(mc)) {
    return(NULL)
  }
  if (is.data.frame(mc)) {
    .check_columns(
      mc,
      c("year", "mc_factor"),
      "intensity$mc_national"
    )
    return(.admin_to_polity(mc))
  }
  if (!is.numeric(mc) || length(mc) != 1L || is.na(mc)) {
    cli::cli_abort(
      "{.arg intensity$mc_national} must be one number or a table of
       {.field year}, {.field polity_code} and {.field mc_factor}.",
      class = "whep_recon_bad_mc"
    )
  }
  mc
}

# --- Admin shares ------------------------------------------------------------

# `value`, `share` and `treatment` are optional: a contract table has no
# `treatment` until the seam back-cast adds one, and a consented family has
# no `value`. `indicator_used` is NOT optional -- it is `allow_missing =
# FALSE` in `admin_shares_schema()`, and without it an area row and a
# production row cannot be told apart, which is the one distinction this
# whole report turns on.
.recon_prepare_shares <- function(admin_shares) {
  proto <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    level_polity_code = character(),
    item_prod_code = integer(),
    indicator_used = character(),
    value = numeric(),
    share = numeric(),
    treatment = character()
  )
  if (is.null(admin_shares) || nrow(admin_shares) == 0L) {
    return(proto)
  }
  .check_columns(
    admin_shares,
    c("year", "level_polity_code", "item_prod_code", "indicator_used"),
    "admin_shares"
  )
  rows <- .admin_to_polity(admin_shares)
  rows |>
    dplyr::mutate(
      year = as.integer(year),
      polity_code = as.character(polity_code),
      item_prod_code = as.integer(item_prod_code),
      level_polity_code = as.character(level_polity_code),
      indicator_used = as.character(indicator_used),
      value = .recon_optional_num(rows, "value"),
      share = .recon_optional_num(rows, "share"),
      treatment = .recon_treatment(rows)
    ) |>
    dplyr::select(dplyr::all_of(names(proto)))
}

.recon_optional_num <- function(rows, column) {
  if (rlang::has_name(rows, column)) {
    return(as.numeric(rows[[column]]))
  }
  rep(NA_real_, nrow(rows))
}

.recon_treatment <- function(rows) {
  if (rlang::has_name(rows, "treatment")) {
    return(as.character(rows$treatment))
  }
  cli::cli_inform(c(
    "{.arg admin_shares} carries no {.field treatment} column, so no year
     can be told from a carried one.",
    i = "The bridge report is empty; {.fn backcast_admin_shares} adds the
         column."
  ))
  rep(NA_character_, nrow(rows))
}

# The indicators that bind an allocation. This must agree, member for
# member, with `.alloc_drop_non_area()` in `R/spatialize_levels.R`, which
# keeps the same four; `test_admin_reconcile.R` walks the closed
# vocabulary of `admin_shares_schema()` and asserts the two classify every
# member alike, so a vocabulary change fails there rather than silently
# splitting the two files apart.
.recon_is_area_indicator <- function(indicator) {
  indicator %in%
    c(
      "area_harvested",
      "area_planted_or_sown",
      "area_main",
      "area_cultivated"
    )
}

.recon_area_rows <- function(shares) {
  shares[.recon_is_area_indicator(shares$indicator_used), , drop = FALSE]
}

# A shares table keyed off a space the allocation does not use -- another
# `polity_code`, another item vocabulary -- joins to nothing, and the report
# it then produces is an all-NA one. That is exactly what a run carrying
# no admin evidence looks like, and a real run legitimately has NA rows
# wherever the basis is `"pattern"`, so the mismatch is invisible unless
# it is said out loud. The key is (container, item) and NOT the year: a
# shares table legitimately carries the pre-t0 back-cast years the
# allocation never ran, and the bridge report is about exactly those.
.recon_check_shares_match <- function(shares, coverage) {
  cols <- c("polity_code", "item_prod_code")
  if (nrow(shares) == 0L || nrow(coverage) == 0L) {
    return(invisible(NULL))
  }
  cov_dt <- data.table::data.table(
    polity_code = as.character(coverage$polity_code),
    item_prod_code = as.integer(coverage$item_prod_code)
  )
  keys_dt <- unique(cov_dt)
  sh_dt <- data.table::data.table(
    polity_code = shares$polity_code,
    item_prod_code = shares$item_prod_code
  )
  m <- keys_dt[sh_dt, on = cols, which = TRUE]
  matched <- sum(!is.na(m))
  if (matched == nrow(shares)) {
    return(invisible(NULL))
  }
  .recon_warn_unmatched(
    matched,
    nrow(shares),
    tibble::new_tibble(as.list(keys_dt), nrow = nrow(keys_dt))
  )
}

.recon_warn_unmatched <- function(matched, supplied, keys) {
  if (matched > 0L) {
    cli::cli_warn(
      c(
        "{matched} of {supplied} {.arg admin_shares} row{?s} match a
         (container, item) the allocation covers.",
        i = "The other {supplied - matched} contribute nothing to the
             report."
      ),
      class = "whep_recon_shares_partial"
    )
    return(invisible(NULL))
  }
  codes <- utils::head(sort(unique(keys$polity_code)), 5L)
  cli::cli_warn(
    c(
      "None of the {supplied} {.arg admin_shares} row{?s} match a
       (container, item) the allocation covers.",
      x = "The indicator, production and bridge columns are all
           {.val {NA}}, which is what a run carrying no admin evidence
           looks like.",
      i = "The allocation's containers include polity_code
           {.val {codes}}."
    ),
    class = "whep_recon_shares_unmatched"
  )
}

# --- The group report --------------------------------------------------------

.recon_groups <- function(coverage, shares, production, relative, absolute) {
  grp_cols <- .recon_group_cols()
  ind <- .recon_group_indicator(shares)
  n <- nrow(coverage)
  basis <- coverage$basis
  admin_sum_v <- ifelse(
    basis %in% c("pattern", "share_normalised"),
    NA_real_,
    as.numeric(coverage$admin_sum)
  )
  nat_tot <- as.numeric(coverage$national_total_ha)
  cov_comp <- basis == "admin_sum"
  res_tgt <- ifelse(
    basis == "residual",
    pmax(nat_tot - admin_sum_v, 0),
    NA_real_
  )
  disc <- nat_tot - admin_sum_v
  disc_frac <- ifelse(!is.na(nat_tot) & nat_tot > 0, disc / nat_tot, NA_real_)
  beyond <- !is.na(disc_frac) &
    abs(disc_frac) > relative &
    abs(disc) > absolute

  g_keys <- data.table::data.table(
    year = as.integer(coverage$year),
    polity_code = as.character(coverage$polity_code),
    item_prod_code = as.integer(coverage$item_prod_code)
  )
  if (nrow(ind) > 0L) {
    ind_dt <- data.table::data.table(
      year = as.integer(ind$year),
      polity_code = as.character(ind$polity_code),
      item_prod_code = as.integer(ind$item_prod_code),
      indicator = ind$indicator,
      n_indicators = ind$n_indicators
    )
    m_ind <- ind_dt[g_keys, on = grp_cols, which = TRUE]
    ind_v <- ind_dt$indicator[m_ind]
    n_ind_v <- ind_dt$n_indicators[m_ind]
  } else {
    ind_v <- rep(NA_character_, n)
    n_ind_v <- rep(NA_integer_, n)
  }

  if (nrow(production) > 0L) {
    prod_dt <- data.table::data.table(
      year = as.integer(production$year),
      polity_code = as.character(production$polity_code),
      item_prod_code = as.integer(production$item_prod_code),
      n_units_production = production$n_units_production,
      production_divergence_tvd = production$production_divergence_tvd
    )
    m_prod <- prod_dt[g_keys, on = grp_cols, which = TRUE]
    n_up_v <- prod_dt$n_units_production[m_prod]
    tvd_v <- prod_dt$production_divergence_tvd[m_prod]
  } else {
    n_up_v <- rep(NA_integer_, n)
    tvd_v <- rep(NA_real_, n)
  }

  out_cols <- list(
    year = coverage$year,
    polity_code = coverage$polity_code,
    item_prod_code = coverage$item_prod_code,
    indicator = ind_v,
    n_indicators = n_ind_v,
    national_total = nat_tot,
    admin_sum = admin_sum_v,
    n_units_reporting = coverage$n_units_reporting,
    n_units_valid = coverage$n_units,
    coverage = coverage$coverage,
    coverage_complete = cov_comp,
    basis = basis,
    residual_target = res_tgt,
    discrepancy = disc,
    discrepancy_frac = disc_frac,
    beyond_tolerance = beyond,
    n_units_production = n_up_v,
    production_divergence_tvd = tvd_v
  )
  if (n > 1L) {
    ord <- order(
      out_cols$year,
      out_cols$polity_code,
      out_cols$item_prod_code,
      method = "radix"
    )
    out_cols <- lapply(out_cols, `[`, ord)
  }
  tibble::new_tibble(out_cols, nrow = n)
}

.recon_group_indicator <- function(shares) {
  area_vocab <- c(
    "area_harvested",
    "area_planted_or_sown",
    "area_main",
    "area_cultivated"
  )
  ind_id <- match(shares$indicator_used, area_vocab)
  keep <- !is.na(ind_id)
  if (!any(keep)) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_prod_code = integer(),
      n_indicators = integer(),
      indicator = character()
    ))
  }
  grp_cols <- .recon_group_cols()
  idx <- which(keep)
  ind_sub <- ind_id[idx]
  dt <- data.table::data.table(
    year = shares$year[idx],
    polity_code = shares$polity_code[idx],
    item_prod_code = shares$item_prod_code[idx],
    n_indicators = ind_sub
  )
  lo <- dt[, lapply(.SD, min), by = grp_cols, .SDcols = "n_indicators"]
  hi <- dt[, lapply(.SD, max), by = grp_cols, .SDcols = "n_indicators"]
  same <- lo$n_indicators == hi$n_indicators
  n_ind <- rep(1L, nrow(lo))
  ind_chr <- rep("mixed", nrow(lo))
  ind_chr[same] <- area_vocab[lo$n_indicators[same]]

  if (any(!same)) {
    mixed_keys <- lo[!same, grp_cols, with = FALSE]
    m_mix <- mixed_keys[
      dt[, grp_cols, with = FALSE],
      on = grp_cols,
      which = TRUE
    ]
    in_mix <- which(!is.na(m_mix))
    mg <- m_mix[in_mix]
    mc <- ind_sub[in_mix]
    ord <- order(mg, mc, method = "radix")
    mg_s <- mg[ord]
    mc_s <- mc[ord]
    nm <- length(mg_s)
    dedup <- if (nm == 1L) {
      TRUE
    } else {
      c(TRUE, mg_s[-1L] != mg_s[-nm] | mc_s[-1L] != mc_s[-nm])
    }
    n_ind[!same] <- as.integer(tabulate(mg_s[dedup], nbins = nrow(mixed_keys)))
  }

  out <- tibble::new_tibble(
    list(
      year = lo$year,
      polity_code = lo$polity_code,
      item_prod_code = lo$item_prod_code,
      n_indicators = n_ind,
      indicator = ind_chr
    ),
    nrow = nrow(lo)
  )
  .recon_warn_mixed(out)
  out
}

# A resolved group should carry one indicator: the source precedence picks
# per container x indicator x item x year. Two of them in one group means
# hectares of harvested area are being added to hectares of sown area, and
# the sum is then compared with a national total that is neither.
.recon_warn_mixed <- function(groups) {
  mixed <- dplyr::filter(groups, n_indicators > 1L)
  if (nrow(mixed) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "{nrow(mixed)} (container, item, year) group{?s} report more than one
     area indicator, and their {.field admin_sum} adds the two together.",
    i = "Resolve the sources first with {.fn resolve_admin_shares}; the
         groups are marked {.val mixed}."
  ))
}

.recon_refuse <- function(groups, relative, absolute) {
  bad <- dplyr::filter(groups, coverage_complete, beyond_tolerance)
  if (nrow(bad) == 0L) {
    return(invisible(NULL))
  }
  worst <- bad[which.max(abs(bad$discrepancy)), , drop = FALSE]
  cli::cli_abort(
    c(
      "{nrow(bad)} (container, item, year) group{?s} report a complete set
       of units whose values do not add up to the national total.",
      x = "Worst: polity_code {.val {worst$polity_code}}, item
           {.val {worst$item_prod_code}}, {.val {worst$year}} --
           {round(worst$admin_sum)} reported against
           {round(worst$national_total)} national
           ({round(100 * worst$discrepancy_frac, 1)}%).",
      i = "Refused because BOTH tolerances are breached
           ({.val {relative}} relative and {.val {absolute}} absolute,
           decision T31(d)). Under partial coverage the same difference
           would be the residual pseudo-unit's target."
    ),
    class = "whep_recon_admin_discrepancy"
  )
}

# --- The unit companion ------------------------------------------------------

.recon_unit_tables <- function(targets, breach, production, extras) {
  n <- nrow(targets)
  unit_cols <- .recon_unit_cols()
  grp_cols <- .recon_group_cols()
  uy_cols <- .recon_unit_year_cols()

  in_force <- .recon_in_force(breach)
  unit_basis <- any(!is.na(targets$level_polity_code))

  if (n == 0L) {
    empty_units <- tibble::tibble(
      year = targets$year[0L],
      polity_code = as.character(targets$polity_code[0L]),
      level_polity_code = as.character(targets$level_polity_code[0L]),
      item_prod_code = targets$item_prod_code[0L],
      method_crop_alloc = as.character(targets$method_crop_alloc[0L]),
      target_ha = as.numeric(targets$target_ha[0L]),
      area_share = as.numeric(targets$share[0L]),
      area_share_renorm = numeric(0L),
      production_share = numeric(0L),
      production_basis = character(0L),
      share_divergence = numeric(0L),
      implied_yield_ratio = numeric(0L),
      floor_binding = logical(0L),
      floor_binding_ha = numeric(0L),
      n_floor_binding = integer(0L),
      sown_ha = numeric(0L),
      cropland_ha = numeric(0L),
      cropping_intensity = numeric(0L),
      mc_factor_national = numeric(0L),
      intensity_exceeds_mc = logical(0L),
      breach_national_ha = numeric(0L),
      breach_unit_ha = numeric(0L),
      breach_in_force_basis = character(0L)
    )
    empty_prod <- tibble::tibble(
      year = targets$year[0L],
      polity_code = as.character(targets$polity_code[0L]),
      item_prod_code = targets$item_prod_code[0L],
      n_units_production = integer(0L),
      production_divergence_tvd = numeric(0L)
    )
    return(list(units = empty_units, production = empty_prod))
  }

  yr_key <- as.integer(targets$year)
  pol_key <- as.character(targets$polity_code)
  lvl_key <- as.character(targets$level_polity_code)
  item_key <- as.integer(targets$item_prod_code)
  area_share <- targets$share
  target_ha <- targets$target_ha
  irrig_clip <- targets$irrigation_clipped_ha

  u_keys_dt <- data.table::data.table(
    year = yr_key,
    polity_code = pol_key,
    level_polity_code = lvl_key,
    item_prod_code = item_key
  )

  # 1. Attach production shares (many-to-one)
  if (nrow(production) > 0L) {
    p_keys_dt <- data.table::data.table(
      year = as.integer(production$year),
      polity_code = as.character(production$polity_code),
      level_polity_code = as.character(production$level_polity_code),
      item_prod_code = as.integer(production$item_prod_code)
    )
    if (vctrs::vec_duplicate_any(p_keys_dt)) {
      dplyr::left_join(
        tibble::new_tibble(as.list(u_keys_dt), nrow = n),
        production,
        by = unit_cols,
        relationship = "many-to-one"
      )
    }
    m_prod <- p_keys_dt[u_keys_dt, on = unit_cols, which = TRUE]
    prod_raw <- production$production_raw[m_prod]
    prod_basis_in <- production$production_basis[m_prod]
  } else {
    prod_raw <- rep(NA_real_, n)
    prod_basis_in <- rep(NA_character_, n)
  }

  # 2. Divergence & group-level production divergence TVD on shared group id
  g_id <- vctrs::vec_group_id(tibble::new_tibble(
    list(year = yr_key, polity_code = pol_key, item_prod_code = item_key),
    nrow = n
  ))
  common <- !is.na(prod_raw) & !is.na(area_share)
  div_dt <- data.table::data.table(
    .g = g_id,
    n_common = as.integer(common),
    prod_sum = data.table::fifelse(common, prod_raw, 0),
    area_sum = data.table::fifelse(common, as.numeric(area_share), 0)
  )
  div_agg <- div_dt[,
    lapply(.SD, sum),
    by = ".g",
    .SDcols = c("n_common", "prod_sum", "area_sum")
  ]
  m_g <- match(g_id, div_agg[[".g"]])
  n_common <- div_agg$n_common[m_g]
  prod_sum <- div_agg$prod_sum[m_g]
  area_sum <- div_agg$area_sum[m_g]

  usable <- common & n_common > 1L & prod_sum > 0 & area_sum > 0
  prod_share <- data.table::fifelse(usable, prod_raw / prod_sum, NA_real_)
  area_renorm <- data.table::fifelse(
    usable,
    as.numeric(area_share) / area_sum,
    NA_real_
  )
  share_div <- prod_share - area_renorm
  yield_ratio <- data.table::fifelse(
    !is.na(area_renorm) & area_renorm > 0,
    prod_share / area_renorm,
    NA_real_
  )
  prod_basis <- data.table::fifelse(usable, prod_basis_in, NA_character_)

  has_div <- as.integer(!is.na(share_div))
  tvd_dt <- data.table::data.table(
    .g = g_id,
    .nd = has_div,
    .sd = data.table::fifelse(has_div == 1L, abs(share_div), 0)
  )
  tvd_agg <- tvd_dt[,
    lapply(.SD, sum),
    by = ".g",
    .SDcols = c(".nd", ".sd")
  ]
  first_g <- which(!duplicated(g_id))
  m_tvd <- match(g_id[first_g], tvd_agg[[".g"]])
  m_div_g <- match(g_id[first_g], div_agg[[".g"]])
  prod_summary <- tibble::new_tibble(
    list(
      year = targets$year[first_g],
      polity_code = targets$polity_code[first_g],
      item_prod_code = targets$item_prod_code[first_g],
      n_units_production = as.integer(div_agg$n_common[m_div_g]),
      production_divergence_tvd = data.table::fifelse(
        tvd_agg$.nd[m_tvd] > 0L,
        0.5 * tvd_agg$.sd[m_tvd],
        NA_real_
      )
    ),
    nrow = length(first_g)
  )

  # 3. Combined floor binding & sown area per (year, polity_code, level_polity_code)
  floor_binding_ha <- data.table::fcoalesce(as.numeric(irrig_clip), 0)
  floor_binding <- floor_binding_ha > 1e-9
  uy_id <- vctrs::vec_group_id(tibble::new_tibble(
    list(year = yr_key, polity_code = pol_key, level_polity_code = lvl_key),
    nrow = n
  ))
  uy_dt <- data.table::data.table(
    .uy = uy_id,
    n_floor_binding = as.integer(floor_binding),
    sown_ha = data.table::fifelse(!is.na(target_ha), as.numeric(target_ha), 0)
  )
  uy_agg <- uy_dt[,
    lapply(.SD, sum),
    by = ".uy",
    .SDcols = c("n_floor_binding", "sown_ha")
  ]
  m_uy <- match(uy_id, uy_agg[[".uy"]])
  n_floor_binding <- as.integer(uy_agg$n_floor_binding[m_uy])
  sown_ha <- uy_agg$sown_ha[m_uy]

  # 4. Attach unit cropland & national multi-cropping factor
  cropland_ha <- .recon_lookup_cropland(
    u_keys_dt,
    extras$unit_cropland,
    uy_cols
  )
  mc_factor_national <- .recon_lookup_mc(yr_key, pol_key, extras$mc_national)
  cropping_intensity <- data.table::fifelse(
    !is.na(cropland_ha) & cropland_ha > 0,
    sown_ha / cropland_ha,
    NA_real_
  )
  intensity_exceeds_mc <- cropping_intensity > mc_factor_national

  # 5. Breach at both factors
  breach_vals <- .recon_lookup_breach(u_keys_dt, breach, unit_cols, unit_basis)

  out_cols <- list(
    year = targets$year,
    polity_code = targets$polity_code,
    level_polity_code = targets$level_polity_code,
    item_prod_code = targets$item_prod_code,
    method_crop_alloc = targets$method_crop_alloc,
    target_ha = target_ha,
    area_share = area_share,
    area_share_renorm = area_renorm,
    production_share = prod_share,
    production_basis = prod_basis,
    share_divergence = share_div,
    implied_yield_ratio = yield_ratio,
    floor_binding = floor_binding,
    floor_binding_ha = floor_binding_ha,
    n_floor_binding = n_floor_binding,
    sown_ha = sown_ha,
    cropland_ha = cropland_ha,
    cropping_intensity = cropping_intensity,
    mc_factor_national = mc_factor_national,
    intensity_exceeds_mc = intensity_exceeds_mc,
    breach_national_ha = breach_vals$national,
    breach_unit_ha = breach_vals$unit,
    breach_in_force_basis = rep(in_force, n)
  )
  if (n > 1L) {
    ord <- order(
      out_cols$year,
      out_cols$polity_code,
      out_cols$item_prod_code,
      out_cols$level_polity_code,
      method = "radix"
    )
    out_cols <- lapply(out_cols, `[`, ord)
  }
  list(
    units = tibble::new_tibble(out_cols, nrow = n),
    production = prod_summary
  )
}

.recon_lookup_cropland <- function(u_keys_dt, unit_cropland, uy_cols) {
  n <- nrow(u_keys_dt)
  if (is.null(unit_cropland)) {
    return(rep(NA_real_, n))
  }
  if (nrow(unit_cropland) == 0L) {
    return(rep(NA_real_, n))
  }
  uc_dt <- data.table::data.table(
    year = as.integer(unit_cropland$year),
    polity_code = as.character(unit_cropland$polity_code),
    level_polity_code = as.character(unit_cropland$level_polity_code)
  )
  if (vctrs::vec_duplicate_any(uc_dt)) {
    dplyr::left_join(
      tibble::new_tibble(as.list(u_keys_dt)[uy_cols], nrow = n),
      tibble::as_tibble(unit_cropland) |>
        dplyr::select(dplyr::all_of(uy_cols), "cropland_ha"),
      by = uy_cols,
      relationship = "many-to-one"
    )
  }
  m <- uc_dt[u_keys_dt[, uy_cols, with = FALSE], on = uy_cols, which = TRUE]
  as.numeric(unit_cropland$cropland_ha)[m]
}

.recon_lookup_mc <- function(yr_key, pol_key, mc) {
  n <- length(yr_key)
  if (is.null(mc)) {
    return(rep(NA_real_, n))
  }
  if (!is.data.frame(mc)) {
    return(rep(as.numeric(mc), n))
  }
  if (nrow(mc) == 0L) {
    return(rep(NA_real_, n))
  }
  mc_keys <- data.table::data.table(
    year = as.integer(mc$year),
    polity_code = as.character(mc$polity_code)
  )
  probe <- data.table::data.table(year = yr_key, polity_code = pol_key)
  if (vctrs::vec_duplicate_any(mc_keys)) {
    dplyr::left_join(
      tibble::new_tibble(as.list(probe), nrow = n),
      tibble::as_tibble(mc) |>
        dplyr::select("year", "polity_code", mc_factor_national = "mc_factor"),
      by = c("year", "polity_code"),
      relationship = "many-to-one"
    )
  }
  m <- mc_keys[probe, on = c("year", "polity_code"), which = TRUE]
  as.numeric(mc$mc_factor)[m]
}

.recon_lookup_breach <- function(u_keys_dt, breach, unit_cols, unit_basis) {
  n <- nrow(u_keys_dt)
  if (nrow(breach) == 0L) {
    return(list(
      national = rep(0, n),
      unit = rep(if (unit_basis) 0 else NA_real_, n)
    ))
  }
  bases <- .recon_breach_bases()
  keep <- !is.na(breach$mc_basis) & breach$mc_basis %in% bases
  if (!any(keep)) {
    return(list(
      national = rep(0, n),
      unit = rep(if (unit_basis) 0 else NA_real_, n)
    ))
  }
  idx <- which(keep)
  mb <- breach$mc_basis[idx]
  ov <- as.numeric(breach$over_ha[idx])
  ov[is.na(ov)] <- 0
  b_dt <- data.table::data.table(
    year = as.integer(breach$year[idx]),
    polity_code = as.character(breach$polity_code[idx]),
    level_polity_code = as.character(breach$level_polity_code[idx]),
    item_prod_code = as.integer(breach$item_prod_code[idx]),
    breach_national_ha = data.table::fifelse(mb == "national", ov, 0),
    breach_unit_ha = data.table::fifelse(mb == "unit", ov, 0)
  )
  b_agg <- b_dt[,
    lapply(.SD, sum),
    by = unit_cols,
    .SDcols = c("breach_national_ha", "breach_unit_ha")
  ]
  m <- b_agg[u_keys_dt, on = unit_cols, which = TRUE]
  nat_v <- data.table::fcoalesce(b_agg$breach_national_ha[m], 0)
  unit_v <- if (unit_basis) {
    data.table::fcoalesce(b_agg$breach_unit_ha[m], 0)
  } else {
    rep(NA_real_, n)
  }
  list(national = nat_v, unit = unit_v)
}

.recon_breach_bases <- function() {
  c("national", "unit")
}

# Which basis the redistribution actually ran against. It is a property of
# the run, not of the row, so one value or none: where nothing breached at
# the basis in force, `.apply_capacity_constraint()` omits it from the
# table entirely and the answer is unknown rather than absent.
#
# Two of them in force is a third state, and today's engine cannot reach it
# -- but the report also reads STORED breach tables, and naming one of the
# two would attribute every unit's judgement to a ceiling half of them were
# never judged against. It is unknown too, and said out loud rather than
# folded into the same silent `NA` as "nothing breached".
.recon_in_force <- function(breach) {
  if (nrow(breach) == 0L) {
    return(NA_character_)
  }
  in_force <- unique(breach$mc_basis[dplyr::coalesce(breach$in_force, FALSE)])
  if (length(in_force) > 1L) {
    cli::cli_warn(
      c(
        "The breach table marks {length(in_force)} multi-cropping bases
         in force at once: {.val {in_force}}.",
        x = "The basis is a property of the run, so at most one can be,
             and {.field breach_in_force_basis} is left {.val {NA}}.",
        i = "Rebuild the allocation: {.fn allocate_level_crops} marks the
             one basis the redistribution actually ran against."
      ),
      class = "whep_recon_in_force_ambiguous"
    )
  }
  if (length(in_force) != 1L) {
    return(NA_character_)
  }
  in_force
}

# --- Production-implied shares -----------------------------------------------

# Values where the group reports any, and otherwise the producers' own
# declared shares -- which is all a consented shares-only family ships.
# Never both: a hectare of production and a fraction are not addable.
.recon_production_shares <- function(shares) {
  proto <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    level_polity_code = character(),
    item_prod_code = integer(),
    production_raw = numeric(),
    production_basis = character()
  )
  keep <- !is.na(shares$indicator_used) & shares$indicator_used == "production"
  if (!any(keep)) {
    return(proto)
  }
  idx <- which(keep)
  grp_cols <- .recon_group_cols()
  val <- shares$value[idx]
  sh <- shares$share[idx]
  has_val <- as.integer(!is.na(val))
  has_sh <- as.integer(!is.na(sh))
  dt <- data.table::data.table(
    year = shares$year[idx],
    polity_code = shares$polity_code[idx],
    item_prod_code = shares$item_prod_code[idx],
    .nv = has_val,
    .vs = data.table::fifelse(has_val == 1L, val, 0),
    .nd = has_sh
  )
  agg <- dt[, lapply(.SD, sum), by = grp_cols, .SDcols = c(".nv", ".vs", ".nd")]
  m <- agg[dt[, grp_cols, with = FALSE], on = grp_cols, which = TRUE]
  nv <- agg$.nv[m]
  vs <- agg$.vs[m]
  nd <- agg$.nd[m]

  use_val <- nv > 0L & vs > 0
  use_dec <- !use_val & nd > 0L
  basis <- rep(NA_character_, length(idx))
  basis[use_dec] <- "declared"
  basis[use_val] <- "value"
  raw <- rep(NA_real_, length(idx))
  raw[use_dec] <- sh[use_dec]
  raw[use_val] <- val[use_val] / vs[use_val]

  tibble::new_tibble(
    list(
      year = shares$year[idx],
      polity_code = shares$polity_code[idx],
      level_polity_code = shares$level_polity_code[idx],
      item_prod_code = shares$item_prod_code[idx],
      production_raw = raw,
      production_basis = basis
    ),
    nrow = length(idx)
  )
}

# --- Interior bridges --------------------------------------------------------

.recon_bridges <- function(shares) {
  proto <- tibble::tibble(
    polity_code = character(),
    item_prod_code = integer(),
    n_years_observed = integer(),
    n_years_carried = integer(),
    longest_run = integer(),
    longest_interior_run = integer(),
    interior_run_start = integer(),
    interior_run_end = integer(),
    interior_run_treatment = character()
  )
  area <- .recon_area_rows(shares)
  if (nrow(area) == 0L || all(is.na(area$treatment))) {
    return(proto)
  }
  years <- .recon_series_years(area)
  runs <- .recon_carried_runs(years, area)
  if (nrow(runs) == 0L) {
    return(proto)
  }
  .recon_bridge_summary(runs, years)
}

# A series year is observed when ANY unit observed it. A unit back-cast
# across a year its siblings reported is a unit-level gap, not a gap in
# the (container, item) series the plan asks about.
.recon_series_years <- function(area) {
  dt <- data.table::data.table(
    polity_code = area$polity_code,
    item_prod_code = area$item_prod_code,
    year = area$year,
    observed = as.integer(!is.na(area$treatment) & area$treatment == "observed")
  )
  agg <- dt[,
    lapply(.SD, max),
    by = c("polity_code", "item_prod_code", "year"),
    .SDcols = "observed"
  ]
  data.table::setorderv(agg, c("polity_code", "item_prod_code", "year"))
  data.table::set(agg, j = "observed", value = agg$observed > 0L)
  tibble::new_tibble(as.list(agg), nrow = nrow(agg))
}

.recon_carried_runs <- function(years, area) {
  carried <- years |>
    dplyr::filter(!observed) |>
    dplyr::mutate(
      run_id = cumsum(c(TRUE, diff(year) != 1L)),
      .by = c("polity_code", "item_prod_code")
    )
  if (nrow(carried) == 0L) {
    return(tibble::tibble())
  }
  carried |>
    dplyr::inner_join(
      dplyr::select(
        area,
        "polity_code",
        "item_prod_code",
        "year",
        "treatment"
      ),
      by = c("polity_code", "item_prod_code", "year"),
      relationship = "one-to-many"
    ) |>
    dplyr::summarise(
      run_length = dplyr::n_distinct(year),
      # `first`/`last`, not `min`/`max`: the rows arrive sorted by year
      # within a run, and a bare `min()` on the zero-row slice
      # `dplyr::summarise()` types the column with warns and returns `Inf`.
      run_start = dplyr::first(year),
      run_end = dplyr::last(year),
      treatments = .recon_join_labels(treatment),
      .by = c("polity_code", "item_prod_code", "run_id")
    )
}

.recon_join_labels <- function(labels) {
  unique(dplyr::coalesce(as.character(labels), "<NA>")) |>
    sort(method = "radix") |>
    paste(collapse = "|")
}

# A run is a BRIDGE only with observed years on both sides of it. The
# leading run a pre-seam back-cast produces has none before it, and calling
# that a bridge would claim the series was interpolated across years it was
# never observed in.
.recon_bridge_summary <- function(runs, years) {
  observed <- years |>
    dplyr::filter(observed) |>
    dplyr::summarise(
      first_observed = dplyr::first(year),
      last_observed = dplyr::last(year),
      n_years_observed = dplyr::n(),
      .by = c("polity_code", "item_prod_code")
    )
  marked <- runs |>
    dplyr::left_join(observed, by = c("polity_code", "item_prod_code")) |>
    dplyr::mutate(
      n_years_observed = dplyr::coalesce(n_years_observed, 0L),
      interior = dplyr::coalesce(
        run_start > first_observed & run_end < last_observed,
        FALSE
      )
    )
  dplyr::left_join(
    .recon_run_totals(marked),
    .recon_longest_interior(marked),
    by = c("polity_code", "item_prod_code")
  ) |>
    dplyr::mutate(
      longest_interior_run = dplyr::coalesce(longest_interior_run, 0L)
    ) |>
    dplyr::arrange(polity_code, item_prod_code)
}

.recon_run_totals <- function(marked) {
  dplyr::summarise(
    marked,
    n_years_observed = dplyr::first(n_years_observed),
    n_years_carried = sum(run_length),
    longest_run = max(c(0L, run_length)),
    .by = c("polity_code", "item_prod_code")
  )
}

.recon_longest_interior <- function(marked) {
  marked |>
    dplyr::filter(interior) |>
    dplyr::arrange(polity_code, item_prod_code, dplyr::desc(run_length)) |>
    dplyr::slice_head(n = 1L, by = c("polity_code", "item_prod_code")) |>
    dplyr::select(
      "polity_code",
      "item_prod_code",
      longest_interior_run = "run_length",
      interior_run_start = "run_start",
      interior_run_end = "run_end",
      interior_run_treatment = "treatments"
    )
}
