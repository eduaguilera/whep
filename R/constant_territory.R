# nolint start: object_length_linter.
#' Build a constant-territory time series for a reference year's boundaries
#'
#' @description
#' Estimates a time series of a quantity over a **fixed** set of territorial
#' boundaries — the polities active in `ref_year` — from data reported under
#' the *changing* historical boundaries of each data year.
#'
#' Country borders change over time, so there is no raw constant-territory
#' series: a 1900 figure for "Austria-Hungary" is not a figure for present-day
#' Austria. This function estimates one by spatial reallocation (dasymetric
#' areal interpolation):
#'
#' 1. For each data `year`, the value reported by each source polity is spread
#'    over **that polity's own extent for that year** across a regular grid,
#'    weighted by a `covariate` density (e.g. gridded cropland or population;
#'    uniform = plain areal weighting).
#' 2. The grid is then re-aggregated to the `ref_year` target boundaries: a
#'    target's estimate is the sum of grid mass falling inside it.
#' 3. Target territory **not covered** by any source with data in that year is
#'    *imputed* — its grid cells still carry covariate mass, so they are filled
#'    at a donor intensity (value per unit covariate) rather than left at zero.
#'    The fraction of a target's covariate mass that had to be imputed is
#'    reported as `imputed_share`, an honest confidence signal.
#'
#' The estimate is only as good as the `covariate`: supply the same gridded
#' surface used elsewhere in WHEP spatialization (cropland for crop output,
#' population for demographic series, livestock density for animals). With
#' `covariate = NULL` the method reduces to area-weighted areal interpolation.
#'
#' @param data A data frame of reported values with columns:
#'   - `year`: integer data year.
#'   - `polity_code`: the source polity that reported the value (must be active
#'     in `year` and carry a polygon).
#'   - `value`: numeric value (summed if a polity appears more than once).
#' @param ref_year Integer. Target boundaries are the polities active in this
#'   year, under the validity convention described for `polities`: a polity
#'   does not answer for the year its successor takes over. The same reading
#'   selects the sources of each data year.
#' @param polities An `sf` of polity polygons with `polity_code`, `start_year`,
#'   `end_year` and geometry, plus an **optional** `wiki_status` whose effect is
#'   described below. Defaults to [get_polity_geometries()], which supplies it.
#'   `start_year` is inclusive; `end_year` is **exclusive at a succession** and
#'   **inclusive at the open end**. So 2014 resolves to `"RUS-2014-2025"`,
#'   never to `"RUS-1991-2014"`, while 2025 still resolves to
#'   `"RUS-2014-2025"` because nothing succeeds it. An interval counts as open
#'   when it ends on the last year the supplied table covers and no
#'   later-starting interval of the same polity follows it. Where the table
#'   still carries overlapping intervals for one polity, the interval starting
#'   on the resolved year wins, then the latest-starting one, and finally --
#'   **only when `wiki_status` is supplied** -- a live interval beats a
#'   `"retired"` or `"superseded"` one.
#'
#'   That last key is the one behavioural difference between the two call
#'   styles, and it is stated here rather than left implicit. **Supplying only
#'   the three required columns is legal and keeps the older, status-blind
#'   ordering**, under which a shared start year is decided by nothing at all
#'   and an interval upstream has already replaced can take the year from the
#'   one that replaced it. On the shipped [polities] snapshot that is 1,344
#'   polity-years across 10 polities, of which one moves territory rather than
#'   only a label: 1913 and 1914 resolve to `"MNE-1913-1915"` (0.9923 Mha)
#'   instead of `"MNE-1913-1918"` (1.5893 Mha), a Montenegro 37.6% too small.
#'   Pass `wiki_status` -- as the default does -- to get the live interval.
#'   `wiki_status` never selects which years an interval covers; it breaks a
#'   tie between two intervals that both cover the resolved year.
#' @param covariate `NULL` (uniform density, i.e. area weighting) or a function
#'   `function(centroids_sf, year) -> numeric` returning a non-negative density
#'   per grid-cell centroid (centroids are supplied in `crs_equal_area`).
#' @param resolution Grid cell size, in metres of `crs_equal_area`. Default
#'   25000 (25 km). Smaller is more accurate but slower.
#' @param donor Gap-imputation rule: `"regional"` (default) fills uncovered
#'   target cells at the region-wide value-per-covariate intensity of the
#'   sources with data that year; `"none"` leaves them at zero (covered-only).
#' @param crs_equal_area EPSG code of an equal-area CRS used for gridding and
#'   areas. Default 6933 (NSIDC EASE-Grid 2.0 Global).
#' @param max_cells Safety cap on grid cells per year (default 2e6). Aborts if
#'   the source/target extent would exceed it (usually a stray continent-scale
#'   target); restrict `polities`, coarsen `resolution`, or raise this.
#' @param verbose Logical; emit progress/warnings.
#'
#' @return A tibble, one row per (`ref_year`-target, data `year`):
#'   - `target_polity_code`, `year`
#'   - `value`: constant-territory estimate (`covered + imputed`)
#'   - `covered`: mass from cells overlapping a source with data
#'   - `imputed`: mass added for uncovered cells
#'   - `imputed_share`: covariate fraction imputed (0 = fully observed)
#'   - `n_sources`: number of source polities contributing that year
#'   - `unallocated`: total reported value from sources that could not be placed
#'     on the grid that year (constant within a year; 0 when all were placed).
#'     Kept out of `covered`/`imputed` so it is neither smeared nor lost.
#'
#' @examples
#' # Self-contained toy: two adjacent square polities. Only "P1" reports a
#' # value in 1900, so when the series is rebuilt onto the boundaries active in
#' # `ref_year` 2000 (both polities), "P2" is imputed from "P1"'s intensity.
#' # `sf` is a suggested dependency, so the example runs only when it is there.
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   make_square <- function(xmin, ymin, side) {
#'     sf::st_polygon(list(rbind(
#'       c(xmin, ymin),
#'       c(xmin + side, ymin),
#'       c(xmin + side, ymin + side),
#'       c(xmin, ymin + side),
#'       c(xmin, ymin)
#'     )))
#'   }
#'   polities <- sf::st_sf(
#'     polity_code = c("P1", "P2"),
#'     start_year = c(1800L, 1800L),
#'     end_year = c(2025L, 2025L),
#'     geometry = sf::st_sfc(
#'       make_square(0, 0, 2),
#'       make_square(2, 0, 2),
#'       crs = 4326
#'     )
#'   )
#'   reported <- tibble::tibble(
#'     year = 1900L,
#'     polity_code = "P1",
#'     value = 100
#'   )
#'   build_constant_territory_series(
#'     reported,
#'     ref_year = 2000,
#'     polities = polities,
#'     resolution = 50000,
#'     verbose = FALSE
#'   )
#' }
#' @export
build_constant_territory_series <- function(
  data,
  ref_year,
  polities = NULL,
  covariate = NULL,
  resolution = 25000,
  donor = c("regional", "none"),
  crs_equal_area = 6933,
  max_cells = 2e6,
  verbose = TRUE
) {
  # Every step below is `sf::`, so fail with an instruction rather than with a
  # bare "there is no package called 'sf'" from the first namespace call.
  rlang::check_installed("sf", "to reallocate values across polity polygons.")
  donor <- rlang::arg_match(donor)
  required <- c("year", "polity_code", "value")
  .ct_validate_args(
    data = data,
    required = required,
    ref_year = ref_year,
    covariate = covariate,
    resolution = resolution,
    max_cells = max_cells,
    verbose = verbose
  )

  orig_data <- data
  if (is.null(polities)) {
    polities <- get_polity_geometries()
  }
  orig_polities <- polities
  .ct_validate_polities(polities)

  # `wiki_status` is carried through when the caller supplies it, because
  # `.active_polities()` tie-breaks on it (DA-29) and dropping it here would
  # silently downgrade the DEFAULT table -- `get_polity_geometries()` publishes
  # the column -- to the status-blind ordering documented for a caller who
  # supplies only the three required columns.
  keep <- c("polity_code", "start_year", "end_year")
  polities <- polities[, c(keep, intersect("wiki_status", names(polities)))]
  # Only polities with a non-missing code and polygon can host or receive mass.
  polities <- polities[
    !sf::st_is_empty(polities) & !is.na(polities$polity_code),
  ]
  polities$polity_code <- .ct_code_chr(polities$polity_code)
  if (nrow(polities) > 0L) {
    polities <- sf::st_make_valid(sf::st_transform(polities, crs_equal_area))
    polities <- polities[!sf::st_is_empty(polities), ]
  }
  polities$.ct_row_id <- seq_len(nrow(polities))

  # `end_year` is EXCLUSIVE at a succession (see [polities]), so such a period
  # covers `start_year:(end_year - 1)`. Reading it inclusively made a polity and
  # its successors all active in the hand-over year -- 238 polities carry a
  # polygon in 1993 on that reading, Czechoslovakia on top of Czechia and
  # Slovakia, and 453 extra active polity-years over 1850-2024. Since
  # `.assign_polity()` gives each cell exactly one source and one target, the
  # dissolved predecessor was capturing the cells its successors should have
  # received. `.active_polities()` below applies that rule together with DA-24's
  # open end and the same-polity dedupe.
  #
  # The open-end flag is computed ONCE on the whole table: whether an interval is
  # succeeded is a property of the table, and the per-year source subset below
  # would hide the successor and reopen a genuinely dissolved epoch.
  open_ended <- .open_ended_intervals(
    polities$start_year,
    polities$end_year,
    .polity_family(polities$polity_code)
  )

  target <- .active_polities(polities, ref_year, open_ended = open_ended)
  if (nrow(target) == 0L) {
    covered <- .ct_covered_range(polities)
    cli::cli_abort(c(
      "No polities with a polygon are active in `ref_year` = {ref_year}.",
      "i" = "`end_year` is exclusive at a succession, so an interval ending in {ref_year} does not cover it unless nothing succeeds it. Covered years: {covered}."
    ))
  }

  data <- tibble::new_tibble(.subset(data, required), nrow = nrow(data))
  data <- data[!is.na(data$value), , drop = FALSE]
  if (any(!is.finite(data$year))) {
    cli::cli_abort(
      "{.field data$year} must not contain missing or non-finite values."
    )
  }
  data$polity_code <- .ct_code_chr(data$polity_code)
  years <- sort(unique(data$year))
  results <- vector("list", length(years))
  target_bbox <- sf::st_bbox(target)
  target_crs <- sf::st_crs(target)
  is_longlat <- isTRUE(sf::st_is_longlat(target))
  year_rows <- split(seq_len(nrow(data)), data$year)
  grid_cache <- new.env(parent = emptyenv())
  pol_codes <- polities$polity_code

  for (k in seq_along(years)) {
    y <- years[k]
    dy <- data[year_rows[[as.character(y)]], , drop = FALSE]
    na_code <- is.na(dy$polity_code)
    na_unalloc <- if (any(na_code)) sum(dy$value[na_code], na.rm = TRUE) else 0
    dy_valid <- if (any(na_code)) dy[!na_code, , drop = FALSE] else dy

    # Restrict to the reported polities BEFORE resolving the year: the caller
    # named these codes, so a same-polity tie must never discard one of them in
    # favour of an interval nobody reported.
    reported <- !is.na(pol_codes) & pol_codes %in% dy_valid$polity_code
    src <- .active_polities(
      polities[reported, ],
      y,
      open_ended = open_ended[reported]
    )

    if (nrow(src) == 0L) {
      if (verbose) {
        cli::cli_warn(
          "Year {y}: no source polity with a polygon is active for the reported data; skipped."
        )
      }
      next
    }
    if (any(na_code) && verbose) {
      cli::cli_warn(
        "Year {y}: {sum(na_code)} reported row{?s} ha{?s/ve} missing `polity_code` and cannot be placed."
      )
    }
    # report data polities that cannot be placed (no active polygon this year)
    unplaced <- setdiff(unique(dy_valid$polity_code), src$polity_code)
    if (length(unplaced) && verbose) {
      cli::cli_warn(
        "Year {y}: {length(unplaced)} reported polit{?y/ies} have no active polygon and are dropped: {.val {unplaced}}."
      )
    }

    vmap_mat <- rowsum(
      dy_valid$value,
      group = dy_valid$polity_code,
      na.rm = TRUE
    )
    vmap <- stats::setNames(as.numeric(vmap_mat[, 1L]), rownames(vmap_mat))

    # ---- grid the region covering sources + targets ----
    bb <- .ct_union_bbox(sf::st_bbox(src), target_bbox, target_crs)
    entry <- .ct_get_grid_entry(
      grid_cache,
      bb,
      target,
      resolution,
      max_cells,
      is_longlat,
      y
    )
    centroids <- entry$centroids
    cell_area <- entry$cell_area
    tgt_vec <- entry$tgt
    n_cells <- length(cell_area)

    # covariate density per cell (uniform if NULL)
    if (is.null(covariate)) {
      dens <- rep(1, n_cells)
    } else {
      raw_dens <- covariate(centroids, y)
      if (
        !is.numeric(raw_dens) &&
          !(is.logical(raw_dens) && all(is.na(raw_dens)))
      ) {
        cli::cli_abort(
          "`covariate` must return a numeric vector, not {.obj_type_friendly {raw_dens}}."
        )
      }
      dens <- as.numeric(raw_dens)
      if (length(dens) != n_cells) {
        cli::cli_abort(
          "`covariate` returned {length(dens)} values; expected {n_cells}."
        )
      }
      if (any(is.infinite(dens))) {
        cli::cli_abort(
          "`covariate` returned infinite values for year {y}."
        )
      }
      dens[is.na(dens) | dens < 0] <- 0
    }
    w <- cell_area * dens

    # assign each cell to a source polity (year y), reusing cached assignments
    # when the active source polygon set and grid bounding box repeat.
    src_vec <- .ct_get_src_assign(entry$src_cache, centroids, src)

    # ---- source intensities: value per unit covariate over each source's extent ----
    has_data <- !is.na(src_vec) & src_vec %in% names(vmap)
    if (any(has_data)) {
      d_mat <- rowsum(w[has_data], group = src_vec[has_data], reorder = FALSE)
      d_vals <- as.numeric(d_mat[, 1L])
      d_names <- rownames(d_mat)
      pos <- !is.na(d_vals) & d_vals > 0
      placeable <- d_names[pos]
      denom_p <- d_vals[pos]
    } else {
      placeable <- character(0L)
      denom_p <- numeric(0L)
    }
    # a source with data but zero gridded weight (too small for the grid, or no
    # covariate density over its extent) cannot be placed. Keep it out of the
    # intensity map, the covered set and the donor pool so its value is neither
    # smeared over gap cells nor silently lost; report it as `unallocated`.
    starved_all <- setdiff(names(vmap), placeable)
    starved_grid <- setdiff(intersect(names(vmap), src$polity_code), placeable)
    unallocated <- na_unalloc +
      sum(vmap[match(starved_all, names(vmap))], na.rm = TRUE)
    if (length(starved_grid) && verbose) {
      cli::cli_warn(
        "Year {y}: {length(starved_grid)} source{?s} smaller than the grid resolution; refine `resolution` to capture {.val {starved_grid}}."
      )
    }
    v_placeable <- unname(vmap[match(placeable, names(vmap))])
    intensity <- if (length(placeable) > 0L) {
      v_placeable / denom_p
    } else {
      numeric(0L)
    }
    s_idx <- match(src_vec, placeable)
    has_data <- !is.na(s_idx)
    e <- rep(NA_real_, n_cells)
    if (any(has_data)) {
      e[has_data] <- w[has_data] * intensity[s_idx[has_data]]
    }

    # ---- donor intensity for uncovered target cells ----
    tot_value <- sum(v_placeable, na.rm = TRUE) # value actually distributed
    tot_w_data <- sum(w[has_data], na.rm = TRUE)
    i_donor <- if (donor == "regional" && tot_w_data > 0) {
      tot_value / tot_w_data
    } else {
      0
    }

    # ---- re-aggregate to target boundaries ----
    t_idx <- which(!is.na(tgt_vec))
    if (length(t_idx) == 0L) {
      next
    }
    t_tgt <- tgt_vec[t_idx]
    t_w <- w[t_idx]
    t_e <- e[t_idx]
    is_gap <- is.na(t_e)
    agg_mat <- cbind(
      w_total = t_w,
      covered = dplyr::if_else(is_gap, 0, t_e),
      gap_w = dplyr::if_else(is_gap, t_w, 0)
    )
    sums <- rowsum(agg_mat, group = t_tgt, reorder = TRUE, na.rm = TRUE)
    w_total <- unname(sums[, 1L])
    covered <- unname(sums[, 2L])
    gap_w <- unname(sums[, 3L])
    imputed <- gap_w * i_donor
    n_t <- nrow(sums)
    df <- tibble::new_tibble(
      list(
        target_polity_code = rownames(sums),
        year = rep.int(y, n_t),
        value = covered + imputed,
        covered = covered,
        imputed = imputed,
        imputed_share = dplyr::if_else(w_total > 0, gap_w / w_total, NA_real_),
        n_sources = rep.int(length(placeable), n_t),
        unallocated = rep(unallocated, n_t)
      ),
      nrow = n_t
    )
    results[[k]] <- df

    if (verbose) {
      cli::cli_progress_step(
        "Year {y}: {nrow(df)} target{?s}, {length(placeable)} source{?s}, mean imputed_share {if (all(is.na(df$imputed_share))) NA_real_ else round(mean(df$imputed_share, na.rm = TRUE), 3)}",
        .auto_close = TRUE
      )
    }
  }

  non_null <- Filter(Negate(is.null), results)
  if (length(non_null) == 0L) {
    empty <- tibble::tibble(
      target_polity_code = character(),
      year = integer(),
      value = double(),
      covered = double(),
      imputed = double(),
      imputed_share = double(),
      n_sources = integer(),
      unallocated = double()
    )
    return(whep_carry_access(empty, orig_data, orig_polities))
  }
  out_dt <- data.table::rbindlist(non_null, use.names = TRUE)
  out <- tibble::new_tibble(
    .subset(out_dt, seq_along(out_dt)),
    nrow = nrow(out_dt)
  )
  whep_carry_access(out, orig_data, orig_polities)
}

.ct_validate_args <- function(
  data,
  required,
  ref_year,
  covariate,
  resolution,
  max_cells,
  verbose
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    cli::cli_abort("`data` is missing column{?s}: {.field {missing}}.")
  }
  if (!is.numeric(data$year)) {
    cli::cli_abort("{.field data$year} must be numeric.")
  }
  val <- data$value
  val_ok <- is.numeric(val) || (is.logical(val) && all(is.na(val)))
  if (!val_ok) {
    cli::cli_abort("{.field data$value} must be numeric.")
  }
  if (is.numeric(val) && any(is.infinite(val))) {
    cli::cli_abort("{.field data$value} must not contain infinite values.")
  }
  if (!is.numeric(ref_year) || length(ref_year) != 1L || !is.finite(ref_year)) {
    cli::cli_abort("{.arg ref_year} must be a single finite number.")
  }
  if (!is.null(covariate) && !is.function(covariate)) {
    cli::cli_abort(
      "`covariate` must be NULL or a function(centroids_sf, year)."
    )
  }
  if (
    !is.numeric(resolution) ||
      length(resolution) != 1L ||
      !is.finite(resolution) ||
      resolution <= 0
  ) {
    cli::cli_abort("{.arg resolution} must be a single positive finite number.")
  }
  if (
    !is.numeric(max_cells) ||
      length(max_cells) != 1L ||
      is.na(max_cells) ||
      max_cells <= 0
  ) {
    cli::cli_abort("{.arg max_cells} must be a single positive number.")
  }
  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
    cli::cli_abort("{.arg verbose} must be {.val TRUE} or {.val FALSE}.")
  }
  invisible(NULL)
}

.ct_validate_polities <- function(polities) {
  if (!inherits(polities, "sf")) {
    cli::cli_abort("{.arg polities} must be an {.cls sf} object.")
  }
  keep <- c("polity_code", "start_year", "end_year")
  missing_pol <- setdiff(keep, names(polities))
  if (length(missing_pol)) {
    cli::cli_abort("`polities` is missing column{?s}: {.field {missing_pol}}.")
  }
  if (!is.numeric(polities$start_year) || !is.numeric(polities$end_year)) {
    cli::cli_abort(
      "{.field polities$start_year} and {.field polities$end_year} must be numeric."
    )
  }
  if (is.na(sf::st_crs(polities))) {
    cli::cli_abort("{.arg polities} must have a defined CRS.")
  }
  invisible(NULL)
}

.ct_covered_range <- function(polities) {
  if (nrow(polities) == 0L) {
    return("none, since no supplied polity carries a polygon")
  }
  fin_start <- polities$start_year[is.finite(polities$start_year)]
  fin_end <- polities$end_year[is.finite(polities$end_year)]
  if (length(fin_start) == 0L || length(fin_end) == 0L) {
    return("none, since no supplied polity has finite year bounds")
  }
  paste0(min(fin_start), "-", max(fin_end))
}

.ct_code_chr <- function(x) {
  if (length(x) == 0L) {
    return(character(0L))
  }
  if (is.character(x)) {
    return(x)
  }
  if (is.integer(x)) {
    return(as.character(x))
  }
  if (is.numeric(x)) {
    out <- rep(NA_character_, length(x))
    whole <- is.finite(x) & x == trunc(x) & abs(x) < 1e15
    if (any(whole)) {
      out[whole] <- sprintf("%.0f", x[whole])
    }
    other <- !is.na(x) & !whole
    if (any(other)) {
      out[other] <- as.character(x[other])
    }
    return(out)
  }
  as.character(x)
}

.ct_union_bbox <- function(bb1, bb2, crs) {
  sf::st_bbox(
    c(
      xmin = min(bb1[["xmin"]], bb2[["xmin"]]),
      ymin = min(bb1[["ymin"]], bb2[["ymin"]]),
      xmax = max(bb1[["xmax"]], bb2[["xmax"]]),
      ymax = max(bb1[["ymax"]], bb2[["ymax"]])
    ),
    crs = crs
  )
}

.ct_get_grid_entry <- function(
  cache,
  bb,
  target,
  resolution,
  max_cells,
  is_longlat,
  y
) {
  key <- rlang::hash(list(
    xmin = bb[["xmin"]],
    ymin = bb[["ymin"]],
    xmax = bb[["xmax"]],
    ymax = bb[["ymax"]],
    resolution = resolution,
    is_longlat = is_longlat
  ))
  if (exists(key, envir = cache, inherits = FALSE)) {
    return(get(key, envir = cache, inherits = FALSE))
  }
  dx <- as.numeric(bb[["xmax"]] - bb[["xmin"]])
  dy <- as.numeric(bb[["ymax"]] - bb[["ymin"]])
  if (!is.finite(dx) || !is.finite(dy) || dx <= 0 || dy <= 0) {
    empty_cen <- sf::st_sf(
      cell_id = integer(0L),
      geometry = sf::st_sfc(crs = sf::st_crs(target))
    )
    entry <- list(
      centroids = empty_cen,
      cell_area = numeric(0L),
      tgt = character(0L),
      src_cache = new.env(parent = emptyenv())
    )
    if (length(ls(cache, all.names = TRUE)) >= 8L) {
      rm(list = ls(cache, all.names = TRUE), envir = cache)
    }
    assign(key, entry, envir = cache)
    return(entry)
  }
  # Guard in CRS units matching `sf::st_make_grid()` (handles both projected
  # metres and geographic degrees, and catches thin strips).
  n_est <- ceiling(dx / resolution) * ceiling(dy / resolution)
  if (n_est > max_cells) {
    cli::cli_abort(c(
      "Year {y}: the source/target extent implies ~{prettyNum(round(n_est), big.mark = ',')} grid cells (> `max_cells` = {prettyNum(max_cells, big.mark = ',')}).",
      "i" = "Restrict `polities`/`data` to the relevant region, use a coarser `resolution`, or raise `max_cells`."
    ))
  }
  region <- sf::st_as_sfc(bb)
  if (!is_longlat) {
    pts <- sf::st_make_grid(region, cellsize = resolution, what = "centers")
    centroids <- sf::st_sf(cell_id = seq_along(pts), geometry = pts)
    cell_area <- rep(as.numeric(resolution)^2, length(pts))
  } else {
    cells <- sf::st_make_grid(region, cellsize = resolution, what = "polygons")
    cells <- sf::st_sf(cell_id = seq_along(cells), geometry = cells)
    centroids <- sf::st_sf(
      cell_id = cells$cell_id,
      geometry = sf::st_centroid(sf::st_geometry(cells))
    )
    cell_area <- as.numeric(sf::st_area(cells))
  }
  tgt <- .assign_polity(centroids, target)
  entry <- list(
    centroids = centroids,
    cell_area = cell_area,
    tgt = tgt,
    src_cache = new.env(parent = emptyenv())
  )
  # Bound cache entries so distinct per-year bboxes never accumulate memory.
  if (length(ls(cache, all.names = TRUE)) >= 8L) {
    rm(list = ls(cache, all.names = TRUE), envir = cache)
  }
  assign(key, entry, envir = cache)
  entry
}

.ct_get_src_assign <- function(src_cache, centroids, src) {
  key_obj <- if (rlang::has_name(src, ".ct_row_id")) {
    src$.ct_row_id
  } else {
    list(
      code = src$polity_code,
      start = if (rlang::has_name(src, "start_year")) src$start_year,
      end = if (rlang::has_name(src, "end_year")) src$end_year
    )
  }
  key <- rlang::hash(key_obj)
  if (exists(key, envir = src_cache, inherits = FALSE)) {
    return(get(key, envir = src_cache, inherits = FALSE))
  }
  assigned <- .assign_polity(centroids, src)
  if (length(ls(src_cache, all.names = TRUE)) >= 8L) {
    rm(list = ls(src_cache, all.names = TRUE), envir = src_cache)
  }
  assign(key, assigned, envir = src_cache)
  assigned
}
# nolint end

# The epoch-independent part of a polity code: "RUS-1991-2014" -> "RUS",
# "AZE-SSR-1920-1991" -> "AZE-SSR". Only the trailing year pair is stripped, and
# no date is ever read from here: `start_year`/`end_year` are authoritative
# because 2 of the 749 codes disagree with their own columns (`NNG-1949-1963`
# ends in 1969, `TAN-1922-1964` in 1961).
.polity_family <- function(polity_code) {
  if (length(polity_code) > 512L) {
    u <- unique(polity_code)
    u_fam <- sub("-[0-9]+-[0-9]+$", "", u, perl = TRUE)
    return(u_fam[match(polity_code, u)])
  }
  sub("-[0-9]+-[0-9]+$", "", polity_code, perl = TRUE)
}

# WHICH ROWS ARE DEAD, stated once for the whole package. `"retired"` and
# `"superseded"` mark a row upstream has replaced; it stays published so a code
# already held in older output remains resolvable, but it must never be a
# resolution TARGET. `data-raw/table_mappings.R` filters the crosswalk on
# exactly this, `resolve_polity_label()` filters its inference routes on it,
# `.pcs_prepare_polities()` filters the producer's population on it, and
# `.active_polities()` tie-breaks on it (DA-29).
#
# `%in%` never returns NA, so an unknown status (`NA`, or the constant NA a
# caller supplying no `wiki_status` column gets) reads as LIVE. That is what
# makes the column optional without a branch: with every row equally live the
# extra ranking key below is constant and cannot reorder anything.
.polity_is_live <- function(wiki_status) {
  !wiki_status %in% c("retired", "superseded")
}

# THE CONVENTION (DA-24), stated once here and referred to from every other
# resolver: `start_year` is inclusive; `end_year` is EXCLUSIVE at a succession
# and INCLUSIVE at the open end.
#
# Exclusive at a succession, because 2014 belongs to "RUS-2014-2025" and never
# to "RUS-1991-2014". An inclusive end bound makes both epochs active on every
# boundary year, and `.assign_polity()` then hands every cell to whichever
# sorts first -- always the dissolved predecessor -- so the successor receives
# no row at all.
#
# Inclusive at the open end, because an interval nothing succeeds ends where
# the table's coverage ends, not at a boundary between two epochs: no
# double-count is possible there, and a uniformly exclusive read would make the
# current year unrepresentable (all 229 open intervals end in 2025, so 2024
# would be the last covered year).
.open_ended_intervals <- function(start_year, end_year, group) {
  n <- length(end_year)
  if (length(start_year) != n || length(group) != n) {
    cli::cli_abort(
      "`start_year`, `end_year`, and `group` must have the same length."
    )
  }
  open <- rep(FALSE, n)
  if (n == 0L || all(is.na(end_year))) {
    return(open)
  }
  ok_start <- is.numeric(start_year) ||
    (is.logical(start_year) && all(is.na(start_year)))
  if (!ok_start || !is.numeric(end_year)) {
    cli::cli_abort("`start_year` and `end_year` must be numeric.")
  }
  # Both conditions come from the data, never from a hardcoded year, so the
  # rule follows upstream when the intervals are extended. Only intervals that
  # REACH the domain end (and have a non-inverted span) can succeed one another
  # there, so a sibling starting later but ending earlier -- or an inverted
  # interval -- is not a successor and must not punch a one-year hole in a
  # polity that is otherwise continuous.
  max_end <- max(end_year, na.rm = TRUE)
  valid_span <- is.na(start_year) | start_year <= end_year
  at_end <- which(!is.na(end_year) & end_year == max_end & valid_span)
  keys <- as.character(group)[at_end]
  # A row whose group is unknown keeps the strict exclusive read.
  at_end <- at_end[!is.na(keys)]
  keys <- keys[!is.na(keys)]
  if (length(at_end) == 0L) {
    return(open)
  }
  # The successor condition is load-bearing: 8 polities in the shipped 749-row
  # table carry two intervals ending on the domain end (`AGO-1816-2025` beside
  # `AGO-1975-2025`; also ARG, BLZ, BRA, CAN, GRC, IRQ, ROU), so 237 intervals
  # end there but only 229 are open. A bare "end_year is the maximum" test would
  # open BOTH of each pair and count the terminal year twice. It is also the
  # test that keeps agreeing with upstream's own `successor` column as the
  # horizon moves. With no group repeated, every interval
  # here is its own group maximum, so the branch below is exactly the general
  # case and skips a group-wise pass that costs ~1.3 s on a 70k-row grid.
  if (anyDuplicated(keys) == 0L) {
    open[at_end] <- TRUE
    return(open)
  }
  starts <- as.numeric(start_year[at_end])
  starts[is.na(starts)] <- -Inf
  dt <- data.table::data.table(k = keys, s = starts)
  mx <- dt[, lapply(.SD, max), by = "k", .SDcols = "s"]
  open[at_end] <- starts >= mx$s[match(keys, mx$k)]
  open
}

# TRUE where an interval covers `yr` under the convention above. `group` is
# evaluated lazily and only touched on a terminal year, so callers may pass an
# expression that is expensive to build. `open_ended` short-circuits that
# derivation with a flag computed elsewhere.
.covers_year <- function(start_year, end_year, group, yr, open_ended = NULL) {
  if (!is.numeric(yr) || length(yr) != 1L || is.na(yr)) {
    cli::cli_abort("`yr` must be a single non-missing numeric value.")
  }
  n <- length(end_year)
  if (length(start_year) != n) {
    cli::cli_abort("`start_year` and `end_year` must have the same length.")
  }
  ok_start <- is.numeric(start_year) ||
    (is.logical(start_year) && all(is.na(start_year)))
  ok_end <- is.numeric(end_year) ||
    (is.logical(end_year) && all(is.na(end_year)))
  if (!ok_start || !ok_end) {
    cli::cli_abort("`start_year` and `end_year` must be numeric.")
  }
  if (!is.null(open_ended) && length(open_ended) != n) {
    cli::cli_abort(
      "`open_ended` must have the same length as `start_year` and `end_year`."
    )
  }
  covered <- !is.na(start_year) &
    !is.na(end_year) &
    start_year <= yr &
    yr < end_year
  at_end <- !is.na(start_year) & !is.na(end_year) & end_year == yr
  if (!any(at_end)) {
    return(covered)
  }
  if (is.null(open_ended)) {
    open_ended <- .open_ended_intervals(start_year, end_year, group)
  }
  open_ok <- !is.na(open_ended) & open_ended
  covered | (start_year <= yr & at_end & open_ok)
}

# Rows of `polities` valid in `yr` under the convention above. `open_ended` is
# the open-end flag of the FULL table, aligned to `polities` rows; pass it
# whenever `polities` is a subset, because whether an interval is succeeded is
# a property of the whole table and a subset can hide the successor. Left NULL,
# it is derived from `polities` itself.
# Where the table still carries overlapping intervals for one polity, keep a
# single interval per polity, tie-broken on the latest start exactly as
# `.add_polity_columns_dt()` does in `R/polities.R`. The dedupe is not
# hypothetical housekeeping: `get_polity_geometries()` returns every row
# regardless of `wiki_status`, and on the shipped 749-row table 703 rows carry a
# polygon and 2,134 polity-years across 23 families have two intervals of one
# polity active at once (`GRC-1830-1913` alongside `GRC-1881-1913`,
# `PER-1825-1909` alongside `PER-1825-1884`). Without the dedupe both come back
# and `.assign_polity()` keeps whichever sorts first, which is always the
# dissolved predecessor because `X-a-b` precedes `X-b-c` lexically; the
# successor then gets no row at all and every cell outside the predecessor's
# smaller extent is dropped, so mass is lost and not merely relabelled.
# Restricting to live, non-aggregate rows leaves 0 such polity-years on this
# vintage (it was 86 across MNE and PER on the 740-row one), so the overlap is
# now entirely between a live interval and a retired or superseded one -- which
# is why the last key of the ranking is `wiki_status`.
.active_polities <- function(polities, yr, open_ended = NULL) {
  # Row-subsetting an `sf` data frame requires `[.sf` / `[.sfc` registered when
  # the suggested `sf` namespace loads (whep#620); otherwise `[.data.frame`
  # strips `sfc` class from the geometry column.
  if (inherits(polities, "sf") && !.sf_namespace_available()) {
    cli::cli_abort(
      c(
        "Package {.pkg sf} is required to subset {.cls sf} polity geometries.",
        i = "Install {.pkg sf}, or drop the geometry column before resolving active polities."
      ),
      class = "whep_sf_required"
    )
  }
  covers <- .covers_year(
    polities$start_year,
    polities$end_year,
    .polity_family(polities$polity_code),
    yr,
    open_ended = open_ended
  )
  active <- polities[which(covers), ]
  if (nrow(active) < 2L) {
    return(whep_carry_access(active, polities))
  }
  family <- .polity_family(active$polity_code)
  # `exact_start` is redundant under the filter above -- `start_year <= yr`
  # makes an exact start the maximum start -- and is kept because it states the
  # boundary-year rule the tests assert, not as live logic. `R/polities.R`
  # dropped its own copy for the same reason (there it was not merely redundant
  # but unreachable, the non-equi join having overwritten `join_start_year`), so
  # the surviving decision on both paths is the latest start.
  exact_start <- !is.na(active$start_year) & active$start_year == yr
  # DA-29: ON A SHARED START YEAR, A LIVE INTERVAL BEATS A DEAD ONE. Without
  # this key the winner of a shared start is decided by nothing at all, and a
  # `retired`/`superseded` row can take the year from the live row that replaced
  # it: measured on the shipped 749-row table, 1,344 polity-years across 10
  # polities resolved to a dead interval, and `MNE-1913-1915` (retired, 0.9923
  # Mha) beat `MNE-1913-1918` (draft, 1.5893 Mha), so 1913 and 1914 resolved to
  # a Montenegro 37.6% too small. It is the same principle the producer already
  # applies by filtering dead rows out entirely (DA-7); this was the one place
  # left where a dead row could win.
  #
  # IT RANKS BELOW THE START YEAR, not above it. A later start is a more
  # specific epoch, and letting status outrank it resurrects a superseded WIDER
  # period over the narrower one that succeeded it -- the C2 defect in reverse.
  # Measured: ranking status above the start year would additionally move
  # `BLX-1921-1999` -> `BLX-1850-1999` (77 years) and `IDN-1889-1945` ->
  # `IDN-1800-1945` (55 years), replacing each with a broader epoch upstream
  # deliberately narrowed.
  #
  # `wiki_status` is OPTIONAL: it is not among the three columns a caller must
  # supply, and where it is absent every row reads as live, so this key is
  # constant and the ordering is exactly the one that stood before.
  dead <- !.polity_is_live(.polity_status_or_na(active))
  ranked <- order(family, !exact_start, -active$start_year, dead)
  out <- active[ranked, ][!duplicated(family[ranked]), ]
  whep_carry_access(out, polities)
}

# `wiki_status` for a polity table that need not carry it. Returns the constant
# NA vector when the column is absent, which `.polity_is_live()` reads as live.
.polity_status_or_na <- function(polities) {
  if (rlang::has_name(polities, "wiki_status")) {
    return(polities$wiki_status)
  }
  rep(NA_character_, nrow(polities))
}

# Assign each centroid to the polity whose polygon contains it. Returns a
# character vector aligned to `centroids` order (NA where no polygon, first
# match where polygons overlap). The code is coerced to character so that all
# downstream keying is by name, never by numeric position (see issue #209).
.assign_polity <- function(centroids, polys) {
  n <- nrow(centroids)
  out <- rep(NA_character_, n)
  if (n == 0L || nrow(polys) == 0L) {
    return(out)
  }
  hits <- sf::st_within(centroids, polys)
  lens <- lengths(hits)
  has <- which(lens > 0L)
  if (length(has) > 0L) {
    n_has <- length(has)
    starts <- if (n_has == 1L) {
      1L
    } else {
      cumsum(c(1L, lens[has[-n_has]]))
    }
    first_poly <- unlist(hits[has], use.names = FALSE)[starts]
    out[has] <- .ct_code_chr(polys$polity_code[first_poly])
  }
  out
}
