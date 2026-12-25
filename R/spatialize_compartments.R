# S-A6 acceptance note -- what polycell keying does and does not deliver.
#
# ACHIEVED in the spatialization engines. Every ALLOCATION is keyed on the
# polycell: the crop engine forms its share denominators over
# `(area_code, item_prod_code)` and the livestock engine over `area_code`, so a
# national total is spread only across cells that polity actually holds, and a
# cell shared by two polities delivers to each only what its own compartment
# carries. Capacity, redistribution and CFT aggregation group on
# `.compartment_cell_cols()`, and `.compartment_join_cols()` now ABORTS rather
# than silently falling back to a `(lon, lat)` join, which across a polycell
# grid is many-to-many.
#
# IRREDUCIBLE, and stated rather than papered over. Every DRIVER layer -- LUH2
# cropland, LUH2 pasture/rangeland, GLW3 density, grass NPP, the manure
# reference pattern -- exists only per physical cell, so it is joined on
# `(lon, lat)` and split by `cell_area_frac`. Two polycells in one cell
# therefore share one cropland density, one grass productivity and one GLW3
# density. This is the driver-resolution limit the unit was never going to fix
# (plan "What the polycell does not fix"); it is a resolution loss, NOT
# cross-border contamination, because the share denominator is per polity.
# Q-S2's GLW3 case is the literal instance: `density * cell_area_frac` splits a
# cell's heads pro rata, and pro rata is the only estimator available at 0.5
# degrees. Do not read S-A6 as closing this.
#
# STILL OPEN, deliberately: the capacity ceiling is soft. See
# `.warn_capacity_breach()`.

#' Names that carry the polity's share of a physical cell.
#'
#' A partition of one cell across the polities that overlap it, summing to 1.
#' `cell_area_frac` is canonical; the others are what live producers already
#' write for the SAME quantity (`build_cell_polity()` writes `polity_frac`).
#' Precedence is the listed order, so an explicit `cell_area_frac` wins.
#' @noRd
.polity_share_cols <- function() {
  c("cell_area_frac", "polity_frac", "area_frac", "country_frac")
}

#' Names that look like a cell fraction but are a different quantity.
#'
#' `landfrac` was in the alias list until C8. It is the LPJmL/GADM **land**
#' fraction of a cell: one value per cell, identical for every polity in it,
#' and not a partition -- read as a share it hands each polity of a border cell
#' the same fraction, so the cell is delivered once per polity instead of once.
#' Refusing these is the other half of S-A5: aborting on a *missing* share is
#' not enough if a different quantity can still be silently reinterpreted.
#' @noRd
.non_share_frac_cols <- function() {
  c("landfrac", "land_frac", "land_fraction", "cell_land_frac", "icwtr")
}

#' Normalise a country grid for polity-compartment spatialization.
#'
#' S-A5. A grid with no polity share is REFUSED. It used to default to
#' `cell_area_frac = 1`, which is exactly how the centroid crosswalk
#' (`lon`, `lat`, `area_code` only) gave a border cell wholly to one polity
#' while every conservation check still passed (EA4).
#' @noRd
.normalize_country_grid <- function(country_grid, arg = "country_grid") {
  .check_columns(country_grid, c("lon", "lat"), arg)
  has_polity <- rlang::has_name(country_grid, "polity_code")
  has_area <- rlang::has_name(country_grid, "area_code")
  if (!has_polity && !has_area) {
    .check_columns(country_grid, c("lon", "lat", "polity_code"), arg)
  }

  country_grid <- tibble::as_tibble(country_grid)
  .check_level_columns(country_grid, arg)
  frac_col <- intersect(.polity_share_cols(), names(country_grid))
  if (length(frac_col) == 0L) {
    .abort_missing_polity_share(country_grid, arg)
  }
  if (frac_col[[1L]] != "cell_area_frac") {
    country_grid <- dplyr::mutate(
      country_grid,
      cell_area_frac = .data[[frac_col[[1L]]]]
    )
  }

  if (has_area) {
    country_grid$area_code <- as.integer(country_grid$area_code)
  }
  country_grid$cell_area_frac <- as.numeric(country_grid$cell_area_frac)
  .check_polity_share(country_grid, frac_col[[1L]], arg)
}

#' Check the granted-depth columns without touching them (whep#1000 T12).
#'
#' `level_polity_code` and `level` pass through `.normalize_country_grid()`
#' UNCHANGED: they are identity, not measurement, and coercing an identity is
#' how one compartment quietly becomes another. They are still type-checked,
#' because a `level_polity_code` read back as a factor would make
#' `.compartment_id_cols()` group on integer levels whose labels differ between
#' two grids, and a fractional `level` would make a depth-1 grid answer to a
#' depth request it does not satisfy. An all-`NA` column keeps whatever type it
#' arrived with: that is a level-0 row set, and a parquet round trip returns it
#' as logical.
#' @noRd
.check_level_columns <- function(country_grid, arg) {
  code <- country_grid[["level_polity_code"]]
  code_has_nan <- (is.double(code) || is.complex(code)) && any(is.nan(code))
  if (
    !is.null(code) &&
      (code_has_nan || !all(is.na(code))) &&
      !is.character(code)
  ) {
    cli::cli_abort(c(
      "{.arg {arg}} has a {.field level_polity_code} of type
       {.cls {class(code)}}.",
      i = "It is a polity code and must be {.cls character}."
    ))
  }
  lvl <- country_grid[["level"]]
  if (is.null(lvl)) {
    return(invisible(NULL))
  }
  lvl_has_nan <- (is.double(lvl) || is.complex(lvl)) && any(is.nan(lvl))
  if (!lvl_has_nan && all(is.na(lvl))) {
    return(invisible(NULL))
  }
  non_na <- if (is.numeric(lvl)) lvl[!is.na(lvl)] else NULL
  ok <- is.numeric(lvl) &&
    !lvl_has_nan &&
    all(
      is.finite(non_na) &
        non_na >= 0 &
        non_na <= .Machine$integer.max &
        non_na == round(non_na)
    )
  if (!ok) {
    cli::cli_abort(c(
      "{.arg {arg}} has a {.field level} that is not a containment depth.",
      i = "Depths are finite non-negative whole numbers; 0 is today's grid."
    ))
  }
  invisible(NULL)
}

#' Refuse a grid that carries no polity share (S-A5).
#' @noRd
.abort_missing_polity_share <- function(country_grid, arg) {
  wrong <- intersect(.non_share_frac_cols(), names(country_grid))
  accepted <- .polity_share_cols()
  detail <- if (length(wrong) > 0L) {
    "{.field {wrong}} {?is/are} present but {?is/are} not a polity share: a
     land fraction is one value per CELL, identical for every polity in it, so
     it does not partition the cell between them."
  } else {
    "None of {.field {accepted}} is present."
  }
  cli::cli_abort(c(
    "{.arg {arg}} carries no polity share, so an allocation on it would be
     keyed on the physical cell rather than on the polycell.",
    x = detail,
    i = "A centroid-resolved crosswalk defaulted to {.code cell_area_frac = 1}
         and gave a border cell WHOLLY to one polity, silently. Supply an
         explicit share; use {.code 1} only where the polity owns the whole
         cell."
  ))
}

#' Refuse a share this function cannot interpret as a share.
#'
#' `NA` used to become 1 and out-of-range values were clamped, both silent. The
#' range test also catches an absolute area substituted for a normalised
#' weight, which is the substitution C5 existed to detect.
#' @noRd
.check_polity_share <- function(country_grid, source_col, arg) {
  share <- country_grid$cell_area_frac
  tol <- 1e-8
  n_na <- sum(is.na(share))
  if (n_na > 0L) {
    cli::cli_abort(c(
      "{.arg {arg}} has {n_na} row{?s} whose {.field {source_col}} is
       {.val {NA}}.",
      x = "A missing share used to become 1, handing the whole cell to that
           polity.",
      i = "Emit the measured share, or drop the row upstream where the loss
           can be reported."
    ))
  }
  bad <- which(share < -tol | share > 1 + tol)
  if (length(bad) > 0L) {
    rng <- range(share[bad])
    cli::cli_abort(c(
      "{.arg {arg}} has {length(bad)} row{?s} whose {.field {source_col}} is
       outside {.code [0, 1]} (range {.val {rng}}).",
      x = "A polity share is a fraction of one cell; values above 1 are the
           signature of an absolute area used as a weight.",
      i = "Divide by the cell's own total before passing it in."
    ))
  }
  # Assigned directly rather than through `mutate()`: `share` is a local, and a
  # `country_grid` that happened to carry a column of the same name would win
  # the data mask.
  country_grid$cell_area_frac <- pmin(pmax(share, 0), 1)
  country_grid
}

#' Warn about reporting areas the grid cannot represent at all.
#'
#' `.warn_unallocated_crops()` fires per (country, crop) per year and
#' `.warn_unallocated_livestock()` per (species, year), so a reporting area
#' the `country_grid` holds no cell for **at all** is reported as more of the
#' same routine per-crop leakage and is impossible to separate from it. That is
#' exactly the failure mode a `country_grid` substitution produces: two grids
#' rasterized through different vintages of `regions.csv` disagree about which
#' reporting codes exist, and every area whose code the new grid does not use
#' loses its entire national total in silence. Report it once per call, on its
#' own, with the national quantity at stake.
#'
#' The other way to arrive here is a POLITY-VINTAGE disagreement rather than a
#' `regions.csv` one: a grid read year-aware holds the USSR in 1961 and no
#' Russian polity at all, while the national row is still keyed on the
#' successor (whep#1004 -- 27 reporting areas, 164.2 Mha, 17.2% of the 1961
#' world harvested area). `.carbon_support_year()` pins this path to a 2015
#' snapshot, so that disagreement cannot fire here today;
#' `resolve_polity_lineage()` is the national-side step that reconciles the
#' two vintages for a consumer that does read the support year-aware.
#' @noRd
.warn_grid_missing_reporters <- function(
  national,
  country_grid,
  value_col,
  quantity
) {
  legacy <- rlang::has_name(national, "area_code") &&
    rlang::has_name(country_grid, "area_code")
  if (legacy) {
    national <- .spatial_encode_legacy(national)
    country_grid <- .spatial_encode_legacy(country_grid)
  }
  if (.guard_is_year_aware(national, country_grid)) {
    return(.warn_grid_missing_pairs(
      national,
      country_grid,
      value_col,
      quantity,
      legacy = legacy
    ))
  }
  avail_codes <- unique(as.character(country_grid$polity_code))
  avail_codes <- avail_codes[!is.na(avail_codes)]
  raw_codes <- setdiff(
    unique(as.character(national$polity_code)),
    avail_codes
  )
  codes <- if (legacy) {
    sort(as.integer(raw_codes), na.last = TRUE)
  } else {
    sort(raw_codes, na.last = TRUE)
  }
  if (length(codes) == 0L) {
    return(invisible(NULL))
  }
  at_stake <- .grid_missing_quantity(national, as.character(codes), value_col)
  stake_msg <- if (is.na(at_stake)) {
    ""
  } else {
    paste0(", carrying ", round(at_stake), " ", quantity)
  }
  # `codes` may be integer, so the plural marker must follow an explicit scalar
  # count: cli's make_quantity() errors on a numeric vector of length > 1.
  geo_label <- if (legacy) "area_code" else "polity_code"
  entity <- if (legacy) {
    "{length(codes)} reporting area{?s}"
  } else {
    "{length(codes)} polit{?y/ies}"
  }
  cli::cli_warn(c(
    paste0(
      entity,
      " in the national table have no ",
      "cell in {.arg country_grid} at all",
      stake_msg,
      ":"
    ),
    "x" = "{length(codes)} {geo_label}{cli::qty(length(codes))}{?s}: {.val {codes}}.",
    "i" = "Their whole national total is dropped. A jump here between two
       {.arg country_grid} tables means the grids disagree about which
       reporting codes exist, not that the allocation improved."
  ))
}

# A grid with validity intervals and a national table with a year can only be
# compared per year: a code present in ANY epoch is not present in every year.
.guard_is_year_aware <- function(national, country_grid) {
  rlang::has_name(national, "year") &&
    all(rlang::has_name(country_grid, c("start_year", "end_year")))
}

# Per-(territory, year) version of the guard, for a grid with validity
# intervals. Runs natively on `polity_code`; legacy `area_code` callers are
# encoded once at `.warn_grid_missing_reporters()`.
.warn_grid_missing_pairs <- function(
  national,
  country_grid,
  value_col,
  quantity,
  legacy = FALSE
) {
  pairs <- .polity_unmatched_pairs(national, country_grid)
  if (nrow(pairs) == 0L) {
    return(invisible(NULL))
  }
  lost <- national |>
    dplyr::mutate(
      polity_code = as.character(.data$polity_code),
      year = as.integer(.data$year)
    ) |>
    dplyr::semi_join(pairs, by = c("polity_code", "year"))
  stake <- if (rlang::has_name(lost, value_col)) {
    lost |>
      dplyr::summarise(
        stake = sum(.data[[value_col]], na.rm = TRUE),
        .by = c("polity_code", "year")
      )
  } else {
    dplyr::mutate(pairs, stake = NA_real_)
  }
  if (legacy) {
    stake <- dplyr::arrange(
      stake,
      .data$year,
      as.integer(.data$polity_code)
    )
  } else {
    stake <- dplyr::arrange(stake, .data$year, .data$polity_code)
  }
  n_pairs <- nrow(stake)
  geo_label <- if (legacy) "area_code" else "polity_code"
  detail <- paste0(
    stake$polity_code,
    " in ",
    stake$year,
    dplyr::if_else(
      is.na(stake$stake),
      "",
      paste0(" (", round(stake$stake), ")")
    )
  )
  cli::cli_warn(c(
    paste0(
      "{n_pairs} ({geo_label}, year) {cli::qty(n_pairs)}pair{?s} in the national ",
      "table have no cell in {.arg country_grid} in that year (",
      quantity,
      "):"
    ),
    "x" = "{.val {detail}}.",
    "i" = "Their national total for that year is dropped. The code exists
       in another epoch of the grid, so a code-only comparison cannot see it."
  ))
}

.polity_unmatched_pairs <- function(national, country_grid) {
  nat_year <- as.integer(national$year)
  nat_pol <- as.character(national$polity_code)
  u_nat <- vctrs::vec_unique(tibble::new_tibble(
    list(polity_code = nat_pol, year = nat_year),
    nrow = length(nat_year)
  ))
  years <- sort(unique(u_nat$year))
  by_yr <- split(u_nat$polity_code, u_nat$year)
  miss_list <- lapply(years, function(yr) {
    wanted_codes <- by_yr[[as.character(yr)]]
    avail_codes <- as.character(
      .filter_country_grid_year(country_grid, yr)$polity_code
    )
    avail_codes <- avail_codes[!is.na(avail_codes)]
    bad <- wanted_codes[!(wanted_codes %in% avail_codes)]
    if (length(bad) == 0L) {
      return(NULL)
    }
    tibble::new_tibble(
      list(polity_code = bad, year = rep.int(yr, length(bad))),
      nrow = length(bad)
    )
  })
  miss_list <- purrr::compact(miss_list)
  if (length(miss_list) == 0L) {
    return(tibble::tibble(polity_code = character(), year = integer()))
  }
  dplyr::bind_rows(miss_list)
}

#' National quantity carried by territories the grid cannot represent.
#' @noRd
.grid_missing_quantity <- function(national, codes, value_col) {
  if (!rlang::has_name(national, value_col)) {
    return(NA_real_)
  }
  sum(
    national[[value_col]][as.character(national$polity_code) %in% codes],
    na.rm = TRUE
  )
}

#' Columns that identify a polity compartment within a physical cell.
#'
#' `level_polity_code` is appended LAST and the first three keep their order,
#' because that order is what every consumer's column layout inherits
#' (`.spatialize_year()`'s select, `.aggregate_to_cft()`'s grouping,
#' `.write_landuse_outputs()`'s grouping). It is present only on a
#' granted-depth grid (whep#1000 T12, decision 10): a level-0 country grid --
#' every grid `.read_polycell_country_grid()` returns -- does not carry the
#' column, so `intersect()` returns exactly what it returned before and the
#' default path is untouched. Where it IS present, the capacity ceiling, the
#' redistribution join and the CFT aggregation all key on the admin unit rather
#' than on its container, which is the whole point of allocating at depth.
#' @noRd
.compartment_id_cols <- function(data) {
  geo_col <- if (rlang::has_name(data, "area_code")) {
    "area_code"
  } else {
    "polity_code"
  }
  intersect(
    c("polycell_id", "cell_id", geo_col, "level_polity_code"),
    names(data)
  )
}

#' Join/grouping columns for a compartment-resolved cell.
#' @noRd
.compartment_cell_cols <- function(data) {
  unique(c(.compartment_id_cols(data), "lon", "lat"))
}

#' Compartment join key, checked against the table being joined to (S-A6).
#'
#' `intersect()` alone silently degrades to `(lon, lat)` when the other side
#' has lost a compartment id, and `(lon, lat)` across a polycell grid is
#' many-to-many: one polity's capacity would be applied to its neighbour's
#' allocation, and the row count would grow, with no warning.
#' @noRd
.compartment_join_cols <- function(x, y, x_arg, y_arg) {
  cols <- .compartment_cell_cols(x)
  missing <- setdiff(cols, names(y))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "{.arg {y_arg}} cannot be joined to {.arg {x_arg}} on the polycell.",
      x = "Missing compartment key column{?s}: {.field {missing}}.",
      i = "Joining on {.field lon}/{.field lat} alone is many-to-many across a
           polycell grid and would mix polities inside one cell."
    ))
  }
  cols
}

#' Validate the area key a spatialize engine was asked for.
#' @noRd
.resolve_spatialize_area_key <- function(area_key) {
  if (is.null(area_key)) {
    area_key <- "grid"
  }
  rlang::arg_match0(area_key, c("grid", "polity_area"), arg_nm = "area_key")
}

#' Apply the requested area key to a spatialized output.
#'
#' The spatialize chain allocates *from* a national table keyed on
#' `area_code` and *into* a `country_grid` keyed the same way, so both sides
#' speak the raw reporting vocabulary the grid was rasterized in. WHEP's
#' polity-keyed national tables are aggregated on `polity_area_code` instead,
#' so a reporting code that is not itself a bucket leaves the output carrying
#' two territorial keys that disagree within one row -- `area_code = 276`
#' beside `polity_area_code = 206` -- and a consumer's choice of join column
#' silently decides whether Sudan exists in its result (whep#582).
#'
#' `"grid"` is today's behaviour, kept as the default because switching moves
#' published values for every consumer joining gridded output on `area_code`;
#' it only gains the diagnostic that today's silence hides. The alternative is
#' selected, never a fallback.
#' @noRd
.spatialize_apply_area_key <- function(result, area_key, value_cols) {
  if (area_key == "grid") {
    .warn_cell_polity_off_bucket(result)
    return(result)
  }
  .spatialize_to_bucket(result, value_cols)
}

#' Re-key a spatialized output on `polity_area_code`.
#'
#' THE RAW CODE IS CARRIED, NOT REPLACED, exactly as `build_cell_polity()`
#' does under `area_key = "polity_area"` (whep#579): the reporting code the
#' engine allocated on arrives as an added `grid_area_code`, so the fold this
#' performs stays recoverable at the join instead of becoming irrecoverable in
#' the output. Where two reporting areas of one bucket meet in a cell their
#' rows collapse, their values are summed, and the raw codes are joined with a
#' separator rather than one of them being picked -- picking would be the
#' silent half of the same problem. Codes absent from the crosswalk keep their
#' own code, so a gap stays visible rather than turning into an `NA` key.
#' @noRd
.spatialize_to_bucket <- function(result, value_cols) {
  value_cols <- intersect(value_cols, names(result))
  dt <- data.table::as.data.table(result)
  dt[, area_code := as.integer(area_code)]
  lookup <- data.table::as.data.table(.cell_polity_bucket_lookup())
  dt[lookup, polity_bucket := i.polity_area_code, on = "area_code"]
  dt[, grid_area_code := area_code]
  dt[!is.na(polity_bucket), area_code := polity_bucket]
  dt[, polity_bucket := NULL]
  group_cols <- setdiff(names(dt), c(value_cols, "grid_area_code"))
  if (nrow(dt) == 0L) {
    out <- dt[, c(group_cols, value_cols), with = FALSE]
    data.table::set(out, j = "grid_area_code", value = character())
    data.table::setcolorder(
      out,
      c(intersect(names(result), names(out)), "grid_area_code")
    )
    data.table::setDF(out)
    attr(out, ".internal.selfref") <- NULL
    return(whep_carry_access(tibble::as_tibble(out), result))
  }

  has_na <- anyNA(dt$grid_area_code)
  if (has_na) {
    data.table::set(
      dt,
      j = ".g_non_na",
      value = as.integer(!is.na(dt$grid_area_code))
    )
    out <- dt[,
      c(
        lapply(.SD, sum, na.rm = TRUE),
        list(
          .g_min = min(grid_area_code, na.rm = TRUE),
          .g_max = max(grid_area_code, na.rm = TRUE),
          .g_ok = sum(.g_non_na)
        )
      ),
      by = group_cols,
      .SDcols = value_cols
    ]
    data.table::set(dt, j = ".g_non_na", value = NULL)
    g_ok <- out$.g_ok
    data.table::set(out, j = ".g_ok", value = NULL)
  } else {
    out <- dt[,
      c(
        lapply(.SD, sum, na.rm = TRUE),
        list(
          .g_min = min(grid_area_code),
          .g_max = max(grid_area_code)
        )
      ),
      by = group_cols,
      .SDcols = value_cols
    ]
    g_ok <- rep.int(1L, nrow(out))
  }

  g_min <- out$.g_min
  g_max <- out$.g_max
  data.table::set(out, j = ".g_min", value = NULL)
  data.table::set(out, j = ".g_max", value = NULL)

  grid_labels <- rep.int("", nrow(out))
  single <- g_ok > 0L & g_min == g_max
  if (any(single)) {
    grid_labels[single] <- as.character(g_min[single])
  }
  mixed <- which(g_ok > 0L & g_min < g_max)
  if (length(mixed) > 0L) {
    mixed_keys <- out[mixed, group_cols, with = FALSE]
    data.table::set(mixed_keys, j = ".mid", value = mixed)
    src <- dt[
      !is.na(grid_area_code),
      c(group_cols, "grid_area_code"),
      with = FALSE
    ]
    joined <- src[mixed_keys, on = group_cols, nomatch = 0L]
    joined <- unique(joined[, list(.mid, grid_area_code)])
    data.table::setorderv(joined, c(".mid", "grid_area_code"))
    collapsed <- joined[,
      list(label = paste(grid_area_code, collapse = "+")),
      by = .mid
    ]
    grid_labels[collapsed$.mid] <- collapsed$label
  }

  data.table::set(out, j = "grid_area_code", value = grid_labels)
  data.table::setcolorder(
    out,
    c(intersect(names(result), names(out)), "grid_area_code")
  )
  data.table::setDF(out)
  attr(out, ".internal.selfref") <- NULL
  whep_carry_access(tibble::as_tibble(out), result)
}

#' Detect whether a country grid changes through time.
#' @noRd
.country_grid_is_dynamic <- function(country_grid) {
  any(
    c(
      "year",
      "valid_from",
      "valid_to",
      "start_year",
      "end_year",
      "from_year",
      "to_year"
    ) %in%
      names(country_grid)
  )
}

#' Select the polity-cell rows valid for one simulation year.
#' @noRd
.filter_country_grid_year <- function(country_grid, yr) {
  if ("year" %in% names(country_grid)) {
    return(country_grid[which(country_grid$year == yr), , drop = FALSE])
  }

  start_col <- intersect(
    c("valid_from", "start_year", "from_year"),
    names(country_grid)
  )
  end_col <- intersect(
    c("valid_to", "end_year", "to_year"),
    names(country_grid)
  )

  if (length(start_col) > 0L || length(end_col) > 0L) {
    start_vals <- if (length(start_col) > 0L) {
      country_grid[[start_col[[1L]]]]
    } else {
      -Inf
    }
    end_vals <- if (length(end_col) > 0L) {
      country_grid[[end_col[[1L]]]]
    } else {
      Inf
    }
    start_vals[is.na(start_vals)] <- -Inf
    end_vals[is.na(end_vals)] <- Inf
    # A missing bound arrives as a scalar; make both full length so the
    # open-end test below is never handed a vector shorter than its grouping.
    start_vals <- rep_len(start_vals, nrow(country_grid))
    end_vals <- rep_len(end_vals, nrow(country_grid))
    # The start bound is inclusive; the end bound is EXCLUSIVE at a succession
    # and INCLUSIVE at the open end, matching the `polities` convention stated
    # in full above `.open_ended_intervals()` in `R/constant_territory.R`. 2014
    # selects "RUS-2014-2025", not "RUS-1991-2014" -- an inclusive end bound
    # would return both epochs on every boundary year and double-count the cell
    # -- while 2025 still selects "RUS-2014-2025", because nothing succeeds it.
    # Native polity intervals follow upstream's half-open contract even at
    # the last supported year. The legacy numeric path retains its historical
    # inclusive coverage-horizon exception for existing consumers.
    is_native_polity <- rlang::has_name(country_grid, "polity_code") &&
      !rlang::has_name(country_grid, "area_code")
    covers <- if (is_native_polity) {
      start_vals <= yr & yr < end_vals
    } else {
      .covers_year(
        start_vals,
        end_vals,
        .compartment_interval_groups(country_grid),
        yr
      )
    }
    return(country_grid[which(covers), , drop = FALSE])
  }

  country_grid
}

#' Group key identifying successive intervals of one polity compartment.
#'
#' Built from the physical cell and the reporting area, deliberately NOT from
#' `.compartment_id_cols()`: DA-2 makes `polycell_id` a function of the polity
#' code, so it changes at every succession and would file an interval and its
#' own successor under different keys, leaving the open-end test blind.
#' @noRd
.compartment_interval_groups <- function(country_grid) {
  cols <- intersect(c("lon", "lat", "area_code"), names(country_grid))
  if (length(cols) == 0L) {
    return(rep("", nrow(country_grid)))
  }
  keys <- lapply(cols, \(cl) country_grid[[cl]])
  do.call(paste, c(keys, list(sep = "\r")))
}

# Below which a `harvest_fraction` is float arithmetic residue, not an area.
#
# EarthStat ships each crop's HarvestedAreaFraction as a float32 GeoTIFF
# (Monfreda et al. 2008; verified on the source rasters, GDAL type Float32 with
# no nodata value). A float32 carries 24 significand bits, so
# `FLT_EPSILON = 1.1920929e-07`, and within one raster a cell below
# `max * FLT_EPSILON` lies past the last significant bit of that raster's own
# largest value. It cannot have survived the accumulation that produced the
# allocation, so it is arithmetic residue rather than an allocated area.
# EarthStat leaves a great deal of it: the `brazil` raster's smallest positive
# cell is 8.24e-42 -- a float32 DENORMAL -- and 98.3% of its 510,866 positive
# cells are below 1e-12.
#
# Across the 147 crops in the `spatialize-crop-patterns` pin the smallest of
# those per-crop floors is 7.16e-12, so 1e-12 is the largest decade that sits
# below EVERY crop's own float32 significance floor: it cannot discard signal
# for any crop, while removing 319,048 of the pin's 2,297,621 rows (13.886%).
#
# The value is not delicate. 1e-12, 1e-20 and the per-crop
# `max * FLT_EPSILON^2` rule all select exactly the same 1,991 of 14,322
# `(area_code, item_prod_code)` pairs as all-residue, because the residue sits
# in a mode near 1e-25 separated from the signal tail by five near-empty
# decades (3 values in 1e-21.5..1e-21, 38 in 1e-21..1e-18). The partition is a
# property of the data, not of the threshold; `config$pattern_signal_floor`
# exposes it for sensitivity work, and `0` restores the untoleranced
# `harvest_fraction > 0` behaviour of whep#1070.
.crop_pattern_signal_floor <- function() {
  1e-12
}

#' Zero the pattern weights that are float underflow rather than signal.
#'
#' `.spatialize_year()` decides whether a (country, crop) has a usable pattern
#' with `rf_pot_sum > 0`. An IEEE sum of non-negative terms is exactly zero
#' only if every term is zero, so that guard is sound -- unless the terms are
#' themselves underflow, which is greater than zero and normalises to a
#' placement made of noise (whep#1070). Zeroing the residue first restores the
#' guard: after this, `rf_pot_sum > 0` answers "is there any signal here".
#'
#' Zeroing, not dropping: the pair keeps its cell footprint, so `rf_uniform`
#' can spread the national area over it and the national total is unchanged.
#' @noRd
.zero_pattern_underflow <- function(
  base_grid_cp,
  floor = .crop_pattern_signal_floor()
) {
  if (!is.numeric(floor) || length(floor) != 1L || is.na(floor)) {
    cli::cli_abort(
      "{.arg pattern_signal_floor} must be a single non-missing number."
    )
  }
  if (floor <= 0) {
    return(base_grid_cp)
  }
  residue <- base_grid_cp$harvest_fraction > 0 &
    base_grid_cp$harvest_fraction < floor
  n_residue <- sum(residue, na.rm = TRUE)
  if (n_residue == 0L) {
    return(base_grid_cp)
  }
  base_grid_cp[residue, harvest_fraction := 0]
  emptied <- base_grid_cp[,
    list(pattern_max = max(harvest_fraction, na.rm = TRUE)),
    by = .(polity_code, item_prod_code)
  ]
  n_pairs <- sum(emptied$pattern_max <= 0, na.rm = TRUE)
  cli::cli_inform(c(
    "Zeroed {n_residue} {.field harvest_fraction} cell{?s} below
     {.val {floor}} as float underflow, not signal.",
    i = "{cli::qty(n_pairs)}{n_pairs} (country, crop) pair{?s} are left with no
         pattern at all and fall back to uniform placement."
  ))
  base_grid_cp
}

#' Build the static crop-pattern by country-compartment table.
#' @noRd
.build_base_grid_cp <- function(
  country_grid,
  crop_patterns,
  type_lookup = NULL,
  pattern_signal_floor = .crop_pattern_signal_floor()
) {
  cg_dt <- data.table::as.data.table(country_grid)
  cp_dt <- data.table::as.data.table(crop_patterns)
  base_grid_cp <- cg_dt[cp_dt, on = .(lon, lat), allow.cartesian = TRUE]
  base_grid_cp <- .drop_uncompartmented_cells(base_grid_cp)
  base_grid_cp[,
    harvest_fraction := data.table::fifelse(
      is.na(harvest_fraction),
      0,
      harvest_fraction
    )
  ]
  base_grid_cp <- .zero_pattern_underflow(
    base_grid_cp,
    pattern_signal_floor
  )
  if (!is.null(type_lookup)) {
    tlu_dt <- data.table::as.data.table(type_lookup)
    base_grid_cp[tlu_dt, luh2_type := i.luh2_type, on = .(item_prod_code)]
  }
  data.table::setkey(base_grid_cp, lon, lat)
  base_grid_cp
}

#' Drop pattern cells that no polity compartment claims (S-A6).
#'
#' `.build_base_grid_cp()` keeps every `crop_patterns` cell, so a cell absent
#' from `country_grid` arrives with `area_code` and `cell_area_frac` both `NA`.
#' The `NA` share used to be replaced by 1 -- a whole-cell allocation to a
#' polity that does not exist, reachable whenever `country_areas` itself
#' carries an `NA` `area_code`. Unkeyable rows are dropped and counted instead.
#' A keyed row with an `NA` share cannot occur after `.check_polity_share()`,
#' so it is an invariant breach, not a coverage gap.
#' @noRd
.drop_uncompartmented_cells <- function(base_grid_cp) {
  unkeyed <- is.na(base_grid_cp$polity_code)
  if (any(is.na(base_grid_cp$cell_area_frac) & !unkeyed)) {
    cli::cli_abort(
      "A keyed compartment has an {.val {NA}} {.field cell_area_frac}."
    )
  }
  if (!any(unkeyed)) {
    return(base_grid_cp)
  }
  n_cells <- nrow(unique(base_grid_cp[unkeyed, list(lon, lat)]))
  cli::cli_warn(c(
    "{n_cells} {.arg crop_patterns} cell{?s} are in no polity compartment and
     carry no allocation.",
    i = "They used to be given a whole-cell share with an {.val {NA}}
         {.field polity_code}."
  ))
  base_grid_cp[!unkeyed]
}

# Promote a pure `reporting_polity_code` table onto canonical `polity_code`
# via `.ensure_polity_key()`, leaving legacy `area_code` tables untouched.
.promote_reporting_polity <- function(data) {
  if (
    is.data.frame(data) &&
      !rlang::has_name(data, "polity_code") &&
      !rlang::has_name(data, "area_code") &&
      rlang::has_name(data, "reporting_polity_code")
  ) {
    return(.ensure_polity_key(data))
  }
  data
}

.check_crop_polity_keys <- function(national, grid) {
  native <- c(
    rlang::has_name(national, "polity_code"),
    rlang::has_name(grid, "polity_code")
  )
  if (!any(native)) {
    return(invisible(NULL))
  }
  # Existing numeric-grid callers can carry polity labels as metadata, and
  # dual-key national pins carrying both `polity_code` and `area_code` fall
  # back cleanly to a legacy `area_code`-only grid. Pure polity-only targets
  # or a grid with no numeric key still enforce the strict native contract.
  if (!native[[1L]] && rlang::has_name(grid, "area_code")) {
    return(invisible(NULL))
  }
  if (
    !native[[2L]] &&
      rlang::has_name(national, "area_code") &&
      rlang::has_name(grid, "area_code")
  ) {
    return(invisible(NULL))
  }
  if (!all(native)) {
    cli::cli_abort(
      "Both crop targets and grid must carry {.field polity_code}.",
      class = "whep_polity_key"
    )
  }
  purrr::walk(list(national, grid), .check_crop_polity_column)
  .check_native_crop_area(national)
  .check_native_grid_time(grid)
  keys <- c("polity_code", "year", "item_prod_code")
  .check_columns(national, keys, "country_areas")
  if (
    !is.numeric(national$year) ||
      any(!is.finite(national$year)) ||
      any(national$year != trunc(national$year))
  ) {
    cli::cli_abort(
      "Native crop targets require finite, nonmissing whole-number years.",
      class = "whep_polity_key"
    )
  }
  if (vctrs::vec_duplicate_any(national[keys])) {
    cli::cli_abort(
      "Crop targets repeat a polity, year and item; resolve the observations.",
      class = "whep_polity_key"
    )
  }
}

.check_crop_polity_column <- function(data) {
  code <- data$polity_code
  if (!is.character(code) || anyNA(code) || any(!nzchar(trimws(code)))) {
    cli::cli_abort(
      "{.field polity_code} must contain nonmissing, nonempty strings.",
      class = "whep_polity_key"
    )
  }
  if (rlang::has_name(data, "level_polity_code")) {
    cli::cli_abort(
      "Native polity crop allocation currently accepts level-0 inputs only.",
      class = "whep_polity_key"
    )
  }
}

.check_crop_polity_support <- function(national, grid) {
  years <- sort(unique(national$year))
  u_nat <- vctrs::vec_unique(national[, c("year", "polity_code"), drop = FALSE])
  nat_by_yr <- split(u_nat, u_nat$year)
  missing <- purrr::map_dfr(years, \(yr) {
    wanted <- nat_by_yr[[as.character(yr)]]
    available <- .filter_country_grid_year(grid, yr)
    if (vctrs::vec_duplicate_any(available[c("polity_code", "lon", "lat")])) {
      cli::cli_abort(
        "The grid repeats a polity cell in year {yr}.",
        class = "whep_polity_key"
      )
    }
    dplyr::anti_join(wanted, available, by = "polity_code")
  })
  if (nrow(missing)) {
    codes <- unique(missing$polity_code)
    cli::cli_abort(
      c(
        "Crop targets have no matching polity support in their year.",
        x = "{.val {codes}}.",
        i = "Resolve the source territory; lineage alone cannot reassign it."
      ),
      class = "whep_polity_support"
    )
  }
  invisible(NULL)
}


.check_native_crop_area <- function(national) {
  .check_columns(national, "harvested_area_ha", "country_areas")
  area <- national$harvested_area_ha
  if (!is.numeric(area) || any(!is.finite(area)) || any(area < 0)) {
    cli::cli_abort(
      "Native crop targets require finite, nonmissing nonnegative areas.",
      class = "whep_polity_key"
    )
  }
}

.check_native_grid_time <- function(grid) {
  starts <- c("valid_from", "start_year", "from_year")
  ends <- c("valid_to", "end_year", "to_year")
  supplied <- intersect(c("year", starts, ends), names(grid))
  if (length(supplied) == 0L) {
    return(invisible(NULL))
  }
  valid <- vapply(grid[supplied], .valid_native_years, logical(1))
  if (!all(valid)) {
    cli::cli_abort(
      "Native grid dates require finite, nonmissing whole-number years.",
      class = "whep_polity_key"
    )
  }
  start <- which(starts %in% names(grid))
  end <- which(ends %in% names(grid))
  if (!identical(start, end) || length(start) > 1L) {
    cli::cli_abort(
      "Native grid intervals require one complete, unambiguous bound pair.",
      class = "whep_polity_key"
    )
  }
  if (length(start) == 1L) {
    .check_native_grid_bounds(grid, starts[start], ends[end])
  }
  invisible(NULL)
}

.valid_native_years <- function(x) {
  is.numeric(x) && all(is.finite(x)) && all(x == trunc(x))
}

.check_native_grid_bounds <- function(grid, start, end) {
  invalid <- grid[[start]] >= grid[[end]]
  if (rlang::has_name(grid, "year")) {
    invalid <- invalid | grid$year < grid[[start]] | grid$year >= grid[[end]]
  }
  if (any(invalid)) {
    cli::cli_abort(
      "Native grid years and half-open validity intervals must agree.",
      class = "whep_polity_key"
    )
  }
}
