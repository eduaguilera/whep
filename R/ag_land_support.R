# Native producer for the gridded agricultural land support that the nitrogen
# balance allocates its non-crop-specific inputs over (deposition, urban N, SOM
# mineralization, and manure assigned to Cropland without a landing crop).
#
# Before this file the support table was a caller-supplied input with no
# producer anywhere in the package, so build_n_inputs(resolution = "grid")
# aborted on any real input set. Both sides are assembled from readers the
# gridded nitrogen pipeline already depends on:
#
# - CROPLAND: type_cropland.parquet gives each cell's PHYSICAL cropland hectares
#   per year (type_ha summed over the five LUH2 cropland classes; the parquet
#   carries crop classes only, never pasture -- see prepare_spatialize_all.R
#   Section 4). The crop composition of each polycell and year is the crop
#   allocation the nitrogen inputs and the soil carbon inputs place every
#   crop by (R/crop_allocation.R, whep#1002): each crop's harvested hectares
#   in the polycell, its allocation weight times its national FAOSTAT
#   harvested area. The composition is normalised to sum to 1 within the
#   polycell and then multiplied by the physical hectares, so the cropland
#   area is split among its crops and NEVER inflated: harvested area can sum
#   above the physical area under multicropping, which would over-credit
#   deposition if used as an area directly.
# - GRASSLAND: gridded_pasture.parquet's pasture_ha + rangeland_ha, the same
#   contract spatialize_livestock() already consumes, all carried on CBS 3000.
#   No intensive/extensive split is inferred, matching the decision recorded in
#   R/n_balance_inputs.R. read_luh2_landuse()'s grassland class is the
#   alternative: verified to agree to the hectare for 2010 (3208.5 Mha both
#   ways), but it stops at 2015 where gridded_pasture runs to 2023 alongside the
#   cropland surface, so it is selectable rather than the default.
#
# Both sides are split across border polities by the SAME cell_polity crosswalk
# (read_luh2_landuse() accepts polity_frac through .normalize_country_grid()),
# so a cell's cropland and grassland cannot land in different polities.
#
# A grassland source that runs short of the cropland surface leaves years with
# cropland support and no grassland support. Those years are warned about and
# carry cropland-only support rather than being dropped or back-filled with a
# fabricated grassland area.

#' Build the gridded agricultural land support.
#'
#' @description
#' Assembles the physical agricultural land support that [build_n_inputs()]
#' allocates its non-crop-specific nitrogen terms over: per grid cell, polity,
#' year and CBS item, the hectares of agricultural land available to receive
#' nitrogen. Cropland hectares come from the LUH2-derived `type_cropland`
#' surface, split among crops by the harvested-area composition of the crop
#' allocation the nitrogen and soil carbon inputs share (the spatialization
#' engine's placement of each crop, whep#1002), normalised within each
#' polycell, so the physical cropland area is apportioned rather than
#' inflated by multicropping. Grassland hectares come
#' from [read_luh2_landuse()]'s gridded grassland class and are all carried on
#' CBS 3000, with no intensive/extensive split inferred. Both sides are split
#' across border polities by the same `cell_polity` crosswalk.
#'
#' Years with cropland but no grassland coverage (a grassland source that runs
#' short of the cropland surface, as `"luh2"` does after 2015) keep their
#' cropland support and raise a warning naming the affected years; supply
#' `data$grassland_ha` to cover them.
#'
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) keeps every year the cropland surface covers.
#' @param grassland Grassland-support source. `"gridded_pasture"` (default) is
#'   the prepared per-cell `pasture_ha` + `rangeland_ha` surface, which shares
#'   the cropland surface's grid and 1851-2023 span. `"luh2"` reads the same
#'   LUH2 classes through [read_luh2_landuse()] and agrees with it where they
#'   overlap, but stops at 2015. `"none"` returns cropland-only support, an
#'   explicit choice rather than a silent gap.
#' @inheritParams build_water_balance
#' @param data Optional named list of pre-loaded inputs to avoid remote reads:
#'   `cell_polity` (the [build_cell_polity()] crosswalk), `type_cropland`
#'   (`lon`, `lat`, `year`, `luh2_type`, `type_ha`), `crop_allocation` (the
#'   shared crop allocation: a list of `weights` and `fallback`, built from
#'   the pinned spatialization inputs when absent), `harvested_area`
#'   (`polity_code`, `item_prod_code`, `year`, `faostat_area_ha`; from
#'   [get_primary_production()] when absent), `gridded_pasture` (`lon`,
#'   `lat`, `year`, `pasture_ha`, `rangeland_ha`), `states`
#'   ([read_luh2_landuse()]'s raw LUH2 states) and `grassland_ha` (`lon`,
#'   `lat`, `polity_code`, `year`, `area_ha`, bypassing the grassland read
#'   entirely). Legacy `area_code` inputs are resolved once at entry. Each
#'   falls back to its reader when absent.
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble with `lon`, `lat`, `polity_code` (or `area_code` for legacy
#'   `area_code`-only callers), `item_cbs_code`, `year`, `land_use`
#'   (`"cropland"` or `"grassland"`) and positive `area_ha`, plus the polity
#'   columns below, plus `reporting_polity_out_of_span` when
#'   `polity_validity = "flag"`.
#' @inheritSection whep_polity_columns Polity columns
#' @export
#' @examples
#' build_ag_land_support(example = TRUE)
build_ag_land_support <- function(
  years = NULL,
  grassland = c("gridded_pasture", "luh2", "none"),
  polity_validity = c("keep", "flag", "drop"),
  data = list(),
  example = FALSE
) {
  grassland <- rlang::arg_match(grassland)
  polity_validity <- rlang::arg_match(polity_validity)
  if (isTRUE(example)) {
    return(.resolve_polity_validity(
      .example_ag_land_support(),
      polity_validity
    ))
  }
  .crop_alloc_refuse_patterns(data, "build_ag_land_support")
  raw_cell_polity <- data$cell_polity %||% build_cell_polity()
  .als_check_cell_polity(raw_cell_polity)
  legacy_area <- !.als_has_polity_key(raw_cell_polity)
  cropland_ha <- .als_type_cropland(data, years)
  crop_years <- sort(unique(cropland_ha$year))
  prepared <- .als_prepare_cell_polity(
    raw_cell_polity,
    data$grassland_ha,
    crop_years
  )
  cropland <- .als_cropland_support(
    data,
    prepared$cell_polity,
    cropland_ha,
    raw_cell_polity
  )
  out <- .als_finalise(
    cropland,
    .als_grassland_support(data, prepared$cell_polity, cropland, grassland)
  )
  if (legacy_area) {
    return(.als_legacy_boundary_out(out, prepared$area_map, polity_validity))
  }
  .als_resolve_validity_native(out, polity_validity)
}

# ---- Boundary-1 territorial key normalization ------------------------------

.als_has_polity_key <- function(df) {
  .has_populated_polity_key(df, "polity_code") ||
    .has_populated_polity_key(df, "reporting_polity_code")
}

.als_check_cell_polity <- function(cell_polity) {
  if (.als_has_polity_key(cell_polity)) {
    .check_columns(cell_polity, c("lon", "lat", "polity_frac"), "cell_polity")
    .ensure_polity_key(
      cell_polity,
      year_col = NULL,
      polity_col = "polity_code",
      area_col = NULL
    )
    return(invisible(NULL))
  }
  .check_columns(
    cell_polity,
    c("lon", "lat", "area_code", "polity_frac"),
    "cell_polity"
  )
  invisible(NULL)
}

.als_prepare_cell_polity <- function(cell_polity, grassland_ha, years) {
  if (.als_has_polity_key(cell_polity)) {
    cp <- .ensure_polity_key(
      cell_polity,
      year_col = NULL,
      polity_col = "polity_code",
      area_col = NULL
    )
    keep <- c(
      "lon",
      "lat",
      intersect("year", names(cp)),
      "polity_code",
      "polity_frac"
    )
    return(list(
      cell_polity = dplyr::select(tibble::as_tibble(cp), dplyr::all_of(keep)),
      area_map = NULL
    ))
  }
  area_map <- .als_legacy_area_map(cell_polity, grassland_ha, years)
  cp <- tibble::as_tibble(cell_polity) |>
    dplyr::mutate(area_code = as.integer(.data$area_code))
  if (rlang::has_name(cp, "year")) {
    cp <- dplyr::mutate(cp, year = as.integer(.data$year)) |>
      dplyr::filter(.data$year %in% years)
  } else {
    cp <- tidyr::expand_grid(cp, year = as.integer(years))
  }
  cp <- cp |>
    dplyr::inner_join(area_map, by = c("area_code", "year")) |>
    dplyr::select("lon", "lat", "polity_code", "year", "polity_frac")
  list(cell_polity = cp, area_map = area_map)
}

.als_legacy_area_map <- function(cell_polity, grassland_ha, years) {
  dplyr::bind_rows(
    .als_area_year_pairs(cell_polity, years),
    .als_area_year_pairs(grassland_ha, years)
  ) |>
    dplyr::distinct(.data$area_code, .data$year) |>
    .ensure_polity_key() |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::distinct(.data$polity_code, .data$year, .keep_all = TRUE) |>
    dplyr::select("polity_code", "year", "area_code")
}

.als_area_year_pairs <- function(df, years) {
  if (is.null(df) || nrow(df) == 0L || !rlang::has_name(df, "area_code")) {
    return(tibble::tibble(area_code = integer(), year = integer()))
  }
  if (rlang::has_name(df, "year")) {
    return(
      tibble::as_tibble(df) |>
        dplyr::transmute(
          area_code = as.integer(.data$area_code),
          year = as.integer(.data$year)
        ) |>
        dplyr::filter(.data$year %in% years)
    )
  }
  tidyr::expand_grid(
    area_code = unique(as.integer(df$area_code)),
    year = as.integer(years)
  )
}

.als_cell_polity_join_cols <- function(cell_polity) {
  c("lon", "lat", intersect("year", names(cell_polity)))
}

# ---- Cropland support ------------------------------------------------------

# Physical cropland hectares per cell-year, split across border polities by
# polity_frac and apportioned among each polycell's crops by the crop
# allocation's harvested-area composition.
.als_cropland_support <- function(
  data,
  cell_polity,
  cropland_ha,
  raw_cell_polity = cell_polity
) {
  composition <- .als_crop_composition(
    data,
    cell_polity,
    sort(unique(cropland_ha$year)),
    raw_cell_polity = raw_cell_polity
  )
  join_cols <- .als_cell_polity_join_cols(cell_polity)
  polycells <- cropland_ha |>
    dplyr::inner_join(
      dplyr::select(
        cell_polity,
        dplyr::all_of(c(join_cols, "polity_code", "polity_frac"))
      ),
      by = join_cols,
      relationship = "many-to-many"
    )
  .als_warn_uncovered(polycells, composition)
  polycells |>
    dplyr::inner_join(
      composition,
      by = c("lon", "lat", "polity_code", "year"),
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      year = .data$year,
      land_use = "cropland",
      area_ha = .data$type_ha * .data$crop_frac * .data$polity_frac
    )
}

# Per-cell PHYSICAL cropland hectares, summed over the LUH2 cropland classes.
# Mirrors .n_cropland_ha() (R/n_balance_spatialize.R) but treats years = NULL as
# "every year the surface covers" instead of filtering to an empty table.
.als_type_cropland <- function(data, years) {
  raw <- data$type_cropland %||% .n_read_grid_input("type_cropland", years)
  .check_columns(
    raw,
    c("lon", "lat", "year", "luh2_type", "type_ha"),
    "type_cropland"
  )
  raw <- tibble::as_tibble(raw)
  if (!is.null(years)) {
    raw <- dplyr::filter(raw, .data$year %in% years)
  }
  if (nrow(raw) == 0L) {
    return(tibble::tibble(
      lon = raw$lon[0L],
      lat = raw$lat[0L],
      year = raw$year[0L],
      type_ha = double()
    ))
  }
  dt <- data.table::setDT(list(
    lon = raw$lon,
    lat = raw$lat,
    year = raw$year,
    type_ha = raw$type_ha
  ))
  dt <- dt[,
    .(type_ha = sum(type_ha, na.rm = TRUE)),
    by = c("lon", "lat", "year")
  ]
  dt <- dt[is.finite(type_ha) & type_ha > 0]
  .als_dt_to_tibble(dt)
}

# Each polycell's crop composition as shares summing to 1 per year: the
# harvested hectares the crop allocation puts there (its weight times the
# polity-crop's national harvested area; a crop the allocation does not place
# spread over the polity's cropland by the fallback weight), pooled to
# commodity balance items. Harvested hectares are used only to apportion the
# physical hectares, never as an area themselves.
.als_crop_composition <- function(
  data,
  cell_polity,
  years,
  raw_cell_polity = cell_polity
) {
  if (!.als_has_polity_key(raw_cell_polity)) {
    .crop_alloc_require_legacy(data$crop_allocation$weights)
    .crop_alloc_legacy_check(data$harvested_area)
  }
  allocation <- if (!is.null(data$crop_allocation)) {
    .crop_allocation_check(data$crop_allocation, years)
  } else {
    .crop_allocation(
      years,
      .normalize_carbon_support(raw_cell_polity, "cell_polity"),
      data
    )
  }
  weights <- .ensure_polity_key(allocation$weights) |>
    dplyr::filter(!is.na(.data$polity_code))
  fallback <- .ensure_polity_key(allocation$fallback) |>
    dplyr::filter(!is.na(.data$polity_code))
  national <- .als_harvested_area(data, years)
  placed <- weights |>
    dplyr::inner_join(
      national,
      by = c("polity_code", "item_prod_code", "year")
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_prod_code = .data$item_prod_code,
      year = .data$year,
      harvested_ha = .data$area_weight * .data$faostat_area_ha
    )
  moved <- national |>
    dplyr::anti_join(
      weights,
      by = c("polity_code", "item_prod_code", "year")
    ) |>
    dplyr::inner_join(
      fallback,
      by = c("polity_code", "year"),
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_prod_code = .data$item_prod_code,
      year = .data$year,
      harvested_ha = .data$cropland_weight * .data$faostat_area_ha
    )
  combined <- dplyr::bind_rows(placed, moved) |>
    dplyr::inner_join(.als_crop_item_codes(), by = "item_prod_code")
  if (nrow(combined) == 0L) {
    return(tibble::tibble(
      lon = double(),
      lat = double(),
      polity_code = character(),
      year = integer(),
      item_cbs_code = integer(),
      crop_frac = double()
    ))
  }
  dt <- data.table::setDT(list(
    lon = combined$lon,
    lat = combined$lat,
    polity_code = combined$polity_code,
    year = combined$year,
    item_cbs_code = combined$item_cbs_code,
    harvested_ha = combined$harvested_ha
  ))
  dt <- dt[,
    .(harvested_ha = sum(harvested_ha)),
    by = c("lon", "lat", "polity_code", "year", "item_cbs_code")
  ]
  dt <- dt[is.finite(harvested_ha) & harvested_ha > 0]
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      lon = double(),
      lat = double(),
      polity_code = character(),
      year = integer(),
      item_cbs_code = integer(),
      crop_frac = double()
    ))
  }
  tot <- dt[,
    .(area_ha = sum(harvested_ha)),
    by = c("lon", "lat", "polity_code", "year")
  ]
  dt[
    tot,
    on = c("lon", "lat", "polity_code", "year"),
    c("crop_frac") := harvested_ha / area_ha
  ]
  dt[, harvested_ha := NULL]
  .als_dt_to_tibble(dt)
}

# The national harvested area per polity, production item and year, the area
# every allocation weight is scaled to.
.als_harvested_area <- function(data, years) {
  raw <- if (!is.null(data$harvested_area)) {
    .ensure_polity_key(data$harvested_area)
  } else {
    .als_harvested_from_prod(
      data$primary_prod %||% get_primary_production(years = years)
    )
  }
  .check_columns(
    raw,
    c("polity_code", "item_prod_code", "year", "faostat_area_ha"),
    "harvested_area"
  )
  tibble::as_tibble(raw) |>
    dplyr::transmute(
      polity_code = as.character(.data$polity_code),
      item_prod_code = .as_integer_quiet(.data$item_prod_code),
      year = as.integer(.data$year),
      faostat_area_ha = as.numeric(.data$faostat_area_ha)
    ) |>
    dplyr::filter(
      !is.na(.data$polity_code),
      .data$year %in% years,
      is.finite(.data$faostat_area_ha),
      .data$faostat_area_ha > 0
    )
}

.als_harvested_from_prod <- function(primary_prod) {
  .crop_alloc_table_years(primary_prod)
  grass <- c(3000L, 3002L, 3003L)
  primary_prod |>
    .ensure_polity_key() |>
    dplyr::filter(
      .data$unit == "ha",
      !is.na(.data$polity_code),
      !is.na(.data$item_prod_code),
      is.na(.data$live_anim_code),
      !.data$item_cbs_code %in% grass
    ) |>
    dplyr::summarise(
      faostat_area_ha = sum(.data$value, na.rm = TRUE),
      .by = c("polity_code", "item_prod_code", "year")
    ) |>
    dplyr::filter(.data$faostat_area_ha > 0)
}

# Every CBS-mapped crop production code, via the same items_prod_full crosswalk
# .n_item_prod_codes() uses. Grass CBS items are excluded: grassland support is
# assembled from the LUH2 grassland class, not from the crop-pattern raster.
.als_crop_item_codes <- function() {
  grass <- c(3000L, 3002L, 3003L)
  whep::items_prod_full |>
    dplyr::transmute(
      item_prod_code = .as_integer_quiet(.data$item_prod_code),
      item_cbs_code = .as_integer_quiet(.data$item_cbs_code)
    ) |>
    dplyr::filter(
      !is.na(.data$item_prod_code),
      !is.na(.data$item_cbs_code),
      !.data$item_cbs_code %in% grass
    ) |>
    dplyr::distinct(.data$item_prod_code, .data$item_cbs_code)
}

# Polycells carrying cropland hectares that the crop allocation places no crop
# in. Their nitrogen cannot be attributed, so they are named rather than
# dropped in silence.
.als_warn_uncovered <- function(cropland_ha, composition) {
  key <- c("lon", "lat", "polity_code", "year")
  uncovered <- dplyr::anti_join(
    cropland_ha,
    dplyr::distinct(composition, dplyr::pick(dplyr::all_of(key))),
    by = key
  )
  if (nrow(uncovered) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "{nrow(uncovered)} polycell-year{?s}
           ({round(sum(uncovered$type_ha * uncovered$polity_frac), 1)} ha)
           have cropland but no crop in the crop allocation; they carry no
           cropland support.",
    "i" = "Supply {.field data$crop_allocation} covering {.field lon}/{.field
           lat} {unique(uncovered$lon)[1]}/{unique(uncovered$lat)[1]} and
           similar cells, or {.field data$ag_land_support} directly."
  ))
  invisible(NULL)
}

# ---- Grassland support -----------------------------------------------------

# LUH2 gridded grassland (pastr + range), all carried on CBS 3000. An injected
# grassland_ha bypasses the LUH2 read; grassland = "none" is an explicit
# cropland-only choice.
.als_grassland_support <- function(data, cell_polity, cropland, grassland) {
  if (grassland == "none") {
    return(.als_empty())
  }
  years <- sort(unique(cropland$year))
  raw <- if (!is.null(data$grassland_ha)) {
    if (nrow(data$grassland_ha) == 0L) {
      return(.als_empty())
    }
    .ensure_polity_key(data$grassland_ha)
  } else {
    .als_read_grassland(data, cell_polity, years, grassland)
  }
  if (is.null(raw) || nrow(raw) == 0L) {
    return(.als_empty())
  }
  .check_columns(
    raw,
    c("lon", "lat", "polity_code", "year", "area_ha"),
    "grassland_ha"
  )
  .als_warn_year_gap(years, sort(unique(raw$year)))
  .als_grassland_rows(raw, years)
}

# Shape a gridded grassland layer onto the support contract. All pasture and
# rangeland is carried on CBS 3000: no intensive/extensive class is inferred.
.als_grassland_rows <- function(raw, years) {
  raw |>
    dplyr::filter(!is.na(.data$polity_code), .data$year %in% years) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = as.character(.data$polity_code),
      item_cbs_code = 3000L,
      year = as.integer(.data$year),
      land_use = "grassland",
      area_ha = .data$area_ha
    )
}

.als_read_grassland <- function(data, cell_polity, years, grassland) {
  if (grassland == "gridded_pasture") {
    return(.als_read_gridded_pasture(data, cell_polity, years))
  }
  .als_read_luh2_grassland(data, cell_polity, years)
}

# The prepared per-cell pasture + rangeland surface, the same contract
# spatialize_livestock() already consumes. It shares the cropland surface's grid
# and 1851-2023 span, so a full-period run needs no grassland back-fill. Border
# cells are split by the SAME cell_polity crosswalk the cropland side uses.
.als_read_gridded_pasture <- function(data, cell_polity, years) {
  raw <- data$gridded_pasture %||% .n_read_grid_input("gridded_pasture", years)
  .check_columns(
    raw,
    c("lon", "lat", "year", "pasture_ha", "rangeland_ha"),
    "gridded_pasture"
  )
  join_cols <- .als_cell_polity_join_cols(cell_polity)
  tibble::as_tibble(raw) |>
    dplyr::filter(.data$year %in% years) |>
    dplyr::inner_join(
      dplyr::select(
        cell_polity,
        dplyr::all_of(c(join_cols, "polity_code", "polity_frac"))
      ),
      by = join_cols,
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      year = .data$year,
      area_ha = (.data$pasture_ha + .data$rangeland_ha) * .data$polity_frac
    )
}

# Read the gridded LUH2 grassland class for the years LUH2 actually covers,
# splitting border cells by the SAME cell_polity crosswalk the cropland side
# uses. Uses LUH2's own grassland hectares (`fraction * cell_area_ha`), matching
# `read_luh2_landuse(area_basis = "luh2_fraction")` bit-for-bit natively on
# `(polity_code, year)`.
.als_read_luh2_grassland <- function(data, cell_polity, years) {
  covered <- .als_luh2_years(data, years)
  if (length(covered) == 0L) {
    return(NULL)
  }
  states <- data$states %||% .luh2_read_states_source(years = covered)
  join_cols <- .als_cell_polity_join_cols(cell_polity)
  tibble::as_tibble(states) |>
    dplyr::filter(.data$year %in% covered) |>
    .luh2_map_classes() |>
    dplyr::filter(.data$land_use == "grassland") |>
    dplyr::mutate(area_ha = .data$fraction * .cell_area_ha_lat(.data$lat)) |>
    dplyr::inner_join(
      dplyr::select(
        cell_polity,
        dplyr::all_of(c(join_cols, "polity_code", "polity_frac"))
      ),
      by = join_cols,
      relationship = "many-to-many"
    ) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      year = .data$year,
      area_ha = .data$area_ha * .data$polity_frac
    )
}

# The requested years LUH2 can actually serve, taken from the injected states or
# from the local states.nc time axis -- never from a hardcoded end year. With
# neither available the request is passed through so the reader itself reports
# the missing input.
.als_luh2_years <- function(data, years) {
  if (!is.null(data$states)) {
    return(intersect(years, unique(data$states$year)))
  }
  nc_path <- file.path(.luh2_states_dir(), "states.nc")
  if (!file.exists(nc_path)) {
    return(years)
  }
  intersect(years, .luh2_nc_years(nc_path))
}

# Years with cropland support but no grassland support (LUH2 v2h ends before the
# cropland surface does). Named rather than back-filled with a fabricated area.
.als_warn_year_gap <- function(requested, covered) {
  missing <- setdiff(requested, covered)
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "No gridded grassland support for {length(missing)} year{?s}
           ({min(missing)}-{max(missing)}), which carry cropland support only.",
    "i" = "LUH2 v2h ends before the cropland surface does. Supply
           {.field data$grassland_ha} to cover those years."
  ))
  invisible(NULL)
}

# ---- Shared -----------------------------------------------------------------

.als_dt_to_tibble <- function(dt) {
  data.table::setDF(dt)
  attr(dt, ".internal.selfref") <- NULL
  tibble::as_tibble(dt)
}

# Sum the two sides onto the support key and drop non-positive area, the
# contract .ni_land_support() (R/n_balance_inputs.R) validates.
.als_finalise <- function(cropland, grassland) {
  dt <- data.table::rbindlist(list(cropland, grassland), use.names = TRUE)
  if (nrow(dt) == 0L) {
    return(.als_empty())
  }
  dt <- dt[!is.na(polity_code) & is.finite(area_ha) & area_ha > 0]
  if (nrow(dt) == 0L) {
    return(.als_empty())
  }
  dt <- dt[,
    .(area_ha = sum(area_ha)),
    by = c("lon", "lat", "polity_code", "item_cbs_code", "year", "land_use")
  ]
  data.table::setorderv(
    dt,
    c("year", "polity_code", "lon", "lat", "item_cbs_code"),
    na.last = TRUE
  )
  .als_dt_to_tibble(dt)
}

.als_legacy_boundary_out <- function(out, area_map, polity_validity) {
  out |>
    dplyr::left_join(
      area_map,
      by = c("polity_code", "year"),
      relationship = "many-to-one"
    ) |>
    dplyr::select(
      "lon",
      "lat",
      "area_code",
      "item_cbs_code",
      "year",
      "land_use",
      "area_ha"
    ) |>
    dplyr::arrange(
      .data$year,
      .data$area_code,
      .data$lon,
      .data$lat,
      .data$item_cbs_code
    ) |>
    .resolve_polity_validity(polity_validity)
}

.als_resolve_validity_native <- function(table, polity_validity) {
  out_of_span <- .als_native_out_of_span(table)
  if (any(out_of_span)) {
    bad_codes <- sort(unique(table$polity_code[out_of_span]))
    bad_years <- table$year[out_of_span]
    fate <- c(
      keep = "kept as-is",
      flag = "kept and flagged in reporting_polity_out_of_span",
      drop = "dropped"
    )[[polity_validity]]
    cli::cli_warn(
      c(
        "!" = "{sum(out_of_span)} row{?s} over {length(bad_codes)}
               polit{?y/ies} did not exist in that row's year (years
               {min(bad_years)}-{max(bad_years)}); they are {fate}.",
        i = "Polity codes: {.val {bad_codes}}."
      ),
      class = "whep_report",
      report_kind = "polity_validity"
    )
  }
  if (polity_validity == "drop") {
    table <- table[!out_of_span, , drop = FALSE]
  } else if (polity_validity == "flag") {
    table <- dplyr::mutate(table, reporting_polity_out_of_span = out_of_span)
  }
  .add_reporting_polity_columns(table)
}

.als_native_out_of_span <- function(table) {
  if (nrow(table) == 0L) {
    return(logical(0L))
  }
  pols <- whep::polities
  idx <- match(table$polity_code, pols$polity_code)
  starts <- as.integer(pols$start_year[idx])
  ends <- as.integer(pols$end_year[idx])
  yr <- as.integer(table$year)
  !is.na(starts) & !is.na(ends) & (yr < starts | yr > ends)
}

.als_empty <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    land_use = character(),
    area_ha = double()
  )
}

# A real build_ag_land_support() run over two cells, one of them shared 60/40
# between two polities: 1000 physical cropland ha split 75/25 by a 0.9/0.3
# wheat/barley pattern, and the LUH2 grassland fraction of each cell.
.example_ag_land_support <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~area_code,
    ~item_cbs_code,
    ~year,
    ~land_use,
    ~area_ha,
    0.25,
    50.25,
    10L,
    2511L,
    2010L,
    "cropland",
    750,
    0.25,
    50.25,
    10L,
    2513L,
    2010L,
    "cropland",
    250,
    0.25,
    50.25,
    10L,
    3000L,
    2010L,
    "grassland",
    1976.55,
    0.75,
    50.25,
    10L,
    2511L,
    2010L,
    "cropland",
    300,
    0.75,
    50.25,
    10L,
    3000L,
    2010L,
    "grassland",
    2371.86,
    0.75,
    50.25,
    20L,
    2511L,
    2010L,
    "cropland",
    200,
    0.75,
    50.25,
    20L,
    3000L,
    2010L,
    "grassland",
    1581.24
  ) |>
    .add_reporting_polity_columns()
}
