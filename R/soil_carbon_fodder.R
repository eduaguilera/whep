# Fodder crop spatial layer for the soil carbon inputs (whep#1118).
#
# The `spatialize-crop-patterns` pin carried no fodder crop until whep#1271
# mapped the 16 forage layers of the Monfreda et al. (2008) 175-crop archive
# in `inst/extdata/earthstat_mapping.csv`; until then 15 were unmapped
# (`no_fao_crop_name`) and `legumenes` fed 463 "Other vegetables".
# At 2010 that left 293.7 of the 310.0 Mt C the crop-pattern join cannot
# place on fodder items, and `method_unspatialized = "reallocate"` spreads it
# uniformly over the polity's cropland. The rasters themselves exist and are
# reproducibly obtainable (`inst/scripts/download/download_monfreda.R`); this
# file reads them so the fodder carbon can be placed where Monfreda puts the
# fodder harvested area instead, as `method_unspatialized = "fodder_pattern"`
# (the default).
#
# The 0.5-degree layer those rasters reduce to is WHEP-built, so it is a pin,
# `spatialize-fodder-patterns`, produced by
# `inst/scripts/prepare_fodder_patterns.R`; `WHEP_MONFREDA_DIR` is only an
# override that rebuilds it from a local copy of the rasters.
#
# The crop-pattern pin now carries the same pooled layer (whep#1271), so under
# `method_crop_weights = "static"` the crop-pattern join places the fodder
# crops itself and this layer fills nothing. It is still what places them
# under the default `"spatialized"` weights: those come from
# `build_gridded_landuse()`, which grids only the crops in `cft_mapping.csv`,
# and fodder is kept out of that table (whep#1372). Retire this pin once
# whep#1372 is settled, not before.
#
# Source: Monfreda, C., N. Ramankutty and J. A. Foley (2008), Farming the
# planet: 2. Geographic distribution of crop areas, yields, physiological
# types, and net primary production in the year 2000, Global Biogeochem.
# Cycles 22, GB1022, doi:10.1029/2007GB002947. Every layer below is in group
# "Forage" of the archive's METADATA_HarvestedAreaYield175Crops_June2018.pdf.

# EarthStat forage layer -> FAOSTAT item_prod_code.
#
# The archive's metadata gives no FAO name for these layers (its Cropname_FAO
# column repeats the EarthStat code), so the codes are matched on the layer
# name against the FAOSTAT forage items in `items_prod_full`: assumed,
# unverified against a Monfreda table. `earthstat_mapping.csv` carries the
# same 16 codes, and `test_earthstat_mapping.R` keeps the two in step. The match is one-to-one -- 16 layers,
# 16 FAOSTAT forage items -- which is what makes the name reading unambiguous
# for all but `fornes` ("forage nes" -> 651 Forage products) and `vegfor`
# (-> 655 Vegetables and roots fodder), the two catch-all classes.
.fodder_earthstat_layers <- function() {
  tibble::tribble(
    ~earthstat_name, ~item_prod_code,
    "maizefor",      "636",
    "sorghumfor",    "637",
    "ryefor",        "638",
    "grassnes",      "639",
    "clover",        "640",
    "alfalfa",       "641",
    "oilseedfor",    "642",
    "legumenes",     "643",
    "cabbagefor",    "644",
    "mixedgrass",    "645",
    "turnipfor",     "646",
    "beetfor",       "647",
    "carrotfor",     "648",
    "swedefor",      "649",
    "fornes",        "651",
    "vegfor",        "655"
  )
}

# The fodder layer in the same shape `.sci_read_crop_patterns()` returns
# (`lon`, `lat`, `item_prod_code`, `crop_area_ha`), so a fodder crop is gridded
# exactly as it would be had the crop-pattern pin carried it: the static
# harvest fraction times the cell's mean gridded cropland.
#
# The harvest fractions come from the `spatialize-fodder-patterns` pin, which
# is `.sci_fodder_harvest_fraction()` run once on the Monfreda rasters (see
# `inst/scripts/prepare_fodder_patterns.R`). `WHEP_MONFREDA_DIR`, when set,
# overrides the pin by rebuilding the same layer from those rasters; a set but
# wrong path aborts rather than falling back to the pin, and nothing here falls
# back to uniform reallocation.
.sci_read_fodder_patterns <- function(monfreda_dir = NULL) {
  .sci_combine_crop_patterns(
    .sci_fodder_fractions(
      .resolve_whep_path(monfreda_dir, "WHEP_MONFREDA_DIR", required = FALSE)
    ),
    whep_read_file("spatialize-gridded-cropland")
  )
}

.sci_fodder_fractions <- function(monfreda_dir) {
  if (.has_path(monfreda_dir)) {
    return(.sci_fodder_harvest_fraction(monfreda_dir))
  }
  whep_read_file("spatialize-fodder-patterns")
}

# Per-cell harvest fraction of fodder at 0.5 degrees, aggregated from the
# archive's 5-arcminute HarvestedAreaFraction rasters the same way
# `prepare_crop_patterns()` builds the crop pin (mean over the 6 x 6 block,
# then the float32 underflow floor), and then POOLED: every fodder item gets
# the sum of all 16 forage layers, through the same `.share_pattern_groups()`
# the crop pin uses for its own pooled group.
#
# Pooled rather than per item because the per-item layers describe the
# circa-2000 reporting vocabulary, not where each fodder item is grown in
# later years. The United States reports 639 "Forage and silage, grasses nes"
# at 2010 (18.3 Mt C of the unplaced carbon), but Monfreda's `grassnes` layer
# has 56 US cells, all south of 33 N along the Mexican border -- Mexican
# grassnes spilling across border cells -- so a per-item layer would put that
# carbon on the Rio Grande (L1 against uniform = 2.00: disjoint support). The
# pooled layer is where Monfreda puts the fodder crops as a group, which is
# the claim the source supports.
.sci_fodder_harvest_fraction <- function(monfreda_dir, target_res = 0.5) {
  geotiff_dir <- .sci_monfreda_geotiff_dir(monfreda_dir)
  if (!requireNamespace("terra", quietly = TRUE)) {
    cli::cli_abort(
      "{.pkg terra} is needed to read the Monfreda fodder rasters."
    )
  }
  layers <- .fodder_earthstat_layers()
  purrr::map2(
    layers$earthstat_name,
    layers$item_prod_code,
    \(name, code) .sci_read_fodder_layer(geotiff_dir, name, code, target_res)
  ) |>
    dplyr::bind_rows() |>
    .share_pattern_groups(dplyr::mutate(layers, pattern_group = "fodder"))
}

# The GeoTiff directory, from either the dataset folder the download script
# writes (`<dest_dir>/HarvestedAreaYield175Crops_Geotiff`) or its `GeoTiff`
# child. Aborts with the instruction when the path is unset or wrong: never a
# silent fallback to the pin or to uniform reallocation.
.sci_monfreda_geotiff_dir <- function(monfreda_dir) {
  if (!.has_path(monfreda_dir)) {
    cli::cli_abort(
      c(
        "Rebuilding the fodder layer needs the Monfreda et al. (2008) crop
         rasters.",
        i = "Run {.file inst/scripts/download/download_monfreda.R} and pass
             its {.file HarvestedAreaYield175Crops_Geotiff} folder. Unless
             {.envvar WHEP_MONFREDA_DIR} is set, the soil carbon builders
             read the {.val spatialize-fodder-patterns} pin instead."
      ),
      class = "whep_missing_monfreda"
    )
  }
  candidates <- c(file.path(monfreda_dir, "GeoTiff"), monfreda_dir)
  found <- candidates[dir.exists(file.path(candidates, "alfalfa"))]
  if (length(found) == 0) {
    cli::cli_abort(
      c(
        "No Monfreda forage layers under {.path {monfreda_dir}}.",
        i = "Expected {.file GeoTiff/alfalfa/alfalfa_HarvestedAreaFraction.tif}
             beneath {.envvar WHEP_MONFREDA_DIR}."
      ),
      class = "whep_missing_monfreda"
    )
  }
  found[[1]]
}

.sci_read_fodder_layer <- function(geotiff_dir, name, code, target_res) {
  path <- file.path(
    geotiff_dir,
    name,
    paste0(name, "_HarvestedAreaFraction.tif")
  )
  if (!file.exists(path)) {
    cli::cli_abort(
      "Monfreda forage layer {.val {name}} is missing: {.path {path}}.",
      class = "whep_missing_monfreda"
    )
  }
  r <- terra::rast(path)
  fact <- max(1L, as.integer(round(target_res / terra::res(r)[[1]])))
  if (fact > 1L) {
    r <- terra::aggregate(r, fact = fact, fun = "mean", na.rm = TRUE)
  }
  df <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE)
  tibble::tibble(
    lon = df[[1]],
    lat = df[[2]],
    item_prod_code = code,
    harvest_fraction = df[[3]]
  ) |>
    dplyr::filter(
      is.finite(.data$harvest_fraction),
      .data$harvest_fraction >= .crop_pattern_signal_floor()
    )
}

.sci_fodder_grid_weights <- function(country_grid, fodder_patterns) {
  if (is.null(fodder_patterns) || nrow(fodder_patterns) == 0) {
    cli::cli_abort(
      c(
        "The fodder layer for {.code method_unspatialized =
         \"fodder_pattern\"} has no rows.",
        i = "Check {.code data$fodder_patterns}, the
             {.val spatialize-fodder-patterns} pin, or the rasters under
             {.envvar WHEP_MONFREDA_DIR}."
      ),
      class = "whep_absent_input"
    )
  }
  check_inputs_supplied(fodder_patterns, "crop_area_ha")
  # Legacy `area_code` branch retained solely for unmigrated crop_allocation.R.
  if (
    rlang::has_name(country_grid, "area_code") &&
      !rlang::has_name(country_grid, "polity_code")
  ) {
    return(.sci_grid_weights(country_grid, fodder_patterns))
  }
  .sci_fodder_polity_weights(country_grid, fodder_patterns)
}

.sci_fodder_polity_weights <- function(country_grid, fodder_patterns) {
  grid <- .normalize_carbon_support(country_grid)
  g_dt <- data.table::setDT(list(
    lon = round(grid$lon, 2),
    lat = round(grid$lat, 2),
    polity_code = as.character(grid$polity_code),
    cell_area_frac = grid$cell_area_frac
  ))
  f_dt <- data.table::setDT(list(
    lon = round(fodder_patterns$lon, 2),
    lat = round(fodder_patterns$lat, 2),
    item_prod_code = as.character(fodder_patterns$item_prod_code),
    crop_area_ha = as.numeric(fodder_patterns$crop_area_ha)
  ))
  f_dt <- f_dt[is.finite(crop_area_ha) & crop_area_ha > 0]
  if (nrow(f_dt) > 1L) {
    f_dt <- f_dt[,
      lapply(.SD, sum),
      by = c("lon", "lat", "item_prod_code"),
      .SDcols = "crop_area_ha"
    ]
  }
  joined <- g_dt[
    f_dt,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  data.table::set(
    joined,
    j = "crop_area_ha",
    value = joined$crop_area_ha * joined$cell_area_frac
  )
  joined <- joined[is.finite(crop_area_ha) & crop_area_ha > 0]
  if (nrow(joined) == 0L) {
    out <- tibble::tibble(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      item_prod_code = character(0L),
      crop_area_ha = numeric(0L),
      area_weight = numeric(0L)
    )
    return(whep_carry_access(out, country_grid, fodder_patterns))
  }
  group_cols <- c("polity_code", "item_prod_code")
  joined[, area_weight := crop_area_ha / sum(crop_area_ha), by = group_cols]
  keep_cols <- c(
    "lon",
    "lat",
    "polity_code",
    "item_prod_code",
    "crop_area_ha",
    "area_weight"
  )
  lst <- as.list(joined[, keep_cols, with = FALSE])
  attr(lst, ".internal.selfref") <- NULL
  out <- tibble::new_tibble(lst, nrow = nrow(joined))
  whep_carry_access(out, country_grid, fodder_patterns)
}

# Add the fodder layer's cell weights for the polity-crops the crop-pattern
# weights do not already place. A crop that the crop pattern carries keeps its
# own cells: the fodder layer only fills the hole, it never overrides a layer.
#
# An empty or all-zero layer is refused, not passed through: it would leave
# every fodder crop on the uniform rule while the rows say "fodder_pattern",
# and the carbon totals would reconcile either way.
.sci_fodder_merge <- function(
  weights,
  country_grid,
  fodder_patterns,
  fodder_grid = NULL
) {
  fodder_base <- fodder_grid %||%
    .sci_fodder_grid_weights(country_grid, fodder_patterns)
  if (data.table::is.data.table(fodder_base)) {
    fodder_base <- tibble::new_tibble(
      .subset(fodder_base, seq_along(fodder_base)),
      nrow = nrow(fodder_base)
    ) |>
      whep_carry_access(fodder_base)
  }
  geo_col <- if (
    rlang::has_name(weights, "area_code") &&
      !rlang::has_name(weights, "polity_code") &&
      rlang::has_name(fodder_base, "area_code")
  ) {
    "area_code"
  } else {
    "polity_code"
  }
  f_items <- unique(fodder_base$item_prod_code)
  w_in_f <- weights$item_prod_code %in% f_items
  f_dt <- data.table::setDT(list(
    .geo = fodder_base[[geo_col]],
    item_prod_code = fodder_base$item_prod_code
  ))
  if (!any(w_in_f)) {
    if (nrow(fodder_base) == 0L) {
      return(list(
        weights = weights,
        added = .sci_empty_fodder_added(weights, geo_col)
      ))
    }
    f_kept <- fodder_base
    u_dt <- unique(f_dt)
  } else {
    w_sub <- unique(data.table::setDT(list(
      .geo = weights[[geo_col]][w_in_f],
      item_prod_code = weights$item_prod_code[w_in_f]
    )))
    hit <- w_sub[f_dt, on = c(".geo", "item_prod_code"), which = TRUE]
    keep <- is.na(hit)
    if (!any(keep)) {
      return(list(
        weights = weights,
        added = .sci_empty_fodder_added(weights, geo_col)
      ))
    }
    f_kept <- fodder_base[keep, , drop = FALSE]
    u_dt <- unique(f_dt[keep])
  }
  added <- tibble::new_tibble(
    stats::setNames(
      list(u_dt[[".geo"]], u_dt$item_prod_code),
      c(geo_col, "item_prod_code")
    ),
    nrow = nrow(u_dt)
  )
  out <- data.table::rbindlist(
    list(weights, f_kept),
    use.names = TRUE,
    fill = TRUE
  )
  lst <- as.list(out)
  attr(lst, ".internal.selfref") <- NULL
  out_tbl <- whep_carry_access(
    tibble::new_tibble(lst, nrow = nrow(out)),
    weights,
    fodder_base
  )
  list(weights = out_tbl, added = whep_carry_access(added, fodder_base))
}

.sci_empty_fodder_added <- function(weights, geo_col) {
  ea <- tibble::tibble(item_prod_code = weights$item_prod_code[0L])
  ea[[geo_col]] <- weights[[geo_col]][0L]
  dplyr::relocate(ea, dplyr::all_of(geo_col))
}

# One year's components that the fodder layer placed. Taken per year, because
# under `method_crop_weights = "spatialized"` the crop weights -- and so the
# polity-crops the fodder layer fills -- change from year to year.
.sci_fodder_placed <- function(chunk, added) {
  if (is.null(added)) {
    return(NULL)
  }
  dplyr::semi_join(chunk, added, by = c("polity_code", "item_prod_code"))
}

# Report the carbon the fodder layer placed, so the move from uniform
# reallocation is visible and sized. Informational: placing carbon on a sourced
# layer is not a loss.
.sci_inform_fodder_placed <- function(placed) {
  if (is.null(placed) || nrow(placed) == 0) {
    return(invisible(NULL))
  }
  n <- nrow(placed)
  mass <- round(sum(placed$c_mass_mg, na.rm = TRUE), 3)
  cli::cli_inform(c(
    i = "{cli::qty(n)}{n} polity-crop carbon component{?s} ({mass} Mg C)
         placed on the Monfreda et al. (2008) fodder layer."
  ))
  invisible(placed)
}
