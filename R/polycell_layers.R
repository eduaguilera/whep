# Input layers for the polycell support table (plan
# `plans/2026-08-03-polycell-spatial-support.md`, DA-6, DA-9, DA-17).
#
# Every reader here resolves its path from an environment variable and aborts
# with an instruction when it is unset, so no absolute machine path is baked
# into the package.

#' Read the GLWD inland-water fraction on the 0.5-degree grid
#'
#' @description
#' Returns the Global Lakes and Wetlands Database surface-water fraction of each
#' 0.5-degree cell. `water_frac` is a fraction of the **whole** cell, so the
#' water area of a cell is `water_frac * cell_area_ha`.
#'
#' This is the inland-water source for [build_polycell_support()]. It is
#' preferred over `ne_10m_lakes`, which carries roughly half of global inland
#' water and omits the Caspian Sea entirely.
#'
#' The fraction is derived from the GLWD rasters
#' `inst/scripts/download/download_hydrology.R` fetches from the published
#' figshare DOI, through [glwd_water_fraction()] -- the same derivation
#' `inst/scripts/prepare_spatialize_all.R` uses to write LPJmL's own
#' `lakes_rivers` input, so the two cannot drift.
#'
#' Until WHEP settled on GLWD v2 this read LPJmL's
#' `glwd_lakes_and_rivers_30arcmin.clm` and a companion `grid.clm` instead.
#' That pair is derived from GLWD **v1**, no script in this repository produces
#' it, and it gives 2.4759 Mkm2 of inland water over the 67,420-cell CRU land
#' mask against v2's 3.2480 Mkm2. Any figure quoted against the old layer has
#' to be re-measured rather than carried across.
#'
#' @param dir Directory holding `GLWD/`, as `download_hydrology.R` lays it out.
#'   Defaults to `Sys.getenv("WHEP_LPJML_INPUT_DIR")`.
#'
#' @return A `tibble` with `lon`, `lat` and `water_frac`, one row per cell the
#'   rasters cover.
#' @export
#'
#' @source
#'   Lehner, B., Anand, M., Fluet-Chouinard, E. et al. (2025). Mapping the
#'   world's inland surface waters: an update to the Global Lakes and Wetlands
#'   Database (GLWD v2). *Earth System Science Data* 17, 2277-2329.
#'   \doi{10.5194/essd-17-2277-2025}
#'
#' @examples
#' # Requires WHEP_LPJML_INPUT_DIR to be set; not run without it.
#' if (
#'   requireNamespace("terra", quietly = TRUE) &&
#'     nzchar(Sys.getenv("WHEP_LPJML_INPUT_DIR"))
#' ) {
#'   read_glwd_water()
#' }
read_glwd_water <- function(dir = NULL) {
  dir <- .whep_layer_dir(dir, "WHEP_LPJML_INPUT_DIR", "the GLWD download")
  glwd_water_fraction(file.path(dir, "GLWD"))
}

#' Derive the lake-and-river fraction of each 0.5-degree cell from GLWD
#'
#' @description
#' Aggregates the Global Lakes and Wetlands Database rasters to the 0.5-degree
#' grid as a fraction of the whole cell. This is the one implementation of that
#' derivation in WHEP: [read_glwd_water()] calls it for
#' [build_polycell_support()], and `inst/scripts/prepare_spatialize_all.R`
#' calls it to write LPJmL's `lakes_rivers` input. It used to live only in that
#' script, so the polycell producer read a hand-made `.clm` artefact of an
#' LPJmL run instead and the two answers were free to diverge.
#'
#' @section Which classes count as inland water:
#' GLWD v2 is a **33-class wetland map**, not a water fraction, so a subset has
#' to be chosen and the choice is a judgement rather than a lookup. Taken here:
#' lakes as classes 1-3 (freshwater lake, saline lake, reservoir) and rivers as
#' class 7 (small streams). Everything else -- palustrine and riverine wetland,
#' peatland, mangrove, saltmarsh, rice paddies -- is **excluded**: those are
#' land that is wet, not surface water, and `build_polycell_support()` books
#' them under `land_area_ha`.
#'
#' Under GLWD v1 the equivalent classes are 1 (lakes) and 3 (rivers). The two
#' vintages are not interchangeable and give totals about 20% apart; see
#' [read_glwd_water()].
#'
#' Class membership is multiplied by the companion `area_pct` raster where one
#' is present, so a partially covered source pixel contributes its own fraction
#' rather than counting whole.
#'
#' @param glwd_dir Directory holding the GLWD rasters, as
#'   `inst/scripts/download/download_hydrology.R` lays them out: `GLWD_v2/` for
#'   v2, or `glwd_3/hdr.adf` / `glwd_3.tif` for v1.
#' @param cells Optional `tibble` of `lon`/`lat` cell centres to sample at.
#'   `NULL` (default) returns every cell of the 0.5-degree grid the rasters
#'   cover.
#'
#' @return A `tibble` with `lon`, `lat` and `water_frac`, carrying a
#'   `"glwd_version"` attribute of `"v1"` or `"v2"`.
#' @export
#'
#' @examples
#' # Requires the GLWD download; not run without it.
#' if (
#'   requireNamespace("terra", quietly = TRUE) &&
#'     nzchar(Sys.getenv("WHEP_LPJML_INPUT_DIR"))
#' ) {
#'   glwd_water_fraction(
#'     file.path(Sys.getenv("WHEP_LPJML_INPUT_DIR"), "GLWD")
#'   )
#' }
glwd_water_fraction <- function(glwd_dir, cells = NULL) {
  rlang::check_installed("terra")
  src <- .glwd_source(glwd_dir)
  classes <- .glwd_water_classes(src$version)

  glwd <- terra::rast(src$path)
  # The class raster is categorical, so it is reclassified to a 0/1 membership
  # mask and only then weighted and averaged. Aggregating class CODES would
  # average the code numbers, which means nothing.
  frac <- .glwd_class_fraction(glwd, classes, .glwd_area_pct(src))
  out <- .glwd_sample(frac, cells)
  attr(out, "glwd_version") <- src$version
  out
}

# v2 is preferred when present: it is what `download_hydrology.R` fetches. The
# 50pct variant is excluded deliberately -- it is a thresholded map, not the
# class map this derivation reclassifies.
.glwd_source <- function(glwd_dir) {
  v2_dir <- file.path(glwd_dir, "GLWD_v2")
  v2 <- Filter(
    \(p) !grepl("50pct", p),
    list.files(
      v2_dir,
      pattern = "(main_class|dominant|combined).*\\.tif$",
      recursive = TRUE,
      full.names = TRUE
    )
  )
  if (length(v2) > 0L) {
    return(list(path = v2[[1L]], version = "v2", dir = v2_dir))
  }
  v1 <- c(
    file.path(glwd_dir, "glwd_3", "hdr.adf"),
    file.path(glwd_dir, "glwd_3.tif")
  )
  v1 <- v1[file.exists(v1)]
  if (length(v1) > 0L) {
    return(list(path = v1[[1L]], version = "v1", dir = glwd_dir))
  }
  cli::cli_abort(c(
    "No GLWD raster found under {.file {glwd_dir}}.",
    i = "Fetch it with {.file inst/scripts/download/download_hydrology.R}."
  ))
}

.glwd_water_classes <- function(version) {
  if (version == "v2") {
    return(c(lake = 1L, lake = 2L, lake = 3L, river = 7L))
  }
  c(lake = 1L, river = 3L)
}

.glwd_area_pct <- function(src) {
  if (src$version != "v2") {
    return(NULL)
  }
  pct <- list.files(
    src$dir,
    pattern = "area_pct.*\\.tif$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(pct) == 0L) {
    return(NULL)
  }
  terra::rast(pct[[1L]]) / 100
}

.glwd_class_fraction <- function(glwd, classes, area_pct) {
  mask <- terra::classify(
    glwd,
    cbind(unname(classes), rep(1, length(classes))),
    others = 0
  )
  if (!is.null(area_pct)) {
    mask <- mask * area_pct
    mask <- terra::classify(mask, cbind(NA, 0))
  }
  factor <- round(0.5 / terra::res(glwd)[[1L]])
  terra::aggregate(mask, fact = factor, fun = "mean", na.rm = FALSE)
}

# Water is a fraction, so a cell the raster does not cover is dry rather than
# unknown: `NA` here would propagate into `land_area_ha` as `NA` instead of
# leaving the cell wholly land.
.glwd_sample <- function(frac, cells) {
  if (is.null(cells)) {
    xy <- terra::xyFromCell(frac, seq_len(terra::ncell(frac)))
    values <- terra::values(frac)[, 1L]
    return(tibble::tibble(
      lon = .half_degree_centre(xy[, 1L]),
      lat = .half_degree_centre(xy[, 2L]),
      water_frac = pmin(1, pmax(0, dplyr::coalesce(values, 0)))
    ))
  }
  .pcs_require_cols(cells, c("lon", "lat"), "cells")
  # A caller's own coordinates are returned unchanged: they are the key the
  # caller will join on, and snapping them would be this function deciding
  # what grid the caller is using.
  values <- terra::values(frac)[
    terra::cellFromXY(frac, as.matrix(cells[, c("lon", "lat")])),
    1L
  ]
  out <- tibble::tibble(
    lon = cells$lon,
    lat = cells$lat,
    water_frac = pmin(1, pmax(0, dplyr::coalesce(values, 0)))
  )
  whep_carry_access(out, cells)
}

#' Read the Natural Earth glaciated-areas ice layer
#'
#' @description
#' Reads `ne_10m_glaciated_areas`, the ice source for
#' [build_polycell_support()]. A few features are invalid under the spherical
#' `s2` engine and GEOS-level `sf::st_make_valid()` does not repair them, so
#' `sf::st_area()` aborts with "Loop 0 is not valid". Those features are
#' repaired under the planar engine, and any that remain invalid are measured
#' with `terra::expanse()`, which does not go through `s2`, and reported rather
#' than silently dropped.
#'
#' The layer is a coarse present-day snapshot, so ice area does **not** vary
#' historically. That is acceptable only while ice is a reporting category
#' rather than a driver.
#'
#' @param dir Directory holding the shapefile. Defaults to
#'   `Sys.getenv("WHEP_NATURALEARTH_DIR")`, under which the layer is expected at
#'   `ne_10m_glaciated_areas/ne_10m_glaciated_areas.shp`.
#'
#' @return An `sf` table of glaciated polygons in WGS84, carrying a
#'   `s2_repaired` logical column. The `"unrepaired"` attribute is a `tibble` of
#'   the features that stayed `s2`-invalid, with their `terra::expanse()` area.
#' @export
#'
#' @examples
#' # Requires WHEP_NATURALEARTH_DIR to be set; not run without it.
#' if (
#'   requireNamespace("sf", quietly = TRUE) &&
#'     requireNamespace("terra", quietly = TRUE) &&
#'     nzchar(Sys.getenv("WHEP_NATURALEARTH_DIR"))
#' ) {
#'   read_glaciated_areas()
#' }
read_glaciated_areas <- function(dir = NULL) {
  rlang::check_installed(c("sf", "terra"))
  dir <- .whep_layer_dir(dir, "WHEP_NATURALEARTH_DIR", "the Natural Earth data")
  path <- file.path(
    dir,
    "ne_10m_glaciated_areas",
    "ne_10m_glaciated_areas.shp"
  )
  if (!file.exists(path)) {
    cli::cli_abort("Ice layer not found at {.file {path}}.")
  }
  path |>
    sf::read_sf() |>
    sf::st_transform(4326) |>
    .repair_s2_polygons()
}

#' Read the LUH2 terrestrial-area validation layer
#'
#' @description
#' Reads `staticData_quarterdeg.nc` and returns `(1 - icwtr) * carea` summed to
#' the 0.5-degree grid: the terrestrial area LUH2 itself implies. This is the
#' DA-5 validation layer for [build_polycell_support()] and is never a
#' production mask, because `icwtr` includes the ocean as well as ice and inland
#' water, and because LUH2 misses small islands its own 0.25-degree mask calls
#' sea.
#'
#' @param vintage Which LUH2 tree to read. `"GCB2022"` (default) is the
#'   `UofMD-landState-LUH2-GCB2022` release under
#'   `Sys.getenv("WHEP_LUH2_DIR")`; `"v2h"` is the base release under
#'   `Sys.getenv("WHEP_LUH2_V2H_DIR")`.
#' @param dir Directory holding `staticData_quarterdeg.nc`, overriding the
#'   vintage's environment variable.
#'
#' @return A `tibble` with `lon`, `lat` and `terrestrial_ha` on the 0.5-degree
#'   grid, carrying the vintage in its `"luh2_vintage"` attribute.
#' @export
#'
#' @examples
#' # Requires WHEP_LUH2_DIR to be set; not run without it.
#' if (
#'   requireNamespace("ncdf4", quietly = TRUE) &&
#'     nzchar(Sys.getenv("WHEP_LUH2_DIR"))
#' ) {
#'   read_luh2_terrestrial(vintage = "GCB2022")
#' }
read_luh2_terrestrial <- function(vintage = c("GCB2022", "v2h"), dir = NULL) {
  rlang::check_installed("ncdf4")
  vintage <- rlang::arg_match(vintage)
  dir <- .whep_layer_dir(dir, .luh2_vintage_var(vintage), "the LUH2 tree")
  out <- .read_luh2_static(file.path(dir, "staticData_quarterdeg.nc"))
  attr(out, "luh2_vintage") <- vintage
  out
}

#' Read the polycell support table from its registered pin
#'
#' @description
#' Resolves the versioned `polycell_support` input (DA-17), preferring a local
#' parquet named by `Sys.getenv("WHEP_POLYCELL_SUPPORT_PATH")` so a development
#' build can be used before it is published.
#'
#' @section Refusing a zero-filled support:
#' `water` and `ice` are optional arguments of [build_polycell_support()] and
#' zero-fill when absent, so a support can be published with every lake, river
#' and glacier inside a polity booked as land. Nothing in the table's own
#' arithmetic can see that: the identity
#' `polity_area_ha == land_area_ha + inland_water_ha + ice_area_ha` holds to
#' `max |residual| = 0 ha` either way, because zero satisfies it. It has
#' happened twice -- `20260818T105426Z-a0330` (whep#885) and
#' `20260827T190201Z-f82a2` (whep#1010) -- and on the second, 2015 land was
#' 534.9 Mha (+4.1%) too high across 94.3% of the `(cell, area_code)` groups
#' the gridded carbon path reads.
#'
#' So this reader checks, and **aborts** rather than warning. Both times the
#' defect reached a pin there was a warning to see: whep#885 added
#' `cli_warn()` to the producer's zero-fill branch, and
#' `verify_polycell_support.R` prints one when the layer's environment variable
#' is unset. A warning inside a build that runs for hours is not a gate. Every
#' consumer of this table divides a nutrient or carbon mass by land area, so a
#' 4% error in the denominator is not a caveat to carry forward.
#'
#' What is checked is whether the layers were **supplied**, never whether the
#' totals reconcile. A table built since whep#1010 carries `layers_supplied`,
#' and the check is an equality on that label. On one published before it, the
#' fallback is that neither `inland_water_ha` nor `ice_area_ha` is identically
#' zero -- scale-free, so it holds on a single-country development build as
#' well as on the global pin, and a global zero is not a plausible measurement
#' of either quantity.
#'
#' A support table may carry a second, **non-partitioning** layer: the
#' aggregate polities of [build_polycell_support()]`(aggregates =
#' "overlap_layer")`, whose polygons cover their members' and therefore claim
#' ground twice. This returns the partition alone unless asked otherwise, so a
#' consumer that never heard of the layer cannot pick a row of it up by
#' accident.
#'
#' @param path Optional path to a local parquet, overriding the environment
#'   variable and the pin.
#' @param version Pin version, passed to [whep_read_file()]. `NULL` takes the
#'   version frozen in [whep_inputs].
#' @param require_layers Whether to refuse a support built without its inland
#'   water and ice layers. `TRUE` (default) aborts with class
#'   `whep_polycell_absent_layers`; see *Refusing a zero-filled support*.
#'   `FALSE` returns the table anyway, for a caller that needs the territory
#'   and not the land/water/ice split and says so.
#' @param role Which layer to return. `"partition"` (default) is the rows that
#'   partition each cell -- every row of a table built with the default
#'   `aggregates = "exclude"`, and every row of any table published before
#'   whep#803. `"overlap"` is the aggregate layer alone, for a consumer that
#'   needs the territory of a reporting bucket whose only polity is an
#'   aggregate; it aborts rather than returning nothing when the table carries
#'   no such layer. `"all"` returns both and is only correct where the two are
#'   kept apart afterwards -- summing across them double-counts every member an
#'   aggregate covers.
#'
#' @return A `tibble` in the [build_polycell_support()] grain.
#' @export
#'
#' @examples
#' # Requires WHEP_POLYCELL_SUPPORT_PATH or a published pin; not run without it.
#' if (nzchar(Sys.getenv("WHEP_POLYCELL_SUPPORT_PATH"))) {
#'   read_polycell_support()
#' }
read_polycell_support <- function(
  path = NULL,
  version = NULL,
  require_layers = TRUE,
  role = c("partition", "overlap", "all")
) {
  role <- rlang::arg_match(role)
  path <- .resolve_whep_path(
    path,
    "WHEP_POLYCELL_SUPPORT_PATH",
    required = FALSE
  )
  if (!is.null(path)) {
    if (!file.exists(path)) {
      cli::cli_abort("Polycell support table not found at {.file {path}}.")
    }
    support <- tibble::as_tibble(nanoparquet::read_parquet(path))
    .check_polycell_layers(support, require_layers, path)
    return(.polycell_support_role(support, role))
  }
  support <- tryCatch(
    whep_read_file("polycell_support", version = version),
    error = function(e) {
      cli::cli_abort(
        c(
          "The {.val polycell_support} pin has no published version yet.",
          i = "Point {.envvar WHEP_POLYCELL_SUPPORT_PATH} at a local parquet
               written by {.fn build_polycell_support}, or publish the pin with
               {.file inst/scripts/prepare_upload.R} and freeze its version in
               {.file inst/extdata/whep_inputs.csv}."
        ),
        parent = e
      )
    }
  )
  .warn_polycell_vintage(support)
  .check_polycell_layers(support, require_layers, .polycell_pin_source(version))
  .polycell_support_role(support, role)
}

# The subnational support a granted depth reads beside the world pin (see
# `.level_default_support()`). It is its own pin because the world pin must
# stay a partition of NATIONAL polities for every level-0 consumer. It carries
# only province rows, built by `build_polycell_support()` with their
# neighbouring countries present so a border cell's water is shared the same
# way the world pin shares it, and it is held to the same supplied-layers
# gate. `WHEP_POLYCELL_SUBNATIONAL_PATH` points at a local build instead.
.read_subnational_support <- function(path = NULL) {
  path <- .resolve_whep_path(
    path,
    "WHEP_POLYCELL_SUBNATIONAL_PATH",
    required = FALSE
  )
  if (!is.null(path)) {
    if (!file.exists(path)) {
      cli::cli_abort("Subnational support table not found at {.file {path}}.")
    }
    support <- tibble::as_tibble(nanoparquet::read_parquet(path))
    .check_polycell_layers(support, TRUE, path)
    return(support)
  }
  support <- tryCatch(
    whep_read_file("polycell_support_subnational"),
    error = function(e) {
      cli::cli_abort(
        c(
          "The {.val polycell_support_subnational} pin could not be read.",
          i = "A granted depth needs the province rows. Point
               {.envvar WHEP_POLYCELL_SUBNATIONAL_PATH} at a local parquet
               written by {.fn build_polycell_support}, or pass
               {.arg support} to {.fn read_level_country_grid}."
        ),
        parent = e,
        class = "whep_level_subnational_missing"
      )
    }
  )
  .check_polycell_layers(support, TRUE, "the polycell_support_subnational pin")
  tibble::as_tibble(support)
}

# The guard whep#885 asked for and whep#1010 had to ask for again. It ABORTS,
# and it asserts the layers were SUPPLIED rather than that the totals
# reconcile -- the two properties that distinguish it from everything that
# already failed to catch this.
#
# Why not reconciliation: `polity_area_ha == land_area_ha + inland_water_ha +
# ice_area_ha` holds to max |residual| = 0.000000 ha on BOTH the sound pin
# `20260825T102349Z-1a0eb` and the zero-filled `20260827T190201Z-f82a2`,
# because zero satisfies it. Any further cross-column check would pass just as
# happily. Reconciliation cannot see a missing input, by construction.
#
# Why not a warning: there were two already. whep#885 put `cli_warn()` on the
# producer's zero-fill branch (`.pcs_warn_layer_absent()`), and
# `verify_polycell_support.R` alerts when a layer's environment variable is
# unset. The pin published two days later had neither layer. A warning in a
# build that runs for hours does not gate anything.
#
# Why not a magnitude floor here: this reader also serves
# `WHEP_POLYCELL_SUPPORT_PATH`, which is how a development or single-country
# build is used before it is published, and a global floor of 1,000 Mha of
# water would refuse every one of those. What actually distinguishes the defect
# is that the columns are IDENTICALLY zero, and that is scale-free. The
# whole-table floors belong to the publication gate, where the run really is
# global, and `verify_polycell_support.R` carries them.
.check_polycell_layers <- function(support, require_layers, origin) {
  if (!isTRUE(require_layers)) {
    return(invisible(support))
  }
  absent <- .polycell_missing_layers(support)
  if (length(absent) == 0L) {
    return(invisible(support))
  }
  cli::cli_abort(
    c(
      "This polycell support was built without the {.field {absent}}
       layer{?s}.",
      x = "Every lake, river and glacier inside a polity is booked as
           {.field land_area_ha}, so the land this table reports is too high
           and every density divided by it is too low -- on the pin whep#1010
           found, by 534.9 Mha (+4.1%) at 2015.",
      i = "Source: {.val {origin}}.",
      i = "Regenerate with {.code build_polycell_support(water =
           read_glwd_water(), ice = read_glaciated_areas())}, publish it, and
           freeze the version in {.file inst/extdata/whep_inputs.csv}; or pass
           {.code require_layers = FALSE} if this caller needs the territory
           and not the land/water/ice split."
    ),
    class = "whep_polycell_absent_layers"
  )
}

# The stamp when the table carries one, the columns when it does not.
#
# `layers_supplied` is a LABEL and cannot be satisfied by arithmetic, so it is
# preferred wherever it exists. A table published before whep#1010 has no such
# column, and the fallback for those is the one property a zero-fill has and a
# real layer does not: the column is zero in EVERY row. A support with no
# `inland_water_ha` column at all is not a support this check can speak about
# and is left to the consumers that name the column.
.polycell_missing_layers <- function(support) {
  if (nrow(support) == 0L) {
    return(character(0))
  }
  stamp <- support[["layers_supplied"]]
  if (!is.null(stamp)) {
    u_stamp <- unique(stamp)
    u_stamp <- u_stamp[!is.na(u_stamp)]
    named <- unlist(stringr::str_split(u_stamp, ","))
    return(setdiff(c("inland water", "ice"), .polycell_layer_labels(named)))
  }
  c(
    if (.polycell_all_zero(support, "inland_water_ha")) "inland water",
    if (.polycell_all_zero(support, "ice_area_ha")) "ice"
  )
}

.polycell_layer_labels <- function(named) {
  c("water" = "inland water", "ice" = "ice")[
    intersect(named, c("water", "ice"))
  ]
}

# Zero rows is not a zero-filled layer: it is a filter that matched nothing,
# and the caller that wrote the filter is the one to answer for it.
.polycell_all_zero <- function(support, column) {
  values <- support[[column]]
  !is.null(values) && length(values) > 0L && !any(values > 0, na.rm = TRUE)
}

# What the abort names as the thing to replace. The pinned version is the
# actionable identifier -- it is what `whep_inputs.csv` holds and what a bug
# report has to quote -- so it is resolved rather than described.
.polycell_pin_source <- function(version) {
  frozen <- tryCatch(
    whep::whep_inputs$version[whep::whep_inputs$alias == "polycell_support"],
    error = function(e) character()
  )
  named <- c(version, frozen)
  if (length(named) == 0L) "the polycell_support pin" else named[[1]]
}

# The pin is a BUILD ARTEFACT of `whep::polities`, and merge order cannot keep
# the two in step: a PR that re-syncs the vocabulary and a PR that regenerates
# the pin are both correct in isolation and land against different snapshots.
# That has now happened three times (whep#890, whep#905, whep#908), and each
# time it was found by a consumer tripping over a missing territory rather than
# by anything checking.
#
# So the reader says so. It compares the pin's polity set against what
# `build_polycell_support()` would emit from today's vocabulary, and names the
# territories that would be absent. It warns rather than aborts because a stale
# pin is usable -- the gap is small and peripheral by construction, since a
# newly minted polity is usually a small territory -- and because aborting would
# make every downstream reader fail on a data refresh nobody has run yet.
.warn_polycell_vintage <- function(support) {
  if (!rlang::has_name(support, "polity_code")) {
    return(invisible(support))
  }
  has_overlap <- rlang::has_name(support, "support_role") &&
    any(support$support_role == "overlap", na.rm = TRUE)
  aggregates <- if (has_overlap) "overlap_layer" else "exclude"
  # `.pcs_prepare_polities()` never drops rows on geometry validity; its
  # returned `polity_code` depends solely on `whep::polities` attributes.
  # Compute them directly without running spherical S2 validation on all world
  # polygons on every read, while still dispatching to `.pcs_prepare_polities`
  # when a test mocks that binding.
  prepared_codes <- if (
    identical(
      environment(.pcs_prepare_polities),
      environment(.warn_polycell_vintage)
    )
  ) {
    tryCatch(
      .polycell_vintage_codes(aggregates),
      error = function(e) NULL
    )
  } else {
    prepared <- tryCatch(
      .pcs_prepare_polities(
        whep::polities,
        aggregates = aggregates,
        exclude_subnational = TRUE
      ),
      error = function(e) NULL
    )
    if (is.null(prepared)) NULL else prepared$polity_code
  }
  if (is.null(prepared_codes)) {
    return(invisible(support))
  }
  # Only polities that COULD have cells. Fourteen live polities carry no polygon
  # at all (`polygon_status == "unassigned"`, e.g. CAN-1800-1866, PRY-1811-1870),
  # so the producer cannot emit cells for them and never will until upstream
  # draws one. Comparing against the whole prepared set would warn about those
  # fourteen on every read, forever -- a guard that cries wolf is worse than no
  # guard, because the real staleness then arrives inside a warning people have
  # learned to skip. Measured: regenerating against an up-to-date vocabulary
  # recovers 2 polities and leaves exactly these 14.
  can_have_cells <- prepared_codes[
    !(prepared_codes %in% .polities_without_polygon())
  ]
  missing <- setdiff(unique(can_have_cells), unique(support$polity_code))
  if (length(missing) == 0L) {
    return(invisible(support))
  }
  cli::cli_warn(c(
    "!" = "The {.val polycell_support} pin is behind {.code whep::polities}:
           {length(missing)} polit{?y/ies} in the vocabulary {?has/have} no
           cells in the pin.",
    "*" = "{.val {sort(missing)}}",
    "i" = "Regenerate with {.fn build_polycell_support} and re-upload; see
           {.file data-raw/} and {.file inst/scripts/prepare_upload.R}."
  ))
  invisible(support)
}

# Attribute-only mirror of `.pcs_prepare_polities(whep::polities, aggregates,
# exclude_subnational = TRUE)$polity_code`, avoiding ~10-25 s of spherical S2
# geometry validation on every pin read.
.polycell_vintage_codes <- function(aggregates) {
  attrs <- sf::st_drop_geometry(whep::polities)
  polity_type <- .pcs_col(attrs, "polity_type", NA_character_)
  is_aggregate <- polity_type %in% "aggregate"
  is_subnational <- polity_type %in% "subnational"
  is_crosswalk_sub <- identical(aggregates, "overlap_layer") &
    is_subnational &
    (as.character(attrs$polity_code) %in% .pcs_crosswalk_overlap_codes())
  live <- .polity_is_live(.pcs_col(attrs, "wiki_status", NA_character_)) &
    (identical(aggregates, "overlap_layer") | !is_aggregate) &
    (!is_subnational | is_crosswalk_sub)
  as.character(attrs$polity_code[live])
}

# The default is the PARTITION, and that is the whole consumer-side contract of
# whep#803. The producer may now emit aggregate polities, whose polygons cover
# their members', and every consumer that reads this table sums hectares over
# it. Defaulting to everything would turn admitting an aggregate
# into a silent double count of every member it covers, in a caller that never
# asked for one.
#
# A table with no `support_role` column is not a failure: it is every polycell
# published before whep#803, and every row of it partitions. It answers
# `"partition"` and `"all"` identically and truthfully. What it cannot answer is
# `"overlap"`, and that ABORTS rather than returning zero rows -- a consumer
# asking for a bucket's territory and silently receiving none would report the
# bucket as having no land, which is the very failure whep#803 exists to fix.
.polycell_support_role <- function(support, role) {
  if (identical(role, "all")) {
    return(support)
  }
  roles <- support[["support_role"]]
  if (is.null(roles)) {
    if (identical(role, "partition")) {
      return(support)
    }
    cli::cli_abort(
      c(
        "This polycell support carries no {.val overlap} layer.",
        i = "Rebuild it with {.code build_polycell_support(aggregates =
           \"overlap_layer\")}, which clips the aggregate polities too, or read
           it with {.code role = \"partition\"}."
      ),
      class = "whep_polycell_no_overlap_layer"
    )
  }
  is_ov <- !is.na(roles) & roles == "overlap"
  if (identical(role, "partition")) {
    if (!any(is_ov)) {
      return(support)
    }
    return(support[!is_ov, , drop = FALSE])
  }
  if (!any(is_ov)) {
    cli::cli_abort(
      c(
        "This polycell support carries no {.val overlap} layer.",
        i = "Rebuild it with {.code build_polycell_support(aggregates =
           \"overlap_layer\")}, which clips the aggregate polities too, or read
           it with {.code role = \"partition\"}."
      ),
      class = "whep_polycell_no_overlap_layer"
    )
  }
  support[is_ov, , drop = FALSE]
}

# -- Path resolution ----------------------------------------------------------

.whep_layer_dir <- function(dir, env_var, what) {
  dir <- .resolve_whep_path(dir, env_var, required = FALSE)
  if (is.null(dir)) {
    cli::cli_abort(c(
      "Set {.envvar {env_var}} to the directory holding {what}.",
      i = "Pass {.arg dir} to override it for one call."
    ))
  }
  if (!dir.exists(dir)) {
    cli::cli_abort("{.envvar {env_var}} points at a missing directory: {dir}.")
  }
  dir
}

.luh2_vintage_var <- function(vintage) {
  if (identical(vintage, "v2h")) "WHEP_LUH2_V2H_DIR" else "WHEP_LUH2_DIR"
}

# -- s2 validity --------------------------------------------------------------

# Repair polygons that the spherical engine rejects. GEOS-level make_valid
# splits the self-intersections into pieces s2 usually accepts; whatever is
# still invalid is kept but excluded from the s2 geometry so one bad loop
# cannot abort the whole producer, and its geodesic area is measured with
# `terra::expanse()` instead. This is not hypothetical on either layer: four of
# the 1,886 `ne_10m_glaciated_areas` features and seven shipped polity polygons
# are s2-invalid and `sf::st_area()` aborts on all of them. The planar repair
# recovers three of the four ice features and four of the seven polities,
# leaving one ice feature and three polities unusable.
.repair_s2_polygons <- function(x) {
  fixed <- .s2_repair(sf::st_geometry(x))
  sf::st_geometry(x) <- fixed$geom
  x$s2_repaired <- fixed$status == "repaired"
  ok <- fixed$status != "invalid"
  attr(x, "unrepaired") <- .unrepaired_areas(x, ok)
  x[ok, ]
}

# Classify each geometry as `ok`, `repaired` or `invalid`, repairing in place.
.s2_repair <- function(geom) {
  status <- rep("ok", length(geom))
  ok <- .s2_valid(geom)
  if (any(!ok)) {
    geom[!ok] <- .make_valid_planar(geom[!ok])
    status[!ok] <- dplyr::if_else(.s2_valid(geom[!ok]), "repaired", "invalid")
  }
  list(geom = geom, status = status)
}

# `sf::st_is_valid()` under s2 returns FALSE where `sf::st_area()` aborts, and
# it does so an order of magnitude faster than probing each feature.
.s2_valid <- function(geom) {
  ok <- sf::st_is_valid(geom)
  !is.na(ok) & ok
}

.make_valid_planar <- function(geom) {
  old <- sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  suppressMessages(sf::sf_use_s2(FALSE))
  sf::st_make_valid(geom)
}

.unrepaired_areas <- function(x, ok) {
  if (all(ok)) {
    return(tibble::tibble(feature = integer(), area_ha = double()))
  }
  bad <- which(!ok)
  cli::cli_warn(c(
    "{length(bad)} ice feature{?s} stayed invalid under the spherical engine.",
    i = "Their area is measured with {.fn terra::expanse} and reported in the
         {.val unrepaired} attribute, not silently dropped."
  ))
  tibble::tibble(
    feature = bad,
    area_ha = terra::expanse(terra::vect(x[bad, ]), unit = "m") / 1e4
  )
}

# -- LUH2 static --------------------------------------------------------------

.read_luh2_static <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort("LUH2 static file not found at {.file {path}}.")
  }
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  # `ncvar_get()` returns 1-D arrays, and a tibble column that is a 1-D array
  # is not a plain vector: it silently breaks `dplyr::case_when()` downstream
  # in anything built from this table. Coerce once, here.
  lat_v <- as.numeric(ncdf4::ncvar_get(nc, "lat"))
  lon_v <- as.numeric(ncdf4::ncvar_get(nc, "lon"))
  icwtr_v <- as.vector(ncdf4::ncvar_get(nc, "icwtr"))
  carea_v <- as.vector(ncdf4::ncvar_get(nc, "carea"))
  keep <- which(!is.na(icwtr_v) & !is.na(carea_v))
  if (length(keep) == 0L) {
    return(tibble::tibble(
      lon = double(0L),
      lat = double(0L),
      terrestrial_ha = double(0L)
    ))
  }
  n_lon <- length(lon_v)
  # `tidyr::expand_grid(lat, lon)` varies `lon` fastest, matching column-major
  # storage of (lon, lat) NetCDF slices.
  lon_idx <- ((keep - 1L) %% n_lon) + 1L
  lat_idx <- ((keep - 1L) %/% n_lon) + 1L
  native <- tibble::new_tibble(
    list(
      lat = lat_v[lat_idx],
      lon = lon_v[lon_idx],
      icwtr = icwtr_v[keep],
      carea_ha = carea_v[keep] * 100
    ),
    nrow = length(keep)
  )
  .luh2_static_to_half_degree(native)
}

# The native grid is 0.25 degrees; the polycell grid is 0.5, so four native
# cells are summed. Cells whose `icwtr` is NA are ocean in LUH2's own mask and
# contribute nothing.
.luh2_static_to_half_degree <- function(native) {
  icwtr <- native$icwtr
  carea_ha <- native$carea_ha
  keep <- which(!is.na(icwtr) & !is.na(carea_ha))
  if (length(keep) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        lon = double(0L),
        lat = double(0L),
        terrestrial_ha = double(0L)
      ),
      native
    ))
  }
  dt <- data.table::data.table(
    lon = .half_degree_centre(native$lon[keep]),
    lat = .half_degree_centre(native$lat[keep]),
    terrestrial_ha = (1 - icwtr[keep]) * carea_ha[keep]
  )
  out <- dt[,
    lapply(.SD, sum),
    by = c("lon", "lat"),
    .SDcols = "terrestrial_ha"
  ]
  data.table::setorderv(out, c("lon", "lat"), na.last = TRUE)
  whep_carry_access(.pcl_dt_to_tibble(out), native)
}

.pcl_dt_to_tibble <- function(dt) {
  lst <- as.list(dt)
  attr(lst, ".internal.selfref") <- NULL
  tibble::new_tibble(lst, nrow = nrow(dt))
}

# Snap a coordinate onto WHEP's canonical half-degree centre, `k * 0.5 + 0.25`,
# which is how `.pcs_cells_sf()` forms it. Used both to aggregate LUH2's
# 0.25-degree centres and to remove float drift from `terra::xyFromCell()`
# (e.g. -130.24999999999994 vs -130.25, which broke exact `c("lon", "lat")`
# joins against polycells). Dividing directly by 0.5 avoids the mantissa loss
# near zero that an `(x + 180)` shift introduces.
.half_degree_centre <- function(x) {
  floor(x / 0.5) * 0.5 + 0.25
}


# Live polities with no polygon, read from the vocabulary rather than listed, so
# it shrinks by itself as upstream draws them (whep-polities#155, #3).
.polities_without_polygon <- function() {
  pol <- sf::st_drop_geometry(whep::polities)
  keep <- is.na(pol$has_geometry) |
    !pol$has_geometry |
    (!is.na(pol$polygon_status) & pol$polygon_status == "unassigned")
  unique(pol$polity_code[keep])
}
