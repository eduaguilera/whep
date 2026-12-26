# Gridded soil pH from HWSD (Harmonized World Soil Database), promoted from
# the tested prepare_soil_inputs() pipeline in
# inst/scripts/prepare_spatialize_all.R: the attribute reader, dominant-soil
# selector, raster aggregator and gap-filler helpers.
#
# CONFIRMED HWSD FACTS (source pipeline inspected; do not re-guess):
# - hwsd_data.csv (attribute table) holds one row per HWSD soil map unit
#   (mu_global) x texture-class share, with columns mu_global, t_usda_tex
#   (HWSD2 USDA texture code, 1-13), share (percent of the map unit covered
#   by that texture class) and t_ph_h2o (topsoil pH in water for that
#   texture class; may be NA).
# - hwsd.bil is the accompanying raster (ESRI .bil), whose cell values are
#   mu_global map-unit IDs. Soil pH is not read from the raster directly:
#   the raster is reclassified (mu_global -> pH of that unit's DOMINANT
#   texture class) and then spatially aggregated with terra.
# - Dominant texture per map unit = texture class with the largest summed
#   `share`; that class's own pH is used (not an area-weighted pH across
#   all classes). A map unit whose dominant class has no pH carries none: it
#   drops out of its block's mean, and a cell left with no pH at all is
#   gap-filled from its neighbours (whep#1034).
# - Soil pH is a static property of the HWSD map (no time dimension): this
#   reader returns no `year` column, the same convention used for other
#   static coefficient tables (e.g. `whep::soil_cn_ratios`).
# - Local dev data dir is read from Sys.getenv("WHEP_HWSD_DIR"); never
#   hardcode an absolute path in committed code.
#
# EXEMPT from the `polity_validity` year-check (whep#675). These readers take
# `data$cell_polity` as a spatial EXTENT and gap-fill target only: they never
# join a territory onto a year, and their output carries neither `year` nor
# `area_code`. There is therefore no (area_code, year) pair that could name a
# polity which did not exist -- a soil property is about the place, not the
# state, which is #671's option 3. The same holds for `.cb_hwsd_clay()` in
# R/spatial_support.R, which reuses `.aggregate_hwsd()` the same way.

#' Read gridded soil pH onto WHEP's grid.
#'
#' @description
#' Reads the HWSD (Harmonized World Soil Database) soil map unit attribute
#' table and raster, derives each map unit's pH from its dominant USDA
#' texture class, and aggregates the result to WHEP's 0.5-degree grid by
#' averaging the native HWSD cells inside each 0.5-degree block. Soil pH is
#' a static HWSD property: the result has no `year` column. When
#' `data$cell_polity` is supplied, the native HWSD raster is first cropped to
#' that grid's extent before reclassification (so a regional caller never
#' materialises or reclassifies the full-resolution global raster), and cells
#' present in that target grid but missing from the aggregated HWSD grid are
#' gap-filled from the nearest available neighbour; otherwise cropping and
#' gap-filling are both skipped and the returned grid covers every cell where
#' HWSD itself has data.
#'
#' @param hwsd_dir Path to the directory holding `hwsd_data.csv` and
#'   `hwsd.bil`. Defaults to `Sys.getenv("WHEP_HWSD_DIR")`.
#' @section Caching:
#' Aggregating the HWSD raster to the 0.5-degree grid takes about an hour per
#' pass, and its result depends only on the archive and the target grid, so it
#' is cached under `rappdirs::user_cache_dir("whep")`. The cache key covers the
#' archive's raster and header (size and modification time), the resolution,
#' the requested columns, the target grid's cells and the derived map-unit
#' values, plus an algorithm version that is bumped whenever a change would
#' move the numbers. Set `WHEP_HWSD_CACHE_DIR` to relocate it; the test suite
#' points it at a temporary directory so a fixture-derived grid can never reach
#' a real cache.
#' @param data Optional named list of pre-loaded inputs: `cell_polity`
#'   (`lon`, `lat`, at minimum), used both to crop the HWSD raster to the
#'   region of interest before reclassification and as the target grid for
#'   gap-filling. When absent, cropping and gap-filling are both skipped
#'   (documented fallback above).
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `soil_ph`.
#' @export
#' @examples
#' read_soil_ph(example = TRUE)
read_soil_ph <- function(hwsd_dir = NULL, data = list(), example = FALSE) {
  if (isTRUE(example)) {
    return(.example_soil_ph())
  }
  rlang::check_installed("terra")
  dir <- .resolve_hwsd_dir(hwsd_dir)
  mu_soils <- .read_hwsd_attributes_local(dir, required = .hwsd_ph_columns()) |>
    .derive_dominant_soil()
  soil_grid <- .aggregate_hwsd(
    dir,
    mu_soils,
    target_res = 0.5,
    target_grid = data$cell_polity,
    value_col = "t_ph_h2o",
    out_col = "soil_ph"
  )
  if (is.null(data$cell_polity)) {
    return(soil_grid)
  }
  .gapfill_soil(soil_grid, data$cell_polity)
}

#' Read gridded soil hydraulic properties from HWSD onto WHEP's grid.
#'
#' @description
#' Reads the HWSD (Harmonized World Soil Database) soil map unit attribute
#' table and raster, resolves each map unit's dominant USDA texture class,
#' looks up that class's volumetric field capacity, wilting point and porosity
#' from [soil_hydraulic_by_texture] (via the [hwsd_texture_usda] code
#' crosswalk), and aggregates each property to WHEP's 0.5-degree grid by
#' averaging the native HWSD cells inside each 0.5-degree block. These are the
#' per-cell soil hydraulic drivers the ICBM soil-carbon moisture modifier
#' consumes. Soil texture is a static HWSD property: the result has no `year`
#' column. Cropping to `data$cell_polity` follows the same regional-crop path
#' as [read_soil_ph()]; missing cells are gap-filled from the nearest
#' available neighbour when a target grid is supplied.
#'
#' @param hwsd_dir Path to the directory holding `hwsd_data.csv` and
#'   `hwsd.bil`. Defaults to `Sys.getenv("WHEP_HWSD_DIR")`. Supplying it
#'   derives the grid locally rather than reading the pin.
#' @param source Where the grid comes from. `"auto"` (default) reads the
#'   published pin unless `hwsd_dir` is given; `"pin"` always reads it;
#'   `"local"` always derives it from an HWSD archive. The pin is preferred so
#'   that every user shares one vintage: HWSD exists in two incompatible
#'   versions (v1.2 topsoil 0-30 cm, HWSD2 D1 0-20 cm) and the carbon balance
#'   reports 0-30 cm.
#' @param version Pin version, passed to [whep_read_file()]. `NULL` takes the
#'   version frozen in [`whep_inputs`].
#' @section Caching:
#' Aggregating the HWSD raster to the 0.5-degree grid takes about an hour per
#' pass, and its result depends only on the archive and the target grid, so it
#' is cached under `rappdirs::user_cache_dir("whep")`. The cache key covers the
#' archive's raster and header (size and modification time), the resolution,
#' the requested columns, the target grid's cells and the derived map-unit
#' values, plus an algorithm version that is bumped whenever a change would
#' move the numbers. Set `WHEP_HWSD_CACHE_DIR` to relocate it; the test suite
#' points it at a temporary directory so a fixture-derived grid can never reach
#' a real cache.
#' @param data Optional named list of pre-loaded inputs: `cell_polity`
#'   (`lon`, `lat`, at minimum), used both to crop the HWSD raster and as the
#'   gap-filling target grid.
#' @param example If `TRUE`, return a small fixture instead of reading data.
#'   Defaults to `FALSE`.
#' @return A tibble with `lon`, `lat`, `t_field` (volumetric field capacity),
#'   `t_wilt` (volumetric wilting point) and `porosity`, each a fraction.
#' @export
#' @examples
#' read_soil_hydraulic(example = TRUE)
read_soil_hydraulic <- function(
  hwsd_dir = NULL,
  data = list(),
  source = c("auto", "pin", "local"),
  version = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_soil_hydraulic())
  }
  counts <- .resolve_hwsd_grid(
    alias = .hwsd_texture_pin(),
    cols = paste0("n_", .hwsd_texture_classes()),
    derive = .derive_hwsd_texture_counts,
    hwsd_dir = hwsd_dir,
    data_grid = data$texture_counts,
    source = source,
    version = version,
    target_grid = data$cell_polity
  )
  # The three hydraulic columns are computed HERE, from whichever
  # `soil_hydraulic_by_texture` the installed package carries, so a revision of
  # that table reaches pinned and local users alike.
  grid <- .hydraulic_from_class_counts(counts)
  if (is.null(data$cell_polity)) {
    return(grid)
  }
  .gapfill_soil_hydraulic(grid, data$cell_polity)
}

# Aggregate the per-class pixel counts from a local HWSD archive. Kept apart
# from the reader so the pin branch and the local branch join at exactly one
# point, `.resolve_hwsd_grid()`.
.derive_hwsd_texture_counts <- function(dir, target_grid) {
  rlang::check_installed("terra")
  mu_class <- .read_hwsd_attributes_local(
    dir,
    required = .hwsd_texture_columns()
  ) |>
    .derive_dominant_texture() |>
    dplyr::inner_join(whep::hwsd_texture_usda, by = "t_usda_tex") |>
    dplyr::select("mu_global", "usda_texture_class") |>
    dplyr::distinct()
  .aggregate_hwsd_classes(dir, mu_class, target_grid = target_grid)
}

#' Read observed topsoil organic carbon from HWSD onto WHEP's grid.
#'
#' @description
#' Read the observed **0-30 cm** soil organic carbon stock per 0.5-degree
#' cell from the HWSD (Harmonized World Soil Database) map-unit attribute
#' table and raster. Each map unit's stock is the share-weighted mean over
#' its soil components of `t_oc * bulk_density * 30 * (1 - t_gravel / 100)`,
#' and the map units are then averaged over the native HWSD cells inside
#' each 0.5-degree block by the same aggregation [read_soil_ph()] uses.
#'
#' This exists to be a **benchmark**, not a model input: nothing in the
#' carbon pipeline consumes it. HWSD version 1.2's topsoil is 0-30 cm,
#' exactly the layer [build_carbon_balance()] reports (see its Soil depth
#' section), so it is the only observational anchor available at WHEP's own
#' modelled depth -- and it comes out of the archive the carbon balance
#' already reads for clay, so it needs no new download. Note that HWSD**2**,
#' which `inst/scripts/download/download_hwsd.R` fetches, layers its topsoil
#' as D1 = 0-20 cm instead; the two are not interchangeable (whep#851).
#'
#' @param bulk_density Which HWSD bulk density to use. `"measured"`
#'   (default) takes `t_bulk_density`, falling back to
#'   `t_ref_bulk_density` where it is absent; `"reference"` takes
#'   `t_ref_bulk_density` alone. The default is not cosmetic:
#'   `t_ref_bulk_density` is derived from texture and so knows nothing about
#'   organic matter, and over the 1,375 map units with `t_oc` above 6% it
#'   averages 1.33 against a measured 0.37, which would inflate a peat
#'   soil's carbon stock roughly 3.6-fold. Recorded in `method_soc_obs`.
#' @inheritParams read_soil_ph
#' @return A tibble with `lon`, `lat`, `soc_obs_mgc_ha` (0-30 cm soil organic
#'   carbon, Mg C per ha) and `method_soc_obs`.
#' @source FAO/IIASA/ISRIC/ISSCAS/JRC (2012). *Harmonized World Soil Database
#'   version 1.2*. FAO, Rome and IIASA, Laxenburg -- topsoil defined as
#'   0-30 cm. Stock equation and the bulk-density caveat: Hiederer, R. &
#'   Koechy, M. (2011). *Global Soil Organic Carbon Estimates and the
#'   Harmonized World Soil Database*. EUR 25225 EN, Publications Office of
#'   the European Union, 79 pp.
#' @export
#' @examples
#' read_hwsd_topsoil_soc(example = TRUE)
read_hwsd_topsoil_soc <- function(
  hwsd_dir = NULL,
  bulk_density = c("measured", "reference"),
  data = list(),
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_hwsd_topsoil_soc())
  }
  bulk_density <- rlang::arg_match(bulk_density)
  rlang::check_installed("terra")
  dir <- .resolve_hwsd_dir(hwsd_dir)
  mu_soc <- .read_hwsd_attributes_local(
    dir,
    required = .hwsd_soc_columns(bulk_density)
  ) |>
    .derive_map_unit_soc(bulk_density)
  .aggregate_hwsd(
    dir,
    mu_soc,
    target_res = 0.5,
    target_grid = data$cell_polity,
    value_col = "soc_obs_mgc_ha",
    out_col = "soc_obs_mgc_ha"
  ) |>
    dplyr::mutate(method_soc_obs = bulk_density)
}

#' Read the topsoil soil mass from HWSD onto WHEP's grid.
#'
#' @description
#' Read the mass of the HWSD (Harmonized World Soil Database) version 1.2
#' topsoil (0-30 cm) per 0.5-degree cell: per map unit the share-weighted
#' mean over its soil components of `bulk_density x topsoil_depth_cm x 100 x
#' (1 - t_gravel / 100)` Mg of fine earth per ha, then averaged over the
#' native HWSD cells inside each 0.5-degree block. It is the denominator that
#' turns a 0-30 cm soil organic carbon stock (Mg C per ha, as
#' [build_carbon_balance()] reports it) into a mass fraction of the soil, as
#' the soil organic matter share of the Meisinger leaching drivers needs. The
#' 0-30 cm carbon stock of the same components, [read_hwsd_topsoil_soc()]'s
#' `soc_obs_mgc_ha`, is aggregated in the same pass, so the observed HWSD
#' carbon fraction is `soc_obs_mgc_ha / soil_mass_mg_ha`.
#'
#' A component with a density but no organic carbon counts towards the mass
#' and not towards the carbon stock; a component without a density counts
#' towards neither. A cell is returned only where both values exist.
#'
#' @inheritParams read_hwsd_topsoil_soc
#' @inheritSection read_soil_drainage Caching
#' @return A tibble with `lon`, `lat`, `soil_mass_mg_ha` (0-30 cm fine-earth
#'   mass, Mg per ha), `soc_obs_mgc_ha` (0-30 cm organic carbon, Mg C per ha)
#'   and `method_soil_mass` (the bulk-density method).
#' @source FAO/IIASA/ISRIC/ISSCAS/JRC (2012). *Harmonized World Soil Database
#'   version 1.2*. FAO, Rome and IIASA, Laxenburg -- topsoil defined as
#'   0-30 cm; fields `T_BULK_DENSITY`, `T_REF_BULK_DENSITY`, `T_GRAVEL`.
#'   Stock equation: Hiederer, R. & Koechy, M. (2011). *Global Soil Organic
#'   Carbon Estimates and the Harmonized World Soil Database*. EUR 25225 EN,
#'   Publications Office of the European Union, 79 pp.
#' @export
#' @examples
#' read_hwsd_topsoil_mass(example = TRUE)
read_hwsd_topsoil_mass <- function(
  hwsd_dir = NULL,
  bulk_density = c("measured", "reference"),
  data = list(),
  example = FALSE
) {
  bulk_density <- rlang::arg_match(bulk_density)
  if (isTRUE(example)) {
    return(.example_hwsd_topsoil_mass())
  }
  rlang::check_installed("terra")
  dir <- .resolve_hwsd_dir(hwsd_dir)
  mu <- .read_hwsd_attributes_local(
    dir,
    required = .hwsd_soc_columns(bulk_density)
  ) |>
    .derive_map_unit_soil_mass(bulk_density)
  .aggregate_hwsd_multi(
    dir,
    mu,
    target_res = 0.5,
    target_grid = data$cell_polity,
    cols = c(
      soil_mass_mg_ha = "soil_mass_mg_ha",
      soc_obs_mgc_ha = "soc_obs_mgc_ha"
    )
  ) |>
    dplyr::mutate(method_soil_mass = bulk_density)
}

#' Read gridded soil drainage class from HWSD onto WHEP's grid.
#'
#' @description
#' Reads the drainage class of HWSD (Harmonized World Soil Database) version
#' 1.2 and returns, for each 0.5-degree cell, the class most of its native
#' HWSD pixels fall in, named as the drainage classes of
#' [image_gnm_leaching_factors] (Table 2 of Beusen et al. 2015), the soil
#' drainage factor of the IMAGE-GNM root-zone denitrification. HWSD drainage
#' is a reference condition on flat terrain (0-0.5% slope), not a measured
#' water table. Soil drainage is a static HWSD property: the result has no
#' `year` column.
#'
#' @details
#' Each HWSD map unit takes the drainage class with the largest summed
#' `share` over its soil components, and each 0.5-degree cell the class with
#' the most pixels. Ties go to the wetter class (the lower HWSD code), and a
#' tied cell is marked in `method_soil_drainage`. The published pin holds the
#' per-class pixel counts, not the class, as the pin of [read_soil_hydraulic()]
#' does.
#'
#' The HWSD v1.2 codes map as follows, each read from the database's own
#' `D_DRAINAGE` lookup (the documentation gives the basis of the classes, p.
#' 10, but not the codes): 1 Very Poor to very poorly drained, 2 Poor to
#' poorly drained, 3 Imperfectly to imperfectly drained, 4 Moderately Well to
#' moderately well drained, 5 Well to well drained, 6 Somewhat Excessive to
#' somewhat excessively drained and 7 Excessive to excessively drained. No
#' HWSD v1.2 soil unit carries code 7. A code outside 1-7 aborts, and so does
#' an extract that is not HWSD v1.2, whose coding differs.
#'
#' Cells whose HWSD units carry no drainage class (open water, ice and other
#' non-soil units) are absent from the result. They are not gap-filled,
#' because carrying a neighbour's class there would be a method choice.
#'
#' @inheritParams read_soil_hydraulic
#' @param data Optional named list of pre-loaded inputs: `cell_polity`
#'   (`lon`, `lat`, at minimum), used to crop the HWSD raster and a pinned
#'   grid to the region of interest, and `drainage_counts`, a per-class pixel
#'   count grid that replaces both routes.
#' @section Caching:
#' Aggregating the HWSD raster to the 0.5-degree grid takes about an hour per
#' pass, and its result depends only on the archive and the target grid, so it
#' is cached under `rappdirs::user_cache_dir("whep")`. The cache key covers the
#' archive's raster and header (size and modification time), the resolution,
#' the requested columns, the target grid's cells and the derived map-unit
#' values, plus an algorithm version that is bumped whenever a change would
#' move the numbers. Set `WHEP_HWSD_CACHE_DIR` to relocate it.
#' @return A tibble with `lon`, `lat`, `soil_drainage_class` (one of
#'   `"very_poorly_drained"`, `"poorly_drained"`, `"imperfectly_drained"`,
#'   `"moderately_well_drained"`, `"well_drained"`,
#'   `"somewhat_excessively_drained"`, `"excessively_drained"`) and
#'   `method_soil_drainage`.
#' @source FAO/IIASA/ISRIC/ISSCAS/JRC (2012). *Harmonized World Soil Database
#'   version 1.2*. FAO, Rome and IIASA, Laxenburg. Drainage classes: the
#'   field `DRAINAGE` and its lookup `D_DRAINAGE` in `HWSD.mdb`; documentation
#'   p. 10 (drainage classes after FAO 1995, flat terrain). Class names:
#'   Beusen, A. H. W. et al. (2015). Geosci. Model Dev. 8, 4045-4067, Table 2.
#' @export
#' @examples
#' read_soil_drainage(example = TRUE)
read_soil_drainage <- function(
  hwsd_dir = NULL,
  data = list(),
  source = c("auto", "pin", "local"),
  version = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_soil_drainage())
  }
  classes <- .hwsd_drainage_classes()
  .resolve_hwsd_grid(
    alias = .hwsd_drainage_pin(),
    cols = paste0("n_", classes),
    derive = .derive_drainage_counts,
    hwsd_dir = hwsd_dir,
    data_grid = data$drainage_counts,
    source = source,
    version = version,
    target_grid = data$cell_polity
  ) |>
    .modal_class_from_counts(
      classes,
      class_col = "soil_drainage_class",
      method_col = "method_soil_drainage",
      method = "hwsd_v1.2_drainage_code"
    )
}

#' Read gridded FAO soil texture class from HWSD onto WHEP's grid.
#'
#' @description
#' Derives the FAO soil texture class of HWSD (Harmonized World Soil
#' Database) version 1.2 from the topsoil clay and sand fractions and returns,
#' for each 0.5-degree cell, the class most of its native HWSD pixels fall in,
#' named as the texture classes of [image_gnm_leaching_factors] (Table 2 of
#' Beusen et al. 2015), the soil texture factor of the IMAGE-GNM root-zone
#' denitrification. Soil texture is a static HWSD property: the result has no
#' `year` column.
#'
#' @details
#' Each soil component takes the class of the HWSD documentation's definition
#' of the simplified FAO textural classes of the Soil Map of the World
#' (field `T_TEXTURE`, p. 10): coarse is less than 18% clay and more than 65%
#' sand, fine is more than 35% clay, and medium is the rest of the soils with
#' up to 35% clay. The limits are read as printed, so a component with
#' exactly 35% clay, or exactly 65% sand and under 18% clay, is medium; the
#' database's own `T_TEXTURE` also calls all 726 such components medium. A
#' component with no USDA texture class, which HWSD reports as zero clay,
#' silt and sand, has no mineral texture and is skipped. A component whose
#' soil unit is a Histosol is organic whatever its fractions are. The
#' documentation defines Histosols as "soils which are composed of organic
#' materials" (p. 30) and lists their units in the FAO-74 (`O`, `Oe`, `Od`,
#' `Ox`, p. 31) and FAO-90 (`HS`, `HSl`, `HSs`, `HSf`, `HSt`, `HSi`, p. 29)
#' legends. It gives no organic carbon limit for organic soils.
#'
#' The documentation defines three texture classes and no very fine class
#' (it simplifies the five classes of its SOTER source to three, p. 7), so
#' very fine soils fall in `"fine"` and the class `"very_fine"` of
#' [image_gnm_leaching_factors] is never returned. The stamp
#' `method_soil_texture_fao` says so on every row.
#'
#' A map unit takes the class with the largest summed `share` over its
#' components and a cell the class with the most pixels; ties go to the first
#' of coarse, medium, fine and organic, and a tied cell is marked in
#' `method_soil_texture_fao`. The published pin holds the per-class pixel
#' counts, not the class. Cells with no classified pixel are absent from the
#' result and are not gap-filled. An extract that is not HWSD v1.2, or that
#' holds a clay or sand fraction outside 0-100%, aborts.
#'
#' @inheritParams read_soil_hydraulic
#' @param data Optional named list of pre-loaded inputs: `cell_polity`
#'   (`lon`, `lat`, at minimum), used to crop the HWSD raster and a pinned
#'   grid to the region of interest, and `texture_fao_counts`, a per-class
#'   pixel count grid that replaces both routes.
#' @inheritSection read_soil_drainage Caching
#' @return A tibble with `lon`, `lat`, `soil_texture_fao` (one of `"coarse"`,
#'   `"medium"`, `"fine"`, `"organic"`) and `method_soil_texture_fao`
#'   (`hwsd_v1.2_fao3_clay_sand` or `hwsd_v1.2_histosol_unit`, followed by
#'   `;tied_dominant_class` where the cell is tied).
#' @source FAO/IIASA/ISRIC/ISSCAS/JRC (2012). *Harmonized World Soil Database
#'   version 1.2*. FAO, Rome and IIASA, Laxenburg. Texture classes:
#'   documentation p. 10 (`T_TEXTURE`); Histosols: pp. 29-31.
#' @export
#' @examples
#' read_soil_texture_fao(example = TRUE)
read_soil_texture_fao <- function(
  hwsd_dir = NULL,
  data = list(),
  source = c("auto", "pin", "local"),
  version = NULL,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_soil_texture_fao())
  }
  classes <- .hwsd_texture_fao_classes()
  .resolve_hwsd_grid(
    alias = .hwsd_texture_fao_pin(),
    cols = paste0("n_", classes),
    derive = .derive_texture_fao_counts,
    hwsd_dir = hwsd_dir,
    data_grid = data$texture_fao_counts,
    source = source,
    version = version,
    target_grid = data$cell_polity
  ) |>
    .modal_class_from_counts(
      classes,
      class_col = "soil_texture_fao",
      method_col = "method_soil_texture_fao",
      method = c(
        coarse = "hwsd_v1.2_fao3_clay_sand",
        medium = "hwsd_v1.2_fao3_clay_sand",
        fine = "hwsd_v1.2_fao3_clay_sand",
        organic = "hwsd_v1.2_histosol_unit"
      )
    )
}

# ---- Private helpers --------------------------------------------------

# The hwsd_data.csv columns each HWSD reader needs, named once so a caller's
# column contract and a test's skip guard cannot drift apart.
.hwsd_ph_columns <- function() {
  c("mu_global", "share", "t_usda_tex", "t_ph_h2o")
}

.hwsd_texture_columns <- function() {
  c("mu_global", "share", "t_usda_tex")
}

# Topsoil clay fraction (% weight), HWSD field T_CLAY: FAO/IIASA/ISRIC/ISSCAS/
# JRC (2012) "Harmonized World Soil Database version 1.2", attribute database
# field list ("T_CLAY: Topsoil Clay Fraction, % wt.").
.hwsd_clay_columns <- function() {
  c("mu_global", "share", "t_clay")
}

# Topsoil organic carbon (T_OC, % weight), bulk density and gravel content,
# the HWSD fields the 0-30 cm carbon benchmark needs. t_bulk_density is
# required only by the "measured" method, so a "reference" run is not
# refused over a column it never reads.
.hwsd_soc_columns <- function(bulk_density = "measured") {
  base <- c(
    "mu_global",
    "share",
    "t_oc",
    "t_ref_bulk_density",
    "t_gravel",
    "topsoil_depth_cm"
  )
  if (bulk_density == "measured") c(base, "t_bulk_density") else base
}

# Refuse out-of-range HWSD attribute values (such as HWSD2 negative sentinel
# codes -9..-1 left unrecoded in hwsd_data.csv) instead of letting them enter
# map-unit means or multiply into bogus positive stocks (whep#1922).
.check_hwsd_range <- function(
  attrs,
  col,
  min = -Inf,
  max = Inf,
  min_inclusive = TRUE,
  max_inclusive = TRUE
) {
  x <- attrs[[col]]
  low <- if (min_inclusive) x < min else x <= min
  high <- if (max_inclusive) x > max else x >= max
  bad <- dplyr::coalesce(low | high | is.infinite(x), FALSE)
  if (any(bad)) {
    bounds <- paste0(
      if (min_inclusive && is.finite(min)) "[" else "(",
      min,
      ", ",
      max,
      if (max_inclusive && is.finite(max)) "]" else ")"
    )
    cli::cli_abort(
      c(
        "{sum(bad)} HWSD component{?s} hold{?s/} {.field {col}} outside
         {bounds}.",
        i = "Negative values in HWSD2 (such as -9 to -1) are missing-data
             sentinel codes and must be recoded to NA before derivation."
      ),
      class = "whep_hwsd_value"
    )
  }
  attrs
}

.check_hwsd_soc_values <- function(attrs, bulk_density) {
  attrs <- attrs |>
    .check_hwsd_range("share", min = 0, max = 100, min_inclusive = FALSE) |>
    .check_hwsd_range("t_oc", min = 0, max = 100) |>
    .check_hwsd_range("t_ref_bulk_density", min = 0, min_inclusive = FALSE) |>
    .check_hwsd_range("t_gravel", min = 0, max = 100) |>
    .check_hwsd_range("topsoil_depth_cm", min = 0, min_inclusive = FALSE)
  if (bulk_density == "measured") {
    attrs <- .check_hwsd_range(
      attrs,
      "t_bulk_density",
      min = 0,
      min_inclusive = FALSE
    )
  }
  attrs
}

# Per-map-unit share-weighted mean of a single numeric column via GForce
# data.table, reproducing `dplyr::summarise(weighted.mean(val, share),
# .by = "mu_global")` in first-appearance `mu_global` order.
.hwsd_weighted_mu_mean <- function(mu_global, val, share, col_name) {
  if (length(mu_global) == 0L) {
    cols <- list(mu_global[0L], double())
    names(cols) <- c("mu_global", col_name)
    return(tibble::new_tibble(cols, nrow = 0L))
  }
  w <- as.numeric(share)
  dt <- data.table::setDT(list(
    mu_global = mu_global,
    .hwsd_num = as.numeric(val) * w,
    .hwsd_den = w
  ))
  agg <- dt[,
    list(.hwsd_num = sum(.hwsd_num), .hwsd_den = sum(.hwsd_den)),
    by = mu_global
  ]
  cols <- list(agg$mu_global, agg$.hwsd_num / agg$.hwsd_den)
  names(cols) <- c("mu_global", col_name)
  tibble::new_tibble(cols, nrow = nrow(agg))
}

# Per-map-unit share-weighted topsoil clay fraction (% weight), used by
# `.derive_hwsd_clay()` in R/spatial_support.R.
.derive_map_unit_clay <- function(attrs) {
  attrs <- attrs |>
    .check_hwsd_range("share", min = 0, max = 100, min_inclusive = FALSE) |>
    .check_hwsd_range("t_clay", min = 0, max = 100)
  keep <- which(!is.na(attrs$t_clay))
  out <- .hwsd_weighted_mu_mean(
    attrs$mu_global[keep],
    attrs$t_clay[keep],
    attrs$share[keep],
    "clay_pct"
  )
  whep_carry_access(out, attrs)
}

# Per-map-unit topsoil carbon stock (MgC/ha), share-weighted over the map
# unit's soil components. HWSD 1.2's topsoil is 0-30 cm, so the stock is
#   t_oc / 100 * bulk [kg/m3] * 0.3 [m] * (1 - gravel)   kg C / m2
# which, with bulk in g/cm3 and 1 kg/m2 = 10 Mg/ha, collapses to
#   t_oc * bulk * depth * (1 - gravel)                   Mg C / ha
#
# The depth is READ FROM THE FILE (`topsoil_depth_cm`), not assumed: HWSD
# v1.2's topsoil is 0-30 cm and HWSD2's D1 is 0-20 cm, and both producers
# write this same artifact. Hardcoding 30 would overstate an HWSD2 extract
# by half (whep#851).
# (Hiederer & Koechy 2011). A component with no carbon or no density reports
# nothing rather than zero, so it is dropped from its map unit's mean
# instead of dragging it down.
.derive_map_unit_soc <- function(attrs, bulk_density) {
  attrs <- .check_hwsd_soc_values(attrs, bulk_density)
  bulk <- if (bulk_density == "measured") {
    dplyr::coalesce(attrs$t_bulk_density, attrs$t_ref_bulk_density)
  } else {
    attrs$t_ref_bulk_density
  }
  keep <- which(!is.na(attrs$t_oc) & !is.na(bulk))
  gravel <- dplyr::coalesce(attrs$t_gravel[keep], 0) / 100
  soc_val <- attrs$t_oc[keep] *
    bulk[keep] *
    attrs$topsoil_depth_cm[keep] *
    (1 - gravel)
  out <- .hwsd_weighted_mu_mean(
    attrs$mu_global[keep],
    soc_val,
    attrs$share[keep],
    "soc_obs_mgc_ha"
  )
  whep_carry_access(out, attrs)
}

# Per-map-unit topsoil fine-earth mass (Mg/ha) and carbon stock (Mg C/ha),
# share-weighted over the map unit's soil components. With bulk in g/cm3
# (Mg per m3) and the stamped depth in cm, a hectare holds bulk times depth/100
# m times 10,000 m2 times the gravel-free share, that is bulk x depth x 100 Mg
# of fine earth. The density follows the same method switch as the carbon
# benchmark. A component without a density is not soil mass anyone measured,
# so it leaves the mean; one without carbon is still soil, so it stays in the
# mass and leaves only the carbon mean.
.derive_map_unit_soil_mass <- function(attrs, bulk_density) {
  attrs <- .check_hwsd_soc_values(attrs, bulk_density)
  bulk <- if (bulk_density == "measured") {
    dplyr::coalesce(attrs$t_bulk_density, attrs$t_ref_bulk_density)
  } else {
    attrs$t_ref_bulk_density
  }
  keep_m <- which(!is.na(bulk))
  gravel_m <- dplyr::coalesce(attrs$t_gravel[keep_m], 0) / 100
  mass_val <- bulk[keep_m] *
    attrs$topsoil_depth_cm[keep_m] *
    100 *
    (1 - gravel_m)
  mass <- .hwsd_weighted_mu_mean(
    attrs$mu_global[keep_m],
    mass_val,
    attrs$share[keep_m],
    "soil_mass_mg_ha"
  )
  keep_c <- which(!is.na(attrs$t_oc[keep_m]))
  soc_val <- attrs$t_oc[keep_m[keep_c]] *
    bulk[keep_m[keep_c]] *
    attrs$topsoil_depth_cm[keep_m[keep_c]] *
    (1 - gravel_m[keep_c])
  carbon <- .hwsd_weighted_mu_mean(
    attrs$mu_global[keep_m[keep_c]],
    soc_val,
    attrs$share[keep_m[keep_c]],
    "soc_obs_mgc_ha"
  )
  idx <- match(mass$mu_global, carbon$mu_global)
  out <- tibble::new_tibble(
    list(
      mu_global = mass$mu_global,
      soil_mass_mg_ha = mass$soil_mass_mg_ha,
      soc_obs_mgc_ha = carbon$soc_obs_mgc_ha[idx]
    ),
    nrow = nrow(mass)
  )
  whep_carry_access(out, attrs)
}

# Resolve the HWSD data directory from the argument, else the env var.
.resolve_hwsd_dir <- function(hwsd_dir) {
  .resolve_whep_path(
    hwsd_dir,
    "WHEP_HWSD_DIR",
    label = "HWSD soil directory",
    arg = "hwsd_dir"
  )
}

# Read the HWSD map-unit x texture-class attribute table, checking it carries
# the columns the caller is about to read. hwsd_data.csv is derived locally
# (inst/scripts/export_hwsd_attributes.R or download/download_hwsd.R), so a
# partial extract is an ordinary state: without this contract a missing column
# surfaced as a dplyr "Column `t_clay` not found in `.data`" error, which names
# a tidyselect internal instead of the stale extract (whep#596).
.read_hwsd_attributes_local <- function(hwsd_dir, required = character()) {
  csv_path <- file.path(hwsd_dir, "hwsd_data.csv")
  if (!file.exists(csv_path)) {
    cli::cli_abort("HWSD CSV not found at {.file {csv_path}}.")
  }
  absent <- .hwsd_missing_columns(hwsd_dir, required)
  if (length(absent) > 0) {
    cli::cli_abort(c(
      "The HWSD extract at {.file {csv_path}} lacks the column{?s}
       {.field {absent}}.",
      i = "Re-export it with
           {.path inst/scripts/export_hwsd_attributes.R}, which writes every
           column the HWSD readers need."
    ))
  }
  readr::read_csv(csv_path, show_col_types = FALSE)
}

# Which of `required` a local HWSD extract does not carry, or "hwsd_data.csv"
# when the extract itself is absent. Reads the header only, so a test's skip
# guard can call it cheaply and state the same precondition the reader
# enforces instead of drifting from it.
.hwsd_missing_columns <- function(hwsd_dir, required) {
  csv_path <- file.path(hwsd_dir, "hwsd_data.csv")
  if (!.has_path(hwsd_dir) || !file.exists(csv_path)) {
    return("hwsd_data.csv")
  }
  header <- readr::read_csv(csv_path, n_max = 0, show_col_types = FALSE)
  required[!rlang::has_name(header, required)]
}

# For each map unit, pick the dominant (largest summed share) USDA texture
# class code. Shared by the pH and soil-hydraulic derivations.
.derive_dominant_texture <- function(hwsd_attr) {
  hwsd_attr <- hwsd_attr |>
    .check_hwsd_range("share", min = 0, max = 100, min_inclusive = FALSE) |>
    .check_hwsd_range("t_usda_tex", min = 0, min_inclusive = FALSE)
  .derive_dominant_tex_checked(hwsd_attr)
}

.derive_dominant_tex_checked <- function(hwsd_attr) {
  keep <- which(!is.na(hwsd_attr$t_usda_tex))
  if (length(keep) == 0L) {
    return(whep_carry_access(
      tibble::new_tibble(
        list(
          mu_global = hwsd_attr$mu_global[0L],
          t_usda_tex = hwsd_attr$t_usda_tex[0L]
        ),
        nrow = 0L
      ),
      hwsd_attr
    ))
  }
  dt <- data.table::setDT(list(
    mu_global = hwsd_attr$mu_global[keep],
    t_usda_tex = hwsd_attr$t_usda_tex[keep],
    share = as.numeric(hwsd_attr$share[keep])
  ))
  sums <- dt[,
    list(tex_share = sum(share, na.rm = TRUE)),
    by = c("mu_global", "t_usda_tex")
  ]
  mu_order <- unique(sums$mu_global)
  data.table::setorderv(sums, "tex_share", -1L, na.last = TRUE)
  best <- sums[!duplicated(sums$mu_global)]
  ord <- match(mu_order, best$mu_global)
  out <- tibble::new_tibble(
    list(
      mu_global = best$mu_global[ord],
      t_usda_tex = best$t_usda_tex[ord]
    ),
    nrow = length(ord)
  )
  whep_carry_access(out, hwsd_attr)
}

# For each map unit, pick the pH of its dominant (largest-share) USDA
# texture class.
#
# A unit whose dominant class has no pH is LEFT OUT, not given a neutral 7.0.
# The 7.0 averaged into the unit's 0.5-degree block as though it had been
# measured, so a block of pH 5 soils with one unrecorded unit read higher than
# any of its soils, and nothing downstream could tell (whep#1034). Leaving it
# out reaches the classify step's `others = NA`, so the block mean is taken
# over the pixels that do carry a pH and a cell with none is gap-filled from
# its neighbours -- the same route `.derive_map_unit_hydraulic()` gives a unit
# its crosswalk cannot reach. On the HWSD2 extract read here every textured
# row carries a pH (0 of 57,116), so no published grid moves.
.derive_dominant_soil <- function(hwsd_attr) {
  hwsd_attr <- hwsd_attr |>
    .check_hwsd_range("share", min = 0, max = 100, min_inclusive = FALSE) |>
    .check_hwsd_range("t_usda_tex", min = 0, min_inclusive = FALSE) |>
    .check_hwsd_range("t_ph_h2o", min = 0, max = 14)
  keep <- which(!is.na(hwsd_attr$t_usda_tex))
  if (length(keep) == 0L) {
    return(whep_carry_access(
      tibble::new_tibble(
        list(
          mu_global = hwsd_attr$mu_global[0L],
          t_ph_h2o = hwsd_attr$t_ph_h2o[0L]
        ),
        nrow = 0L
      ),
      hwsd_attr
    ))
  }
  soils <- hwsd_attr[keep, , drop = FALSE]
  dom_tex <- .derive_dominant_tex_checked(soils)
  soils_dt <- data.table::setDT(list(
    mu_global = soils$mu_global,
    t_usda_tex = soils$t_usda_tex,
    share = as.numeric(soils$share),
    t_ph_h2o = soils$t_ph_h2o
  ))
  dom_dt <- data.table::setDT(list(
    mu_global = dom_tex$mu_global,
    t_usda_tex = dom_tex$t_usda_tex
  ))
  matched <- soils_dt[dom_dt, on = c("mu_global", "t_usda_tex"), nomatch = 0L]
  data.table::setorderv(matched, "share", -1L, na.last = TRUE)
  ph_best <- matched[!duplicated(matched$mu_global)]
  idx <- match(dom_tex$mu_global, ph_best$mu_global)
  ph_vals <- ph_best$t_ph_h2o[idx]
  ok <- which(!is.na(ph_vals))
  out <- tibble::new_tibble(
    list(
      mu_global = dom_tex$mu_global[ok],
      t_ph_h2o = ph_vals[ok]
    ),
    nrow = length(ok)
  )
  whep_carry_access(out, hwsd_attr)
}

# Per map unit, the volumetric field capacity, wilting point and porosity of
# its dominant USDA texture class, from soil_hydraulic_by_texture keyed via the
# hwsd_texture_usda code crosswalk. Map units whose dominant code is not in the
# crosswalk (e.g. HWSD rock/ice) drop out, so they aggregate to NA and are
# gap-filled downstream.
# Also retained as the oracle: the map-unit -> dominant class -> class-constant
# lookup that `.hydraulic_from_class_counts()` now performs after aggregation
# rather than before it. See the note on `.aggregate_hwsd_hydraulic()`.
.derive_map_unit_hydraulic <- function(hwsd_attr) {
  hwsd_attr |>
    .derive_dominant_texture() |>
    dplyr::inner_join(whep::hwsd_texture_usda, by = "t_usda_tex") |>
    dplyr::inner_join(
      whep::soil_hydraulic_by_texture,
      by = "usda_texture_class"
    ) |>
    dplyr::transmute(
      .data$mu_global,
      t_field = .data$field_capacity,
      t_wilt = .data$wilting_point,
      .data$porosity
    )
}

# ---- Drainage and FAO texture classes ---------------------------------------

# The columns the two class readers need. `source` is required because both
# classifications are specific to HWSD v1.2: HWSD2 codes drainage differently
# and layers its topsoil as 0-20 cm. su_symbol74 and su_symbol90 are the FAO-74
# and FAO-90 soil unit symbols, which identify Histosols.
.hwsd_drainage_columns <- function() {
  c("mu_global", "share", "drainage", "source")
}

.hwsd_texture_fao_columns <- function() {
  c(
    "mu_global",
    "share",
    "t_usda_tex",
    "t_clay",
    "t_sand",
    "su_symbol74",
    "su_symbol90",
    "source"
  )
}

# HWSD drainage code -> IMAGE-GNM Table 2 class (R/datasets_balances.R,
# image_gnm_leaching_factors). The codes and labels are those of the D_DRAINAGE
# lookup of HWSD.mdb and HWSD_META.mdb, the official v1.2 files. The
# HWSD.SQLite conversion carries "* TRIAL *" for code 1, and for codes of
# D_USDA_TEX_CLASS and D_SWR that the documentation prints in full (pp. 15 and
# 13), so its labels are not used. The class order is the code order, from the
# wettest to the driest class.
.hwsd_drainage_crosswalk <- function() {
  system.file(
    "extdata",
    "balances",
    "hwsd_drainage_classes.csv",
    package = "whep"
  ) |>
    utils::read.csv(stringsAsFactors = FALSE) |>
    tibble::as_tibble() |>
    dplyr::arrange(.data$drainage_code)
}

.hwsd_drainage_classes <- function() {
  .hwsd_drainage_crosswalk()$soil_drainage_class
}

# The class limits of the FAO texture definition (documentation p. 10), as a
# named vector of percentages.
.hwsd_texture_fao_limits <- function() {
  limits <- system.file(
    "extdata",
    "balances",
    "hwsd_texture_fao_limits.csv",
    package = "whep"
  ) |>
    utils::read.csv(stringsAsFactors = FALSE)
  rlang::set_names(limits$value_pct, limits$limit)
}

# The soil unit symbols of Histosols, by symbol column (documentation pp. 29,
# 31).
.hwsd_histosol_units <- function() {
  system.file(
    "extdata",
    "balances",
    "hwsd_histosol_units.csv",
    package = "whep"
  ) |>
    utils::read.csv(stringsAsFactors = FALSE) |>
    tibble::as_tibble()
}

# The texture classes of image_gnm_leaching_factors that HWSD v1.2 can supply.
# "very_fine" is not among them: the documentation defines three classes only.
.hwsd_texture_fao_classes <- function() {
  c("coarse", "medium", "fine", "organic")
}

# Whether a soil component's unit is a Histosol under either legend. A missing
# symbol is not a Histosol.
.hwsd_is_histosol <- function(
  symbol74,
  symbol90,
  units = .hwsd_histosol_units()
) {
  by_column <- split(units$symbol, units$symbol_column)
  symbol74 %in% by_column$su_symbol74 | symbol90 %in% by_column$su_symbol90
}

# The FAO texture class of each soil component. The limits are applied as
# printed: coarse needs less than 18% clay AND MORE than 65% sand, fine needs
# MORE than 35% clay, and medium takes everything else with up to 35% clay, so
# the boundary values 35% clay and 65% sand are medium. The printed medium
# definition leaves those two values in no class; HWSD's own T_TEXTURE calls
# every such component medium (726 of 47,522 soil components). A component with
# no USDA texture class has no mineral texture, whatever clay and sand it is
# stamped with (zeros). A Histosol is organic whatever its fractions.
.hwsd_texture_fao_class <- function(
  t_clay,
  t_sand,
  t_usda_tex,
  histosol,
  limits = .hwsd_texture_fao_limits()
) {
  is_missing <- is.na(t_usda_tex) | is.na(t_clay) | is.na(t_sand)
  is_coarse <- t_clay < limits[["coarse_clay_max_pct"]] &
    t_sand > limits[["coarse_sand_min_pct"]]
  is_fine <- t_clay > limits[["fine_clay_min_pct"]]
  mineral <- data.table::fifelse(
    is_coarse,
    "coarse",
    data.table::fifelse(is_fine, "fine", "medium", na = "medium"),
    na = data.table::fifelse(is_fine, "fine", "medium", na = "medium")
  )
  mineral[is_missing] <- NA_character_
  data.table::fifelse(histosol, "organic", mineral, na = mineral)
}

# A clay or sand fraction outside 0-100% means the extract is on another scale
# or corrupted, and would classify without a trace.
.check_hwsd_fractions <- function(attrs) {
  bad <- dplyr::coalesce(
    attrs$t_clay < 0 |
      attrs$t_clay > 100 |
      attrs$t_sand < 0 |
      attrs$t_sand > 100 |
      attrs$t_clay + attrs$t_sand > 100,
    FALSE
  )
  if (any(bad)) {
    cli::cli_abort(
      c(
        "{sum(bad)} HWSD component{?s} hold{?s/} a topsoil clay or sand
         fraction outside 0-100%.",
        i = "{.field t_clay} and {.field t_sand} are percentages by weight,
             and they cannot sum to more than 100."
      ),
      class = "whep_hwsd_value"
    )
  }
  attrs
}

# Both classifications belong to HWSD v1.2 and refuse another extract.
.check_hwsd_v12 <- function(attrs) {
  other <- setdiff(unique(attrs$source), "hwsd_v1.2")
  if (length(other) > 0) {
    cli::cli_abort(
      c(
        "The HWSD extract is {.val {other}}, not {.val hwsd_v1.2}.",
        i = "The drainage codes and the 0-30 cm texture classes are those of
             HWSD v1.2, which {.path inst/scripts/export_hwsd_attributes.R}
             exports. HWSD2 codes drainage differently."
      ),
      class = "whep_hwsd_version"
    )
  }
  attrs
}

# For each map unit, the class with the largest summed `share` over its
# components. Components without a class are skipped. A tie goes to the class
# listed first in `classes`, so the answer does not depend on row order.
.derive_dominant_class <- function(components, class_col, classes) {
  components <- .check_hwsd_range(
    components,
    "share",
    min = 0,
    max = 100,
    min_inclusive = FALSE
  )
  cls_vec <- components[[class_col]]
  keep <- which(!is.na(cls_vec))
  if (length(keep) == 0L) {
    cols <- list(components$mu_global[0L], cls_vec[0L])
    names(cols) <- c("mu_global", class_col)
    return(whep_carry_access(tibble::new_tibble(cols, nrow = 0L), components))
  }
  dt <- data.table::setDT(list(
    mu_global = components$mu_global[keep],
    .hwsd_cls = cls_vec[keep],
    share = as.numeric(components$share[keep])
  ))
  sums <- dt[,
    list(class_share = sum(share, na.rm = TRUE)),
    by = c("mu_global", ".hwsd_cls")
  ]
  data.table::set(
    sums,
    j = ".hwsd_rank",
    value = match(sums$.hwsd_cls, classes)
  )
  data.table::setorderv(
    sums,
    c("mu_global", "class_share", ".hwsd_rank"),
    c(1L, -1L, 1L),
    na.last = TRUE
  )
  best <- sums[!duplicated(sums$mu_global)]
  cols <- list(best$mu_global, best$.hwsd_cls)
  names(cols) <- c("mu_global", class_col)
  whep_carry_access(tibble::new_tibble(cols, nrow = nrow(best)), components)
}

# The drainage class of each map unit. A code the crosswalk does not hold is a
# corrupted lookup or another vocabulary, so it aborts instead of dropping.
.derive_mu_drainage_class <- function(attrs) {
  crosswalk <- .hwsd_drainage_crosswalk()
  unknown <- setdiff(
    unique(stats::na.omit(attrs$drainage)),
    crosswalk$drainage_code
  )
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "The HWSD extract carries drainage code{?s} {.val {unknown}}, which
         the crosswalk does not hold.",
        i = "Expected codes {.val {crosswalk$drainage_code}}."
      ),
      class = "whep_hwsd_drainage_code"
    )
  }
  idx <- match(attrs$drainage, crosswalk$drainage_code)
  attrs$soil_drainage_class <- crosswalk$soil_drainage_class[idx]
  .derive_dominant_class(
    attrs,
    "soil_drainage_class",
    crosswalk$soil_drainage_class
  )
}

# The FAO texture class of each map unit.
.derive_mu_texture_fao <- function(attrs) {
  limits <- .hwsd_texture_fao_limits()
  units <- .hwsd_histosol_units()
  attrs <- attrs |>
    .check_hwsd_fractions() |>
    .check_hwsd_range("t_usda_tex", min = 0, min_inclusive = FALSE)
  attrs$soil_texture_fao <- .hwsd_texture_fao_class(
    attrs$t_clay,
    attrs$t_sand,
    attrs$t_usda_tex,
    .hwsd_is_histosol(attrs$su_symbol74, attrs$su_symbol90, units),
    limits
  )
  .derive_dominant_class(
    attrs,
    "soil_texture_fao",
    .hwsd_texture_fao_classes()
  )
}

# Per-cell pixel counts by drainage class from a local HWSD archive.
.derive_drainage_counts <- function(dir, target_grid) {
  rlang::check_installed("terra")
  mu_class <- .read_hwsd_attributes_local(
    dir,
    required = .hwsd_drainage_columns()
  ) |>
    .check_hwsd_v12() |>
    .derive_mu_drainage_class()
  .aggregate_hwsd_class_counts(
    dir,
    mu_class,
    class_col = "soil_drainage_class",
    classes = .hwsd_drainage_classes(),
    target_grid = target_grid
  )
}

# Per-cell pixel counts by FAO texture class from a local HWSD archive.
.derive_texture_fao_counts <- function(dir, target_grid) {
  rlang::check_installed("terra")
  mu_class <- .read_hwsd_attributes_local(
    dir,
    required = .hwsd_texture_fao_columns()
  ) |>
    .check_hwsd_v12() |>
    .derive_mu_texture_fao()
  .aggregate_hwsd_class_counts(
    dir,
    mu_class,
    class_col = "soil_texture_fao",
    classes = .hwsd_texture_fao_classes(),
    target_grid = target_grid
  )
}

.hwsd_count_matrix <- function(counts, ncols) {
  m <- as.matrix(as.data.frame(counts)[, ncols, drop = FALSE])
  if (any(is.infinite(m) | is.nan(m) | (!is.na(m) & m < 0))) {
    cli::cli_abort(
      "HWSD class pixel counts must be finite and non-negative.",
      class = "whep_hwsd_value"
    )
  }
  m[is.na(m)] <- 0
  m
}

# The class with the most pixels in each cell of a per-class counts grid, with
# its method stamp. `method` is one string or a string per class. A tie goes to
# the first class of `classes`, and the stamp then ends in
# ";tied_dominant_class", so a tied cell is not read as a clear majority.
.modal_class_from_counts <- function(
  counts,
  classes,
  class_col,
  method_col,
  method
) {
  ncols <- paste0("n_", classes)
  .check_columns(counts, c("lon", "lat", ncols), "class counts")
  m <- .hwsd_count_matrix(counts, ncols)
  if (any(rowSums(m) <= 0)) {
    cli::cli_abort(
      "{sum(rowSums(m) <= 0)} cell{?s} carry no classified HWSD pixel."
    )
  }
  top <- max.col(m, ties.method = "first")
  tied <- rowSums(m == m[cbind(seq_len(nrow(m)), top)]) > 1
  stamp <- if (length(method) == 1L) {
    rep(method, length(top))
  } else {
    unname(method[classes[top]])
  }
  out <- tibble::tibble(
    lon = counts$lon,
    lat = counts$lat,
    "{class_col}" := classes[top],
    "{method_col}" := paste0(
      stamp,
      dplyr::if_else(tied, ";tied_dominant_class", "")
    )
  )
  whep_carry_access(out, counts)
}

# ---- Pinned derived grids ---------------------------------------------------

# WHEP publishes the two derived HWSD grids so that nobody has to aggregate an
# 11 GB archive (about an hour per pass) and -- the reason that matters more --
# so that everyone reads ONE vintage. The archive itself stays a third-party
# download; what is pinned is the WHEP-built product of it.
.hwsd_texture_pin <- function() {
  "hwsd-texture-class-grid"
}

.hwsd_clay_pin <- function() {
  "hwsd-clay-grid"
}

# The two class grids hold per-class pixel counts, as the texture grid does, so
# a later change of how a count becomes a class does not need a new pin.
.hwsd_drainage_pin <- function() {
  "hwsd-drainage-class-grid"
}

.hwsd_texture_fao_pin <- function() {
  "hwsd-texture-fao-grid"
}

# Read one of those pins, aborting in a way that names BOTH routes. Modelled on
# `.read_lpjml_pin()` (R/feed_lpjml.R) and `.read_cell_polity_pin()`
# (R/n_balance_spatialize.R); deliberately duplicated rather than generalised,
# so a change here cannot reach the LPJmL path.
.read_hwsd_pin <- function(alias, version = NULL) {
  tryCatch(
    whep_read_file(alias, version = version),
    error = function(e) {
      cli::cli_abort(
        c(
          "Could not read the pinned {.val {alias}} grid.",
          i = "Either fetch the pin (network access required), or derive the
               grid locally with {.code source = \"local\"} and
               {.envvar WHEP_HWSD_DIR} pointing at an HWSD archive
               ({.path inst/scripts/download/download_hwsd.R} fetches one).",
          x = conditionMessage(e)
        ),
        call = NULL
      )
    }
  )
}

# Restrict a global pinned grid to the caller's area of interest using the SAME
# padded bounding box the local path crops to (`.hwsd_target_extent()` pads by
# half a target cell), never by target-cell membership.
#
# That distinction is not cosmetic. `.gapfill_soil()` fills a cell that has no
# aggregated neighbour from a CONSTANT -- pH 7.0, or loam hydraulics -- so if
# the pin route handed back a smaller neighbour pool than the local route, the
# two would disagree only at the edges, only for gap-filled cells, and would
# look like plausible soil either way.
.hwsd_crop_to_target <- function(grid, target_grid, target_res = 0.5) {
  if (is.null(target_grid)) {
    return(grid)
  }
  # An NA or non-finite coordinate aborts the LOCAL route at `terra::ext()`.
  # Tolerating it here (with na.rm) made the two routes disagree in the worst
  # direction: the pin route kept the NA rows, `.gapfill_soil()` found no
  # neighbour for a coordinate that does not exist, and stamped them with its
  # loam CONSTANT -- plausible soil at a place that is not on the map. Refuse
  # it on both routes.
  bad_na <- is.na(target_grid$lon) | is.na(target_grid$lat)
  if (any(bad_na)) {
    cli::cli_abort(c(
      "{sum(bad_na)} target cell{?s} ha{?s/ve} a missing coordinate.",
      i = "A cell with no {.field lon}/{.field lat} cannot be gap-filled from
           its neighbours and would take the fallback constant instead."
    ))
  }
  bad_inf <- !is.finite(target_grid$lon) | !is.finite(target_grid$lat)
  if (any(bad_inf)) {
    cli::cli_abort(c(
      "{sum(bad_inf)} target cell{?s} ha{?s/ve} a non-finite coordinate.",
      i = "Every target cell must carry finite {.field lon} and {.field lat}
           values."
    ))
  }
  if (nrow(target_grid) == 0L) {
    out <- tibble::as_tibble(grid)[0L, , drop = FALSE]
    attr(out, ".internal.selfref") <- NULL
    return(whep_carry_access(out, grid, target_grid))
  }
  pad <- target_res / 2
  dplyr::filter(
    grid,
    .data$lon >= min(target_grid$lon) - pad,
    .data$lon <= max(target_grid$lon) + pad,
    .data$lat >= min(target_grid$lat) - pad,
    .data$lat <= max(target_grid$lat) + pad
  )
}

# Both routes are checked the same way, so a pin cannot carry something the
# local path would have refused.
.check_hwsd_grid <- function(grid, cols, source_label, target_res = 0.5) {
  .check_columns(grid, c("lon", "lat", cols), source_label)
  if (nrow(grid) == 0L) {
    cli::cli_abort(
      "{.val {source_label}} carries no cells."
    )
  }
  bad_coord <- !is.finite(grid$lon) | !is.finite(grid$lat)
  if (any(bad_coord)) {
    cli::cli_abort(c(
      "{.val {source_label}} has {sum(bad_coord)} cell{?s} with non-finite
       coordinates.",
      i = "Every cell must carry finite {.field lon} and {.field lat} values."
    ))
  }
  # A repeated cell multiplies through `.gapfill_soil_hydraulic()`, whose three
  # per-property results are recombined with an inner join: two duplicate rows
  # become eight, each mixing t_field, t_wilt and porosity taken from DIFFERENT
  # source cells. That produced t_wilt above t_field -- physically impossible
  # soil -- from a grid that passed every other check.
  xy <- tibble::new_tibble(
    list(lon = grid$lon, lat = grid$lat),
    nrow = nrow(grid)
  )
  n_dup <- nrow(grid) - vctrs::vec_unique_count(xy)
  if (n_dup > 0L) {
    cli::cli_abort(c(
      "{.val {source_label}} repeats {n_dup} cell{?s}.",
      i = "Each (lon, lat) must appear once; duplicates recombine across
           properties and can yield t_wilt above t_field."
    ))
  }
  d_lon <- grid$lon - target_res / 2
  d_lat <- grid$lat - target_res / 2
  off <- abs(d_lon - round(d_lon / target_res) * target_res) > 1e-6 |
    abs(d_lat - round(d_lat / target_res) * target_res) > 1e-6
  if (any(off)) {
    cli::cli_abort(c(
      "{.val {source_label}} is not on {.val {target_res}}-degree centres.",
      i = "{sum(off)} cell{?s} off-grid, e.g. lon {.val {grid$lon[off][1]}},
           lat {.val {grid$lat[off][1]}}."
    ))
  }
  out <- tibble::as_tibble(grid)
  attr(out, ".internal.selfref") <- NULL
  whep_carry_access(out, grid)
}

# One resolution point for both grids, so they cannot drift apart.
#
# Order: an explicitly supplied table wins; an explicit `hwsd_dir` or
# `source = "local"` derives locally; otherwise the pin. Pin-first is the
# deliberate choice and it differs from `.gn_can_read_run()`, which lets
# WHEP_LPJML_RUN_DIR outrank its pin. The reason: an LPJmL run is the user's
# OWN model output and no two runs are meant to agree, whereas the HWSD grids
# are a deterministic product of a third-party archive that exists in two
# incompatible versions (v1.2 topsoil 0-30 cm; HWSD2 D1 0-20 cm, whep#851).
# Reading one shared vintage is the point of publishing them, so a set
# WHEP_HWSD_DIR alone does not silently opt a user out -- it is said out loud
# instead, and `source = "local"` opts out explicitly.
.resolve_hwsd_grid <- function(
  alias,
  cols,
  derive,
  hwsd_dir = NULL,
  data_grid = NULL,
  source = c("auto", "pin", "local"),
  version = NULL,
  target_grid = NULL
) {
  source <- rlang::arg_match(source)
  if (!is.null(data_grid)) {
    return(.check_hwsd_grid(data_grid, cols, "supplied grid"))
  }
  local <- source == "local" || (source == "auto" && !is.null(hwsd_dir))
  if (source == "pin" && !is.null(hwsd_dir)) {
    cli::cli_abort(
      "{.arg hwsd_dir} derives locally; it cannot be combined with
       {.code source = \"pin\"}."
    )
  }
  if (local) {
    return(.check_hwsd_grid(
      derive(.resolve_hwsd_dir(hwsd_dir), target_grid),
      cols,
      "locally derived grid"
    ))
  }
  if (
    source == "auto" &&
      !is.null(.resolve_whep_path(NULL, "WHEP_HWSD_DIR", required = FALSE))
  ) {
    cli::cli_inform(c(
      i = "Reading the pinned {.val {alias}} even though
           {.envvar WHEP_HWSD_DIR} is set, so every user shares one vintage.",
      i = "Pass {.code source = \"local\"} to derive it from your archive."
    ))
  }
  .read_hwsd_pin(alias, version) |>
    .hwsd_crop_to_target(target_grid) |>
    .check_hwsd_grid(cols, alias)
}

# The USDA texture classes, in one fixed order, so a counts grid's columns
# mean the same thing wherever it was produced.
.hwsd_texture_classes <- function() {
  sort(unique(whep::soil_hydraulic_by_texture$usda_texture_class))
}

# Per-cell pixel COUNTS in each USDA texture class.
#
# This, not the hydraulic values, is what belongs in a published artifact.
# `t_field`, `t_wilt` and `porosity` are not HWSD quantities: each map unit
# resolves to a dominant texture class and then to that class's CONSTANTS from
# `whep::soil_hydraulic_by_texture`. Publishing the values would freeze that
# coefficient table, and `whep::hwsd_texture_usda` with it, inside a data
# artifact -- so a later revision of either would move every local user while
# pinned users stayed frozen, silently. That is exactly what this package
# forbids for its LPJmL pins, which "hold ONLY LPJmL-derived quantities".
#
# Nothing is lost by carrying counts instead. A pixel's value depends on the
# pixel only through its class and the aggregation is a plain mean, so
#
#   mean = sum_k (n_k * v_k) / sum_k n_k
#
# reproduces the values exactly (measured: max absolute difference 4e-14 over a
# real window). See `.hydraulic_from_class_counts()`.
.aggregate_hwsd_classes <- function(
  hwsd_dir,
  mu_class,
  target_res = 0.5,
  target_grid = NULL
) {
  .aggregate_hwsd_class_counts(
    hwsd_dir,
    mu_class,
    class_col = "usda_texture_class",
    classes = .hwsd_texture_classes(),
    target_res = target_res,
    target_grid = target_grid
  )
}

# The same count aggregation for any classification: `mu_class` holds one class
# per map unit in `class_col`, `classes` fixes the column order, and a map unit
# whose class is not in `classes` is counted by no column.
.aggregate_hwsd_class_counts <- function(
  hwsd_dir,
  mu_class,
  class_col,
  classes,
  target_res = 0.5,
  target_grid = NULL
) {
  idx <- match(mu_class[[class_col]], classes)
  keep <- !is.na(idx)
  cols <- rlang::set_names(
    rep("class_index", length(classes)),
    paste0("n_", classes)
  )
  .aggregate_hwsd_multi(
    hwsd_dir,
    tibble::tibble(
      mu_global = mu_class$mu_global[keep],
      class_index = idx[keep]
    ),
    target_res = target_res,
    target_grid = target_grid,
    cols = cols,
    reduce = "counts"
  )
}

# Turn a per-cell class-counts grid into the three hydraulic columns, using
# whichever `soil_hydraulic_by_texture` the INSTALLED package carries -- which
# is the whole point of pinning counts rather than values.
#
# The 2-decimal quantisation is kept deliberately, because the previous route
# (aggregate the values, then round) applied it and this branch is not the
# place to revisit it. The counts are exact integers, so the precision is now
# free and dropping the rounding would be more faithful -- but it would move
# EVERY cell by up to 0.005, where keeping it moves at most ~0.05% of cells by
# one quantisation step. Measured globally over 65,794 cells, the number that
# can flip is 32 (t_field), 38 (t_wilt) and 25 (porosity): exactly those whose
# unrounded value lands on a .xx5 boundary, where the two routes' 1e-16
# difference in representation sends `round()` opposite ways. No
# reimplementation can make a tie fall the same side twice.
.hydraulic_from_class_counts <- function(
  counts,
  coef = whep::soil_hydraulic_by_texture
) {
  classes <- .hwsd_texture_classes()
  ncols <- paste0("n_", classes)
  .check_columns(counts, c("lon", "lat", ncols), "texture class counts")
  at <- match(classes, coef$usda_texture_class)
  m <- .hwsd_count_matrix(counts, ncols)
  total <- rowSums(m)
  if (any(total <= 0)) {
    cli::cli_abort(
      "{sum(total <= 0)} cell{?s} carry no classified HWSD pixel."
    )
  }
  out <- tibble::tibble(
    lon = counts$lon,
    lat = counts$lat,
    t_field = round(as.vector(m %*% coef$field_capacity[at]) / total, 2),
    t_wilt = round(as.vector(m %*% coef$wilting_point[at]) / total, 2),
    porosity = round(as.vector(m %*% coef$porosity[at]) / total, 2)
  )
  whep_carry_access(out, counts)
}

# RETAINED AS THE ORACLE, not as live code. `read_soil_hydraulic()` no longer
# calls this: it aggregates per-class pixel COUNTS and multiplies by the
# coefficient table, so the coefficients stay in code instead of being frozen
# into a published grid. This function is the previous route, kept because
# `test_hwsd_soil.R` checks the counts route reproduces it exactly. Deleting it
# would delete the only independent reference that check has.
#
# Aggregate the three per-map-unit hydraulic columns to the 0.5-degree grid,
# reusing .aggregate_hwsd() (crop -> classify -> mean-aggregate) once per
# column and joining the results on the cell key.
.aggregate_hwsd_hydraulic <- function(hwsd_dir, mu_hyd, target_grid) {
  cols <- c(t_field = "t_field", t_wilt = "t_wilt", porosity = "porosity")
  .aggregate_hwsd_multi(
    hwsd_dir,
    mu_hyd,
    target_res = 0.5,
    target_grid = target_grid,
    cols = cols
  )
}

# Gap-fill cells in the target grid missing from the aggregated hydraulic grid
# from the nearest available neighbour, one property at a time via the shared
# Gap-fill all three soil hydraulic properties in one pass over the shared
# coordinate grid. Each property's no-neighbour fallback is its central-texture
# (loam) reference from soil_hydraulic_by_texture, never the pH reader's neutral
# 7.0 (which is impossible for a volumetric fraction in (0, 1) and would corrupt
# the ICBM moisture modifier downstream).
.gapfill_soil_hydraulic <- function(grid, country_grid) {
  loam <- whep::soil_hydraulic_by_texture |>
    dplyr::filter(.data$usda_texture_class == "loam")
  fallbacks <- c(
    t_field = loam$field_capacity,
    t_wilt = loam$wilting_point,
    porosity = loam$porosity
  )
  cols <- names(fallbacks)
  grid_tbl <- tibble::as_tibble(grid)
  attr(grid_tbl, ".internal.selfref") <- NULL
  missing <- .hwsd_missing_cells(country_grid, grid_tbl)
  if (nrow(missing) == 0L) {
    return(whep_carry_access(
      dplyr::select(grid_tbl, "lon", "lat", dplyr::all_of(cols)),
      grid,
      country_grid
    ))
  }
  cli::cli_alert_info("Gap-filling {nrow(missing)} soil hydraulic cells...")
  filled_vals <- .fill_soil_cells_multi(
    missing$lon,
    missing$lat,
    grid_tbl$lon,
    grid_tbl$lat,
    as.list(unclass(grid_tbl)[cols]),
    max_search = 100L,
    fallbacks = fallbacks
  )
  filled <- tibble::new_tibble(
    list(
      lon = missing$lon,
      lat = missing$lat,
      t_field = filled_vals$t_field,
      t_wilt = filled_vals$t_wilt,
      porosity = filled_vals$porosity
    ),
    nrow = nrow(missing)
  )
  out <- dplyr::bind_rows(
    dplyr::select(grid_tbl, "lon", "lat", dplyr::all_of(cols)),
    filled
  )
  whep_carry_access(out, grid, country_grid)
}

.hwsd_missing_cells <- function(country_grid, grid) {
  c_xy <- tibble::new_tibble(
    list(lon = country_grid$lon, lat = country_grid$lat),
    nrow = nrow(country_grid)
  )
  g_xy <- tibble::new_tibble(
    list(lon = grid$lon, lat = grid$lat),
    nrow = nrow(grid)
  )
  target_xy <- vctrs::vec_unique(c_xy)
  in_grid <- vctrs::vec_in(target_xy, g_xy)
  target_xy[!in_grid, , drop = FALSE]
}

# Reclassify the HWSD map-unit raster to a per-cell numeric attribute
# (`value_col` of `mu_soils`) and spatially aggregate to WHEP's 0.5-degree
# grid (mean of native cells per block), returning it as `out_col`. When
# `target_grid` (a `lon`/`lat` tibble) is supplied, the raster is first
# cropped to that grid's bounding box (padded half a target cell on each
# side) BEFORE the expensive terra::classify(), so a regional caller never
# materialises or reclassifies the full-resolution global HWSD raster (which
# otherwise exhausts memory and crashes the R session). Shared by the soil-pH
# and soil-hydraulic-property readers.
.aggregate_hwsd <- function(
  hwsd_dir,
  mu_soils,
  target_res,
  target_grid = NULL,
  value_col = "t_ph_h2o",
  out_col = "soil_ph"
) {
  .aggregate_hwsd_multi(
    hwsd_dir,
    mu_soils,
    target_res,
    target_grid,
    rlang::set_names(value_col, out_col)
  )
}

# Aggregate one or more map-unit attributes onto the target grid in a SINGLE
# banded pass over the raster. `cols` is a named character vector mapping each
# output column to its `mu_soils` attribute.
#
# Each band is cropped ONCE -- the crop is the part that touches the ~11 GB
# file on disk -- and every attribute is then classified and mean-aggregated
# from that one in-memory band. `.aggregate_hwsd_hydraulic()` previously called
# the single-column entry point once per property, so the whole raster was read
# three times to produce three reclassifications of the very same pixels, and
# `.cb_hwsd_clay()` read it a fourth time for clay. On a machine reading its
# soil texture locally that was the dominant cost of a gridded carbon balance:
# `.socd_soil_hydraulic()` alone ran over 35 minutes.
#
# The result is unchanged. Per-column NA dropping and the inner join between
# columns are both kept; joining within a band and binding bands afterwards is
# the same set as binding first and joining after, because each cell belongs to
# exactly one band and the bands are disjoint.
.aggregate_hwsd_multi <- function(
  hwsd_dir,
  mu_soils,
  target_res,
  target_grid = NULL,
  cols = c(soil_ph = "t_ph_h2o"),
  reduce = c("mean", "counts")
) {
  reduce <- rlang::arg_match(reduce)
  hwsd_path <- file.path(hwsd_dir, "hwsd.bil")
  if (!file.exists(hwsd_path)) {
    cli::cli_abort("HWSD raster not found at {.file {hwsd_path}}.")
  }
  # terra::rast() only opens the file; the pixels stay on disk until a band asks
  # for them. Cropping the whole grid up front would pull all ~11 GB into memory
  # before any aggregation happens, which is the cost this banding avoids.
  key <- .hwsd_cache_key(
    hwsd_path,
    target_res,
    cols,
    target_grid,
    mu_soils,
    reduce
  )
  cached <- .hwsd_cache_read(key)
  if (!is.null(cached)) {
    return(cached)
  }
  src <- terra::rast(hwsd_path)
  extent <- .hwsd_target_extent(src, target_grid, target_res)
  # For counts every output column shares ONE reclassification -- map unit to
  # class index -- so the band is classified once and then counted per class,
  # rather than classified once per column.
  mu_df <- as.data.frame(mu_soils)
  rcls <- if (reduce == "counts") {
    list(as.matrix(mu_df[, c("mu_global", "class_index"), drop = FALSE]))
  } else {
    purrr::map(cols, \(col) {
      as.matrix(mu_df[, c("mu_global", col), drop = FALSE])
    })
  }
  out <- purrr::map(
    .hwsd_band_extents(extent, target_res),
    \(band) {
      .hwsd_band_values(
        src,
        band,
        rcls,
        target_res,
        reduce,
        names(cols)
      )
    }
  ) |>
    dplyr::bind_rows() |>
    tibble::as_tibble()
  # An empty grid must never be cached, and never be returned. Downstream,
  # `.gapfill_soil()` fills a cell with no neighbour from a CONSTANT -- pH 7.0,
  # or loam hydraulics -- so a zero-row aggregation does not surface as a gap,
  # it surfaces as plausible soil covering the whole world. Caching would turn
  # that from a one-off into a permanent answer.
  if (nrow(out) == 0L) {
    cli::cli_abort(c(
      "Aggregating HWSD produced no cells.",
      i = "Check the raster at {.file {hwsd_path}} and the target grid."
    ))
  }
  .hwsd_cache_write(key, out)
  out
}

# Derived HWSD grids are cached on disk because they are a PURE FUNCTION of the
# archive and the target grid, and are otherwise recomputed from an ~11 GB
# raster on every build, in every session, for every year -- even though soil
# texture does not vary with any of them. Same directory the verified downloads
# already use.
.hwsd_cache_dir <- function() {
  # `WHEP_HWSD_CACHE_DIR` exists so the test suite can point this somewhere
  # disposable. Without it every test that aggregates a fixture HWSD would
  # write into the user's real cache, and -- worse than the litter -- a later
  # test could then read a cached grid instead of exercising the aggregation
  # it means to test.
  .resolve_whep_path(NULL, "WHEP_HWSD_CACHE_DIR", required = FALSE) %||%
    file.path(rappdirs::user_cache_dir("whep"), "hwsd")
}

# Everything the aggregation depends on goes into the key, so a cache hit can
# only happen when recomputing would give the same answer: the archive's
# identity (a replaced or re-downloaded HWSD changes size or mtime), the
# resolution, the attribute mapping, the target grid's own cells, and
# `mu_soils` itself -- which covers the DERIVED attribute values, so a change
# to `.derive_map_unit_hydraulic()` invalidates every grid it fed.
# Bumped whenever anything that CHANGES the aggregated numbers changes: the
# band height, the rounding, the aggregation function or its `na.rm`, the
# `others = NA` classify policy, or a terra upgrade that moves a value. The
# archive's own mtime cannot stand in for this -- an algorithm change leaves
# every user's archive untouched, so without a version here they would be
# served grids computed by the OLD code indefinitely, with the right schema and
# plausible values. Same shape as the #384 stale-`.rda` failure.
.hwsd_cache_algo_version <- function() {
  "2026-12-25.1"
}

.hwsd_cache_key <- function(
  hwsd_path,
  target_res,
  cols,
  target_grid,
  mu_soils,
  reduce = "mean"
) {
  # The `.hdr` sidecar carries the grid geometry terra reads (rows, columns,
  # corner coordinates, pixel type, byte order). A corrected or re-extracted
  # header with an untouched `.bil` changes every aggregated cell, so both
  # files are identified, not just the one holding the pixels.
  files <- c(hwsd_path, sub("\\.bil$", ".hdr", hwsd_path))
  info <- file.info(files)
  # An unstattable path yields NA size and mtime, which hash happily and make
  # every such directory share one key. The grid is always recomputable, so
  # refusing is free; serving another archive's grid is not.
  bad <- files[is.na(info$size) | is.na(info$mtime)]
  if (length(bad) > 0) {
    cli::cli_abort(c(
      "Cannot fingerprint the HWSD archive for caching.",
      i = "Could not stat {.file {bad}}."
    ))
  }
  rlang::hash(list(
    algo = .hwsd_cache_algo_version(),
    reduce = reduce,
    size = info$size,
    mtime = info$mtime,
    target_res = target_res,
    cols = cols,
    grid = if (is.null(target_grid)) {
      NULL
    } else {
      xy <- tibble::new_tibble(
        list(lon = target_grid$lon, lat = target_grid$lat),
        nrow = nrow(target_grid)
      )
      dplyr::arrange(
        dplyr::distinct(xy),
        .data$lon,
        .data$lat
      )
    },
    mu_soils = mu_soils
  ))
}

# A corrupt or half-written cache file must never fail a build: the grid is
# always recomputable, so an unreadable entry is treated as a miss.
.hwsd_cache_read <- function(key) {
  path <- file.path(.hwsd_cache_dir(), paste0(key, ".parquet"))
  if (!file.exists(path)) {
    return(NULL)
  }
  out <- tryCatch(
    tibble::as_tibble(nanoparquet::read_parquet(path)),
    error = function(e) NULL
  )
  # A zero-row entry is treated as a MISS rather than a hit, for the same
  # reason the producer refuses to write one: an empty grid is indistinguishable
  # downstream from soil that happens to be constant everywhere.
  if (is.null(out) || nrow(out) == 0L) {
    return(NULL)
  }
  out
}

# Written via a temporary file and renamed, so a build interrupted mid-write
# cannot leave a truncated grid behind under a key that claims to be complete.
# A cache that cannot be written (read-only home, full disk) is not an error.
.hwsd_cache_write <- function(key, value) {
  dir <- .hwsd_cache_dir()
  path <- file.path(dir, paste0(key, ".parquet"))
  tryCatch(
    {
      if (!dir.exists(dir)) {
        dir.create(dir, recursive = TRUE)
      }
      tmp <- paste0(path, ".tmp-", Sys.getpid())
      nanoparquet::write_parquet(value, tmp)
      file.rename(tmp, path)
    },
    error = function(e) {
      cli::cli_warn(
        "Could not cache the derived HWSD grid: {conditionMessage(e)}"
      )
    }
  )
  invisible(value)
}

# The extent to aggregate over: the target grid's bounding box padded by half a
# target cell, or the whole raster when no target grid is given.
.hwsd_target_extent <- function(src, target_grid, target_res) {
  if (is.null(target_grid)) {
    return(terra::ext(src))
  }
  pad <- target_res / 2
  terra::ext(
    min(target_grid$lon) - pad,
    max(target_grid$lon) + pad,
    min(target_grid$lat) - pad,
    max(target_grid$lat) + pad
  )
}

# The whole-number factor that aggregates `src_res` up to `target_res`. Round,
# never truncate, and refuse a ratio that is not whole rather than silently
# accepting one.
#
# `as.integer()` truncates, and the ratio does not arrive exact. The EHdr
# sidecar stores the cell size to 15 significant digits, so a resolution that
# is an exact ratio in memory comes back perturbed: at one sixth of a degree
# the header holds 0.166666666666667, `terra::res()` reads back
# 0.16666666666666699, and 0.5 over that is 2.99999999999999423, which
# truncates to 2. The whole world is then aggregated over 2x2 blocks where 3x3
# is meant -- a complete, plausible grid at the wrong support, with no warning,
# no NA and no failed check. HWSD's own header rounds the other way
# (0.5 / 0.00833333333333332975 = 60.0000000000000284, truncating to the
# correct 60), so the aggregation is right today by luck, not by design, and a
# re-download whose header rounded up would flip it.
#
# The tolerance is relative and has fourteen orders of magnitude of clearance
# on both sides: the header round trip moves the ratio by ~1e-16 relative,
# while the smallest genuine mismatch -- a factor out by one source pixel --
# moves it by 1/factor, which is 1.7e-2 at HWSD's factor of 60.
.hwsd_agg_factor <- function(target_res, src_res) {
  ok <- is.numeric(target_res) &&
    length(target_res) == 1L &&
    is.finite(target_res) &&
    target_res > 0 &&
    is.numeric(src_res) &&
    length(src_res) == 1L &&
    is.finite(src_res) &&
    src_res > 0
  if (!ok) {
    cli::cli_abort(c(
      "HWSD target and source resolutions must be single finite positive
       numbers.",
      "i" = "Got target {.val {target_res}} and source {.val {src_res}}."
    ))
  }
  ratio <- target_res / src_res
  whole <- round(ratio)
  residue <- ratio - whole
  if (
    !is.finite(ratio) ||
      whole < 1 ||
      whole > .Machine$integer.max ||
      abs(residue) > .hwsd_agg_tolerance() * whole
  ) {
    cli::cli_abort(c(
      "Target resolution is not a whole multiple of the source resolution.",
      "i" = "Target {.val {target_res}} over source {.val {src_res}} is
             {.val {ratio}}.",
      "i" = "Nearest whole factor {.val {whole}}, residue {.val {residue}}."
    ))
  }
  as.integer(whole)
}

# Relative tolerance on the aggregation ratio's distance from a whole number.
.hwsd_agg_tolerance <- function() {
  1e-6
}
# Split an extent into latitude bands, each a whole number of target rows tall.
# Whole target rows is what makes this safe: every aggregated cell's source
# pixels then lie inside exactly one band, so banding cannot change a single
# aggregated value.
.hwsd_band_extents <- function(extent, target_res) {
  n_rows <- as.integer(round((extent$ymax - extent$ymin) / target_res))
  starts <- seq(0L, max(n_rows - 1L, 0L), by = .hwsd_band_rows())
  purrr::map(starts, function(start) {
    rows <- min(.hwsd_band_rows(), n_rows - start)
    terra::ext(
      extent$xmin,
      extent$xmax,
      extent$ymax - (start + rows) * target_res,
      extent$ymax - start * target_res
    )
  })
}

# Target rows per band. 32 keeps a global 0.5-degree pass near 2 GB; the value
# only trades peak memory against the number of passes, never the result.
.hwsd_band_rows <- function() {
  32L
}

# Classify and mean-aggregate one latitude band for every requested attribute,
# releasing its full-resolution intermediates before the next band allocates
# its own. `rcls` is a named list of reclassification matrices; the band is
# cropped once and reused for all of them, which is the whole point -- the crop
# is what reads the raster off disk.
.hwsd_band_values <- function(
  src,
  band,
  rcls,
  target_res,
  reduce = "mean",
  out_cols = names(rcls)
) {
  sub <- terra::crop(src, band)
  agg_factor <- .hwsd_agg_factor(target_res, terra::res(sub)[1])
  if (reduce == "counts") {
    out <- .hwsd_band_counts(sub, rcls[[1]], out_cols, agg_factor)
    n_cells <- terra::ncell(sub)
    rm(sub)
    .hwsd_release_band(n_cells)
    return(out)
  }
  same_keys <- length(rcls) == 1L ||
    all(vapply(
      rcls[-1L],
      \(m) identical(m[, 1L], rcls[[1L]][, 1L]),
      logical(1L)
    ))
  if (same_keys) {
    out <- .hwsd_band_means(sub, rcls, out_cols, agg_factor)
    n_cells <- terra::ncell(sub)
    rm(sub)
    .hwsd_release_band(n_cells)
    return(out)
  }
  parts <- purrr::imap(
    rcls,
    \(rcl, out_col) .hwsd_band_column(sub, rcl, out_col, agg_factor)
  )
  n_cells <- terra::ncell(sub)
  rm(sub)
  .hwsd_release_band(n_cells)
  purrr::reduce(parts, dplyr::inner_join, by = c("lon", "lat"))
}

# Collect the garbage a band's full-resolution intermediates left behind, but
# only when the band was large enough for that to matter. terra keeps a
# raster's pixels outside R's heap and frees them only when R finalises the
# SpatRaster, so an explicit full collection is what keeps a global pass near
# the peak `.hwsd_band_rows()` was chosen against. That collection costs the
# same ~0.3 s whatever the band's size -- it walks the whole session heap --
# so on a small band it buys nothing and only spends time: a 144-pixel test
# fixture paid ~4 s of collections per aggregation, one per texture class.
# Collecting or not never changes a value, only when memory is returned.
# `collect` is an argument only so a test can see whether it ran.
.hwsd_release_band <- function(n_cells, collect = \() gc(full = TRUE)) {
  if (n_cells >= .hwsd_release_min_cells()) {
    collect()
  }
  invisible(NULL)
}

# Native pixels at or above which a band's intermediates are collected
# explicitly. One million doubles is 8 MB per layer. A real 0.5-degree band of
# the global HWSD raster is 32 x 60 rows by 43,200 columns, 82.9 million
# pixels, so every band of a real pass is still collected, as before.
.hwsd_release_min_cells <- function() {
  1e6
}

.hwsd_make_key_lut <- function(keys, values) {
  use_lut <- length(keys) > 0L &&
    all(is.finite(keys)) &&
    all(keys == trunc(keys)) &&
    min(keys) >= 0 &&
    max(keys) <= 500000L
  if (!use_lut) {
    return(list(use_lut = FALSE, keys = keys, values = values))
  }
  lut <- rep.int(NA_integer_, as.integer(max(keys)) + 1L)
  lut[as.integer(keys) + 1L] <- as.integer(values)
  list(use_lut = TRUE, lut = lut, max_k = length(lut) - 1L)
}

.hwsd_lookup_keys <- function(vals, lut_info) {
  if (!lut_info$use_lut) {
    return(lut_info$values[match(vals, lut_info$keys)])
  }
  ok <- !is.na(vals) &
    vals >= 0 &
    vals <= lut_info$max_k &
    vals == trunc(vals)
  res <- rep.int(NA_integer_, length(vals))
  if (any(ok)) {
    res[ok] <- lut_info$lut[as.integer(vals[ok]) + 1L]
  }
  res
}

# Count, per aggregated cell, how many native HWSD pixels fall in each class
# in a single strip-by-strip pass over `sub`, avoiding per-class boolean
# rasters, repeated `terra::aggregate()` passes, and multi-way joins.
.hwsd_band_counts <- function(sub, rcl, out_cols, agg_factor) {
  nr <- terra::nrow(sub)
  nc <- terra::ncol(sub)
  tmpl <- terra::aggregate(terra::rast(sub), fact = agg_factor)
  coarse_nr <- terra::nrow(tmpl)
  coarse_nc <- terra::ncol(tmpl)
  xy <- terra::xyFromCell(tmpl, seq_len(terra::ncell(tmpl)))
  n_cls <- length(out_cols)
  lut_info <- .hwsd_make_key_lut(rcl[, 1L], as.integer(rcl[, 2L]))
  col_blk <- ((seq_len(nc) - 1L) %/% agg_factor) + 1L
  counts_mat <- matrix(0, nrow = coarse_nr * coarse_nc, ncol = n_cls)

  for (cr in seq_len(coarse_nr)) {
    r0 <- (cr - 1L) * agg_factor + 1L
    h <- min(agg_factor, nr - r0 + 1L)
    v <- terra::values(sub, row = r0, nrows = h, mat = FALSE)
    cls <- .hwsd_lookup_keys(v, lut_info)
    valid <- which(!is.na(cls) & cls >= 1L & cls <= n_cls)
    if (length(valid) > 0L) {
      cc <- col_blk[((valid - 1L) %% nc) + 1L]
      bins <- (cls[valid] - 1L) * coarse_nc + cc
      tab <- tabulate(bins, nbins = n_cls * coarse_nc)
      row_start <- (cr - 1L) * coarse_nc + 1L
      row_end <- cr * coarse_nc
      counts_mat[row_start:row_end, ] <- matrix(
        as.numeric(tab),
        nrow = coarse_nc,
        ncol = n_cls
      )
    }
  }

  keep <- which(rowSums(counts_mat) > 0)
  cols <- c(
    list(lon = round(xy[keep, 1L], 2), lat = round(xy[keep, 2L], 2)),
    stats::setNames(
      lapply(seq_len(n_cls), \(j) counts_mat[keep, j]),
      out_cols
    )
  )
  tibble::new_tibble(cols, nrow = length(keep))
}

# Mean-aggregate one or more map-unit attributes sharing the same `mu_global`
# key vector in a single strip-by-strip pass over `sub`, avoiding per-column
# full-resolution SpatRaster reclassifications and inner joins.
.hwsd_band_means <- function(sub, rcls, out_cols, agg_factor) {
  nr <- terra::nrow(sub)
  nc <- terra::ncol(sub)
  tmpl <- terra::aggregate(terra::rast(sub), fact = agg_factor)
  coarse_nr <- terra::nrow(tmpl)
  coarse_nc <- terra::ncol(tmpl)
  xy <- terra::xyFromCell(tmpl, seq_len(terra::ncell(tmpl)))
  n_cols <- length(rcls)
  keys <- rcls[[1L]][, 1L]
  lut_info <- .hwsd_make_key_lut(keys, seq_along(keys))
  val_cols <- lapply(rcls, \(m) as.numeric(m[, 2L]))
  col_blk <- ((seq_len(nc) - 1L) %/% agg_factor) + 1L
  res_mat <- matrix(NA_real_, nrow = coarse_nr * coarse_nc, ncol = n_cols)

  for (cr in seq_len(coarse_nr)) {
    r0 <- (cr - 1L) * agg_factor + 1L
    h <- min(agg_factor, nr - r0 + 1L)
    v <- terra::values(sub, row = r0, nrows = h, mat = FALSE)
    idx <- .hwsd_lookup_keys(v, lut_info)
    valid_mu <- which(!is.na(idx))
    if (length(valid_mu) == 0L) {
      next
    }
    cc_all <- col_blk[((valid_mu - 1L) %% nc) + 1L]
    idx_v <- idx[valid_mu]
    row_offset <- (cr - 1L) * coarse_nc
    for (j in seq_len(n_cols)) {
      vj <- val_cols[[j]][idx_v]
      okj <- which(!is.na(vj))
      if (length(okj) == 0L) {
        next
      }
      ccj <- cc_all[okj]
      cnt <- tabulate(ccj, nbins = coarse_nc)
      rs <- rowsum.default(vj[okj], ccj, reorder = TRUE)
      u_cc <- as.integer(rownames(rs))
      res_mat[row_offset + u_cc, j] <- round(as.vector(rs) / cnt[u_cc], 2)
    }
  }

  keep <- which(rowSums(is.na(res_mat)) == 0L)
  cols <- c(
    list(lon = round(xy[keep, 1L], 2), lat = round(xy[keep, 2L], 2)),
    stats::setNames(
      lapply(seq_len(n_cols), \(j) res_mat[keep, j]),
      out_cols
    )
  )
  tibble::new_tibble(cols, nrow = length(keep))
}

# One attribute of one already-cropped band, rounded exactly as the
# single-column reader rounded it so the join key and the values are
# unchanged.
.hwsd_band_column <- function(sub, rcl, out_col, agg_factor) {
  classified <- terra::classify(sub, rcl, others = NA)
  coarse <- terra::aggregate(
    classified,
    fact = agg_factor,
    fun = "mean",
    na.rm = TRUE
  )
  values <- terra::as.data.frame(coarse, xy = TRUE, na.rm = TRUE)
  names(values) <- c("lon", "lat", out_col)
  n_cells <- terra::ncell(classified)
  rm(classified, coarse)
  .hwsd_release_band(n_cells)
  values |>
    dplyr::mutate(
      lon = round(.data$lon, 2),
      lat = round(.data$lat, 2),
      "{out_col}" := round(.data[[out_col]], 2)
    )
}

# Gap-fill cells present in the target grid but missing from the aggregated
# HWSD grid, from the nearest available neighbour (inverse-distance-squared
# weighted mean of the `soil_ph` value column), searching outward in
# 0.5-degree rings up to `max_search` rings. `fallback` is the domain-neutral
# value used when no neighbour exists within the search window (pH 7.0 for the
# pH reader; a central-texture reference for each hydraulic property), and
# `label` names the quantity in the progress message so the shared helper does
# not mislabel a hydraulic gap-fill as a pH one.
.gapfill_soil <- function(
  soil_grid,
  country_grid,
  max_search = 100L,
  fallback = 7.0,
  label = "soil pH"
) {
  soil_tbl <- tibble::as_tibble(soil_grid)
  attr(soil_tbl, ".internal.selfref") <- NULL
  missing <- .hwsd_missing_cells(country_grid, soil_tbl)
  if (nrow(missing) == 0L) {
    return(whep_carry_access(soil_tbl, soil_grid, country_grid))
  }
  cli::cli_alert_info("Gap-filling {nrow(missing)} {label} cells...")
  vals <- .fill_soil_cells_multi(
    missing$lon,
    missing$lat,
    soil_tbl$lon,
    soil_tbl$lat,
    list(soil_ph = soil_tbl$soil_ph),
    max_search = max_search,
    fallbacks = c(soil_ph = fallback)
  )$soil_ph
  out <- dplyr::bind_rows(
    soil_tbl,
    tibble::new_tibble(
      list(lon = missing$lon, lat = missing$lat, soil_ph = vals),
      nrow = nrow(missing)
    )
  )
  whep_carry_access(out, soil_grid, country_grid)
}

.fill_soil_cells_multi <- function(
  m_lon,
  m_lat,
  s_lon,
  s_lat,
  val_list,
  max_search,
  fallbacks
) {
  if (
    !is.numeric(max_search) ||
      length(max_search) != 1L ||
      !is.finite(max_search)
  ) {
    cli::cli_abort(
      "{.arg max_search} must be a single finite number."
    )
  }
  n_miss <- length(m_lon)
  col_names <- names(val_list)
  out <- lapply(col_names, function(nm) {
    rep(as.numeric(fallbacks[[nm]]), n_miss)
  })
  names(out) <- col_names
  valid <- is.finite(s_lon) & is.finite(s_lat)
  if (!any(valid) || n_miss == 0L || max_search < 1L) {
    return(out)
  }
  if (!all(valid)) {
    s_lon <- s_lon[valid]
    s_lat <- s_lat[valid]
    val_list <- lapply(val_list, function(v) v[valid])
  }
  m_idx <- which(is.finite(m_lon) & is.finite(m_lat))
  if (length(m_idx) == 0L) {
    return(out)
  }
  all_fin <- all(vapply(val_list, \(v) all(is.finite(v)), logical(1L)))
  if (!all_fin) {
    for (nm in col_names) {
      ok_v <- is.finite(val_list[[nm]])
      if (any(ok_v)) {
        sub <- .fill_soil_cells_multi(
          m_lon,
          m_lat,
          s_lon[ok_v],
          s_lat[ok_v],
          stats::setNames(list(val_list[[nm]][ok_v]), nm),
          max_search = max_search,
          fallbacks = fallbacks[nm]
        )
        out[[nm]] <- sub[[nm]]
      }
    }
    return(out)
  }

  # Vectorized ring lookup on exact 0.5-degree lattices (O(1) per coastal cell
  # instead of scanning every known cell in an R loop). Falls back to exact
  # scan for off-grid coordinates, duplicate source coordinates, or ultra-far
  # cells beyond the ring search cap.
  lat_res <- .fill_soil_cells_lattice(
    m_lon,
    m_lat,
    m_idx,
    s_lon,
    s_lat,
    val_list,
    max_search,
    out
  )
  if (!is.null(lat_res)) {
    out <- lat_res$out
    if (length(lat_res$remaining) == 0L) {
      return(out)
    }
    m_idx <- lat_res$remaining
  }

  .fill_soil_cells_scan(
    m_lon,
    m_lat,
    m_idx,
    s_lon,
    s_lat,
    val_list,
    max_search,
    out
  )
}

.fill_soil_cells_lattice <- function(
  m_lon,
  m_lat,
  m_idx,
  s_lon,
  s_lat,
  val_list,
  max_search,
  out
) {
  lon0 <- min(min(s_lon), min(m_lon[m_idx]))
  lat0 <- min(min(s_lat), min(m_lat[m_idx]))
  sx <- round((s_lon - lon0) * 2)
  sy <- round((s_lat - lat0) * 2)
  mx <- round((m_lon[m_idx] - lon0) * 2)
  my <- round((m_lat[m_idx] - lat0) * 2)

  exact_grid <- all((s_lon - lon0) == sx * 0.5) &&
    all((s_lat - lat0) == sy * 0.5) &&
    all((m_lon[m_idx] - lon0) == mx * 0.5) &&
    all((m_lat[m_idx] - lat0) == my * 0.5)
  if (!exact_grid) {
    return(NULL)
  }
  nx <- as.integer(max(max(sx), max(mx))) + 1L
  ny <- as.integer(max(max(sy), max(my))) + 1L
  if (as.double(nx) * as.double(ny) > 500000) {
    return(NULL)
  }
  s_pos <- as.integer(sy) * nx + as.integer(sx) + 1L
  if (anyDuplicated(s_pos) > 0L) {
    return(NULL)
  }
  grid_idx <- integer(nx * ny)
  grid_idx[s_pos] <- seq_along(s_pos)

  n_cols <- length(val_list)
  max_ring <- as.integer(min(max_search, 12))
  rem <- seq_along(m_idx)
  mx_int <- as.integer(mx)
  my_int <- as.integer(my)

  for (r in seq_len(max_ring)) {
    offs <- .hwsd_ring_offsets(r)
    dx_o <- offs$dx
    dy_o <- offs$dy
    w_o <- offs$w
    n_rem <- length(rem)
    w_sum <- numeric(n_rem)
    num_list <- lapply(seq_len(n_cols), \(k) numeric(n_rem))
    hit_mat <- matrix(0L, nrow = n_rem, ncol = length(dx_o))
    mx_r <- mx_int[rem]
    my_r <- my_int[rem]

    for (o in seq_along(dx_o)) {
      tx <- mx_r + dx_o[[o]]
      ty <- my_r + dy_o[[o]]
      in_b <- which(tx >= 0L & tx < nx & ty >= 0L & ty < ny)
      if (length(in_b) == 0L) {
        next
      }
      src_i <- grid_idx[ty[in_b] * nx + tx[in_b] + 1L]
      hit <- which(src_i > 0L)
      if (length(hit) == 0L) {
        next
      }
      loc <- in_b[hit]
      s_hit <- src_i[hit]
      wo <- w_o[[o]]
      hit_mat[loc, o] <- s_hit
      w_sum[loc] <- w_sum[loc] + wo
      for (k in seq_len(n_cols)) {
        num_list[[k]][loc] <- num_list[[k]][loc] + val_list[[k]][s_hit] * wo
      }
    }

    solved <- which(w_sum > 0)
    if (length(solved) > 0L) {
      dest <- m_idx[rem[solved]]
      near_tie <- logical(length(solved))
      for (k in seq_len(n_cols)) {
        raw_k <- num_list[[k]][solved] / w_sum[solved]
        out[[k]][dest] <- round(raw_k, 2)
        near_tie <- near_tie |
          (is.finite(raw_k) &
            abs((raw_k * 100 - 0.5) - round(raw_k * 100 - 0.5)) < 1e-10)
      }
      # Recompute exact index-order sums for any cell landing near a .xx5
      # rounding boundary so floating-point summation order stays bit-exact.
      for (tp in which(near_tie)) {
        s_row <- hit_mat[solved[[tp]], ]
        s_idx <- sort.int(s_row[s_row > 0L])
        di <- dest[[tp]]
        dx_t <- s_lon[s_idx] - m_lon[[di]]
        dy_t <- s_lat[s_idx] - m_lat[[di]]
        d_t <- pmax(sqrt(dx_t^2 + dy_t^2), 0.01)
        w_t <- 1 / (d_t * d_t)
        ws_t <- sum(w_t)
        for (k in seq_len(n_cols)) {
          out[[k]][[di]] <- round(sum(val_list[[k]][s_idx] * w_t) / ws_t, 2)
        }
      }
      rem <- rem[-solved]
      if (length(rem) == 0L) {
        break
      }
    }
  }

  remaining <- if (length(rem) > 0L && max_search > max_ring) {
    m_idx[rem]
  } else {
    integer(0L)
  }
  list(out = out, remaining = remaining)
}

.hwsd_ring_offsets <- function(r) {
  if (r == 1L) {
    dx <- rep(-1L:1L, times = 3L)
    dy <- rep(-1L:1L, each = 3L)
  } else {
    span <- (-r):r
    side <- (-(r - 1L)):(r - 1L)
    dx <- c(span, span, rep.int(-r, length(side)), rep.int(r, length(side)))
    dy <- c(
      rep.int(-r, length(span)),
      rep.int(r, length(span)),
      side,
      side
    )
  }
  d <- pmax(sqrt((dx * 0.5)^2 + (dy * 0.5)^2), 0.01)
  list(dx = dx, dy = dy, w = 1 / (d * d))
}

.fill_soil_cells_scan <- function(
  m_lon,
  m_lat,
  m_idx,
  s_lon,
  s_lat,
  val_list,
  max_search,
  out
) {
  n_cols <- length(val_list)
  max_dist <- as.numeric(max_search) * 0.5
  for (i in m_idx) {
    lon_i <- m_lon[[i]]
    lat_i <- m_lat[[i]]
    dx <- s_lon - lon_i
    dy <- s_lat - lat_i
    cheb <- pmax(abs(dx), abs(dy))
    min_c <- min(cheb)
    if (min_c > max_dist) {
      next
    }
    r <- max(1, ceiling(min_c * 2))
    if (r > 1 && min_c <= (r - 1) * 0.5) {
      r <- r - 1
    } else if (min_c > r * 0.5) {
      r <- r + 1
    }
    if (r > max_search) {
      next
    }
    idx <- which(cheb <= r * 0.5)
    d <- pmax(sqrt(dx[idx]^2 + dy[idx]^2), 0.01)
    w <- 1 / (d * d)
    w_sum <- sum(w)
    for (k in seq_len(n_cols)) {
      out[[k]][[i]] <- round(sum(val_list[[k]][idx] * w) / w_sum, 2)
    }
  }
  out
}

# Toy fixture for a runnable example (one cell).
.example_soil_ph <- function() {
  tibble::tribble(
    ~lon, ~lat, ~soil_ph,
    -0.25, -0.25, 6.8
  )
}

# Toy fixture for a runnable example (one cell, a mid-range mineral soil).
.example_hwsd_topsoil_soc <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~soc_obs_mgc_ha, ~method_soc_obs,
    -0.25, -0.25, 41.6,            "measured"
  )
}
# Toy fixture for a runnable example (one cell, a mid-range mineral soil:
# bulk 1.3 g/cm3 over 30 cm with no gravel, and the carbon stock of the
# read_hwsd_topsoil_soc() fixture).
.example_hwsd_topsoil_mass <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~soil_mass_mg_ha, ~soc_obs_mgc_ha, ~method_soil_mass,
    -0.25, -0.25, 3900,             41.6,            "measured"
  )
}

# Toy fixture for a runnable example (one cell, a well drained soil).
.example_soil_drainage <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~soil_drainage_class, ~method_soil_drainage,
    -0.25, -0.25, "well_drained",       "hwsd_v1.2_drainage_code"
  )
}

# Toy fixture for a runnable example (one cell, a medium textured soil).
.example_soil_texture_fao <- function() {
  tibble::tribble(
    ~lon,  ~lat,  ~soil_texture_fao, ~method_soil_texture_fao,
    -0.25, -0.25, "medium",          "hwsd_v1.2_fao3_clay_sand"
  )
}

# Toy fixture for a runnable example (one cell, loam-class hydraulics).
.example_soil_hydraulic <- function() {
  tibble::tribble(
    ~lon, ~lat, ~t_field, ~t_wilt, ~porosity,
    -0.25, -0.25, 0.29, 0.14, 0.43
  )
}
