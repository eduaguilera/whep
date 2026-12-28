# Hand-built fixtures keep the arithmetic checkable by inspection.

# Most tests below were written against the static crop-pattern weights and
# exercise mechanics both weight methods share (renormalisation, reallocation,
# mass closure), so they pin that method explicitly. The "spatialized" method
# has its own tests at the end of the file (whep#1002).
.sci_static <- function(...) {
  whep::build_soil_carbon_inputs(
    ...,
    method_crop_weights = "static",
    method_manure_placement = "crop_area"
  )
}

# The fixtures here supply a national manure stream, which only the crop-area
# placement grids; the livestock placement needs a cell-keyed one and has its
# own tests in test_soil_carbon_manure_cells.R (whep#1307).
.sci_crop_area_build <- function(...) {
  whep::build_soil_carbon_inputs(..., method_manure_placement = "crop_area")
}

.sci_npp_fixture <- function() {
  # Two crops in one polity, one year. Carbon masses in tonnes C. residue_c_t
  # is the GROSS residue carbon; residue_soil_c_t is the soil-returned fraction
  # (here 40% removed for feed/fuel/burning) and is the value the soil-carbon
  # input must use. weed_npp_c_t is the combined AG + BG weed carbon.
  tibble::tribble(
    ~area_code, ~item_prod_code, ~year,
    ~residue_c_t, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t,
    1L, "15", 2020L, 100, 60, 40, 10,
    1L, "27", 2020L, 50, 30, 10, 5
  )
}

.sci_manure_fixture <- function() {
  # build_livestock_nutrient_flows()$applied shape. applied_c is tonnes C.
  # Cropland rows carry a crop name that maps to item_prod_code via the lookup.
  tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~applied_c,
    2020L, "1", NA, "Cropland", "15", 20,
    2020L, "1", NA, "Cropland", "27", 10
  )
}

.sci_grid_fixture <- function() {
  # Country grid: two cells, both fully in polity 1.
  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 0.25, 1L, 1,
    0.75, 0.25, 1L, 1
  )
  # Crop patterns carry the per-cell harvested area (ha) of each crop.
  # Crop 15: 30 ha in cell A, 10 ha in cell B (total 40).
  # Crop 27: 5 ha in cell A, 15 ha in cell B (total 20).
  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction, ~crop_area_ha,
    0.25, 0.25, "15", 0.75, 30,
    0.75, 0.25, "15", 0.25, 10,
    0.25, 0.25, "27", 0.25, 5,
    0.75, 0.25, "27", 0.75, 15
  )
  list(country_grid = country_grid, crop_patterns = crop_patterns)
}

# The layer the default `method_unspatialized = "fodder_pattern"` reads
# (whep#1118). It carries only alfalfa (641), which no fixture crop is, so it
# keeps these tests offline without moving any of the numbers they check;
# test_soil_carbon_fodder.R tests the layer itself.
.sci_fodder_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
    0.25, 0.25, "641", 5
  )
}

.sci_fixture_data <- function() {
  grid <- .sci_grid_fixture()
  list(
    npp = .sci_npp_fixture(),
    manure = .sci_manure_fixture(),
    country_grid = grid$country_grid,
    crop_patterns = grid$crop_patterns,
    fodder_patterns = .sci_fodder_fixture(),
    residue_humification = whep::residue_humification
  )
}

test_that("polity output has the documented schema and keys", {
  out <- .sci_static(
    resolution = "polity",
    data = .sci_fixture_data()
  )
  expected <- c(
    "polity_code",
    "item_prod_code",
    "year",
    "residue_c_mgc_ha_yr",
    "root_c_mgc_ha_yr",
    "weed_c_mgc_ha_yr",
    "manure_c_mgc_ha_yr",
    "total_c_input_mgc_ha_yr",
    "humified_fraction",
    "method_c_input"
  )
  testthat::expect_true(all(expected %in% names(out)))
  testthat::expect_false(rlang::has_name(out, "lon"))
  # One row per (area_code, item_prod_code, year).
  testthat::expect_equal(nrow(out), 2L)
  testthat::expect_setequal(out$item_prod_code, c("15", "27"))
  testthat::expect_true(all(out$method_c_input == "humified_weighted"))
})

test_that("grid output is keyed by cell x crop x year", {
  out <- .sci_static(
    resolution = "grid",
    data = .sci_fixture_data()
  )
  testthat::expect_true(all(c("lon", "lat", "polity_code") %in% names(out)))
  # 2 cells x 2 crops = 4 rows.
  testthat::expect_equal(nrow(out), 4L)
})

test_that("total C input equals residue + root + weed + manure (mass closure)", {
  out <- .sci_static(
    resolution = "grid",
    data = .sci_fixture_data()
  )
  testthat::expect_equal(
    out$total_c_input_mgc_ha_yr,
    out$residue_c_mgc_ha_yr +
      out$root_c_mgc_ha_yr +
      out$weed_c_mgc_ha_yr +
      out$manure_c_mgc_ha_yr
  )
})

test_that("polity per-ha equals total C mass over total crop area", {
  out <- .sci_static(
    resolution = "polity",
    data = .sci_fixture_data()
  )
  # Crop 15: residue-soil 60 + root 40 + weed 10 + manure 20 = 130 over 40 ha.
  # The residue term uses residue_soil_c_t (60), NOT gross residue_c_t (100).
  crop15 <- out[out$item_prod_code == "15", ]
  testthat::expect_equal(crop15$total_c_input_mgc_ha_yr, 130 / 40)
  testthat::expect_equal(crop15$residue_c_mgc_ha_yr, 60 / 40)
  testthat::expect_equal(crop15$root_c_mgc_ha_yr, 40 / 40)
  testthat::expect_equal(crop15$weed_c_mgc_ha_yr, 10 / 40)
  testthat::expect_equal(crop15$manure_c_mgc_ha_yr, 20 / 40)
})

test_that("humified_fraction is the C-weighted mean of components", {
  out <- .sci_static(
    resolution = "polity",
    data = .sci_fixture_data()
  )
  hum <- whep::residue_humification
  h_res <- hum$humified_fraction[hum$input_type == "crop_residue"]
  h_root <- hum$humified_fraction[hum$input_type == "root"]
  h_weed <- hum$humified_fraction[hum$input_type == "weed"]
  h_man <- hum$humified_fraction[hum$input_type == "manure"]
  # Crop 15: residue-soil 60, root 40, weed 10, manure 20 (Mg C). C-weighted.
  expected15 <- (60 * h_res + 40 * h_root + 10 * h_weed + 20 * h_man) /
    (60 + 40 + 10 + 20)
  crop15 <- out[out$item_prod_code == "15", ]
  testthat::expect_equal(crop15$humified_fraction, expected15)
})

test_that("grid to polity aggregation conserves total C mass", {
  grid <- .sci_static(
    resolution = "grid",
    data = .sci_fixture_data()
  )
  polity <- .sci_static(
    resolution = "polity",
    data = .sci_fixture_data()
  )
  # Recover per-cell C mass = per-ha x crop area, sum over cells per crop.
  # The area is rebuilt from the crop patterns on purpose, independently of
  # the crop_area_ha the layer itself now carries.
  cp <- .sci_grid_fixture()$crop_patterns
  # The area comes from the fixture's own crop patterns, not from the column
  # the layer carries, so the check stays independent of what it returns.
  grid_mass <- grid |>
    dplyr::select(-"crop_area_ha") |>
    dplyr::left_join(
      dplyr::select(cp, lon, lat, item_prod_code, crop_area_ha),
      by = c("lon", "lat", "item_prod_code")
    ) |>
    dplyr::summarise(
      mass = sum(total_c_input_mgc_ha_yr * crop_area_ha),
      .by = c("polity_code", "item_prod_code", "year")
    )
  # Compare by recomputing polity mass = per-ha x polity area.
  area_tot <- cp |>
    dplyr::summarise(area = sum(crop_area_ha), .by = "item_prod_code")
  polity_mass <- polity |>
    dplyr::left_join(area_tot, by = "item_prod_code") |>
    dplyr::transmute(
      polity_code,
      item_prod_code,
      year,
      mass = total_c_input_mgc_ha_yr * area
    )
  joined <- dplyr::inner_join(
    grid_mass,
    polity_mass,
    by = c("polity_code", "item_prod_code", "year"),
    suffix = c("_grid", "_polity")
  )
  testthat::expect_equal(joined$mass_grid, joined$mass_polity)
})

test_that("residue C uses residue_soil_c_t, not gross residue_c_t", {
  # 50% straw removal: gross residue_c_t = 100, residue_soil_c_t = 50. The soil
  # input must count 50, so residue_c_mgc_ha_yr = 50 / 40 ha = 1.25, NOT 2.5.
  npp <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year,
    ~residue_c_t, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t,
    1L, "15", 2020L, 100, 50, 0, 0
  )
  manure <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~applied_c,
    2020L, "1", NA, "Cropland", "15", 0
  )
  grid <- .sci_grid_fixture()
  data <- list(
    npp = npp,
    manure = manure,
    country_grid = grid$country_grid,
    crop_patterns = grid$crop_patterns,
    fodder_patterns = .sci_fodder_fixture(),
    residue_humification = whep::residue_humification
  )
  out <- suppressWarnings(.sci_static(resolution = "polity", data = data))
  crop15 <- out[out$item_prod_code == "15", ]
  testthat::expect_equal(crop15$residue_c_mgc_ha_yr, 50 / 40)
})

test_that("manure territory as an iso3c resolves instead of dropping to NA", {
  esp_code <- whep:::.iso3c_to_area_code("ESP")
  npp <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year,
    ~residue_c_t, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t,
    esp_code, "15", 2020L, 100, 60, 40, 10
  )
  manure <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~applied_c,
    2020L, "ESP", NA, "Cropland", "15", 20
  )
  country_grid <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~cell_area_frac,
    0.25, 0.25, esp_code, 1
  )
  crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction, ~crop_area_ha,
    0.25, 0.25, "15", 1.0, 40
  )
  data <- list(
    npp = npp,
    manure = manure,
    country_grid = country_grid,
    crop_patterns = crop_patterns,
    fodder_patterns = .sci_fodder_fixture(),
    residue_humification = whep::residue_humification
  )
  # The iso3c form is a deprecated bridge (#463), so resolving it warns; this
  # test is about it still resolving rather than dropping to NA.
  testthat::expect_warning(
    out <- .sci_static(resolution = "polity", data = data),
    "deprecated"
  )
  # 20 t manure C over 40 ha = 0.5, not 0 (which a silent as.integer NA drop
  # would give).
  testthat::expect_equal(out$manure_c_mgc_ha_yr, 20 / 40)
})

test_that("manure territory that is neither area_code nor iso3c aborts", {
  data <- .sci_fixture_data()
  data$manure$territory <- "not_a_place"
  testthat::expect_error(
    .sci_static(resolution = "polity", data = data),
    "Could not resolve"
  )
})

test_that("manure crop names resolve case-insensitively to item_prod_code", {
  manure <- .sci_manure_fixture()
  manure$crop[1] <- "wHeAt"

  out <- whep:::.sci_manure_components(manure)

  wheat <- out[out$item_prod_code == "15", ]
  testthat::expect_equal(nrow(wheat), 1L)
  testthat::expect_equal(wheat$c_mass_mg, 20)
  # The other row proves existing item_prod_code strings remain valid.
  testthat::expect_setequal(out$item_prod_code, c("15", "27"))
})

test_that("unknown manure crop names abort instead of losing carbon", {
  manure <- .sci_manure_fixture()[1, ]
  manure$crop <- "not_a_known_crop"

  testthat::expect_error(
    whep:::.sci_manure_components(manure),
    "Could not resolve manure"
  )
})

test_that("npp missing residue_soil_c_t or weed_npp_c_t aborts", {
  data <- .sci_fixture_data()
  data$npp <- dplyr::select(data$npp, -"residue_soil_c_t")
  testthat::expect_error(
    .sci_static(resolution = "polity", data = data),
    "residue_soil_c_t"
  )
})

test_that("a crop with no crop-pattern cells warns and is not silent", {
  # Crop 27 has NPP carbon but is absent from crop_patterns (no cells): under
  # method_unspatialized = "drop" its carbon leaves the grid, and must not do
  # so silently.
  data <- .sci_fixture_data()
  data$crop_patterns <- dplyr::filter(
    data$crop_patterns,
    .data$item_prod_code == "15"
  )
  testthat::expect_warning(
    out <- .sci_static(
      resolution = "polity",
      data = data,
      method_unspatialized = "drop"
    ),
    "no crop-pattern cells"
  )
  testthat::expect_setequal(out$item_prod_code, "15")
})

test_that("a crop with zero-only pattern area warns instead of producing NaN", {
  data <- .sci_fixture_data()
  data$crop_patterns <- data$crop_patterns |>
    dplyr::mutate(
      crop_area_ha = dplyr::if_else(
        .data$item_prod_code == "27",
        0,
        .data$crop_area_ha
      )
    )

  testthat::expect_warning(
    out <- .sci_static(
      resolution = "polity",
      data = data,
      method_unspatialized = "drop"
    ),
    "no crop-pattern cells"
  )
  testthat::expect_setequal(out$item_prod_code, "15")
  testthat::expect_true(all(is.finite(out$total_c_input_mgc_ha_yr)))
})

test_that("example = TRUE returns the documented schema", {
  out <- whep::build_soil_carbon_inputs(example = TRUE)
  expected <- c(
    "lon",
    "lat",
    "polity_code",
    "item_prod_code",
    "year",
    "residue_c_mgc_ha_yr",
    "root_c_mgc_ha_yr",
    "weed_c_mgc_ha_yr",
    "manure_c_mgc_ha_yr",
    "total_c_input_mgc_ha_yr",
    "humified_fraction",
    "method_c_input"
  )
  testthat::expect_true(all(expected %in% names(out)))
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_gt(nrow(out), 0L)
})

# -- FAOSTAT harvested-area renormalization (issue #357) ----------------------

# The spatialized crop area undershoots the FAOSTAT national area: crop 15 has
# 40 spatialized ha but 100 FAOSTAT ha, crop 27 has 20 spatialized ha but 50
# FAOSTAT ha. Without renormalization the per-ha density inflates (mass / 40
# instead of mass / 100). harvested_area carries the FAOSTAT truth.
.sci_harvested_area_fixture <- function() {
  tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~faostat_area_ha,
    1L, "15", 2020L, 100,
    1L, "27", 2020L, 50
  )
}

.sci_fixture_data_with_area <- function() {
  data <- .sci_fixture_data()
  data$harvested_area <- .sci_harvested_area_fixture()
  data
}

test_that("per-ha equals national density (mass / FAOSTAT area), not inflated", {
  # Crop 15 carbon mass = residue-soil 60 + root 40 + weed 10 + manure 20 = 130.
  # Old (inflated) per-ha = 130 / 40 spatialized ha = 3.25. National density is
  # 130 / 100 FAOSTAT ha = 1.3, which the renormalization must now produce.
  out <- .sci_static(
    resolution = "polity",
    data = .sci_fixture_data_with_area()
  )
  crop15 <- out[out$item_prod_code == "15", ]
  testthat::expect_equal(crop15$total_c_input_mgc_ha_yr, 130 / 100)
  testthat::expect_equal(crop15$residue_c_mgc_ha_yr, 60 / 100)
  testthat::expect_equal(crop15$manure_c_mgc_ha_yr, 20 / 100)
  # Crop 27 mass = 30 + 10 + 5 + 10 = 55 over 50 FAOSTAT ha = 1.1.
  crop27 <- out[out$item_prod_code == "27", ]
  testthat::expect_equal(crop27$total_c_input_mgc_ha_yr, 55 / 50)
})

test_that("renormalized grid density is uniform across a polity's cells", {
  out <- .sci_static(
    resolution = "grid",
    data = .sci_fixture_data_with_area()
  )
  # per-ha = polity mass / FAOSTAT area is the national density, so every cell
  # of a given crop carries the same value regardless of its spatial weight.
  crop15 <- out[out$item_prod_code == "15", ]
  testthat::expect_equal(
    length(unique(round(crop15$total_c_input_mgc_ha_yr, 10))),
    1L
  )
  testthat::expect_true(all(
    abs(crop15$total_c_input_mgc_ha_yr - 130 / 100) < 1e-9
  ))
})

test_that("renormalization conserves the national carbon mass on the grid", {
  grid <- .sci_static(
    resolution = "grid",
    data = .sci_fixture_data_with_area()
  )
  # Scaled cell area = area_weight * FAOSTAT area; sum(per_ha * scaled_area)
  # over a polity's cells must equal the polity carbon mass.
  cp <- .sci_grid_fixture()$crop_patterns
  spatial_tot <- cp |>
    dplyr::summarise(spatial = sum(crop_area_ha), .by = "item_prod_code")
  faostat <- .sci_harvested_area_fixture() |>
    dplyr::select("item_prod_code", "faostat_area_ha")
  scaled <- grid |>
    dplyr::rename(layer_area = "crop_area_ha") |>
    dplyr::left_join(
      dplyr::select(cp, lon, lat, item_prod_code, crop_area_ha),
      by = c("lon", "lat", "item_prod_code")
    ) |>
    dplyr::left_join(spatial_tot, by = "item_prod_code") |>
    dplyr::left_join(faostat, by = "item_prod_code") |>
    dplyr::mutate(
      scaled_area = crop_area_ha / spatial * faostat_area_ha
    )
  # The layer's own crop_area_ha IS that renormalised area: the basis the
  # densities were computed on, exposed for the class collapse to reuse.
  testthat::expect_equal(scaled$layer_area, scaled$scaled_area)
  recovered <- scaled |>
    dplyr::summarise(
      mass = sum(total_c_input_mgc_ha_yr * scaled_area),
      .by = "item_prod_code"
    )
  # Crop 15 mass 130, crop 27 mass 55 (residue-soil + root + weed + manure).
  expected <- tibble::tibble(
    item_prod_code = c("15", "27"),
    mass = c(130, 55)
  )
  joined <- dplyr::inner_join(
    recovered,
    expected,
    by = "item_prod_code",
    suffix = c("_out", "_exp")
  )
  testthat::expect_equal(joined$mass_out, joined$mass_exp)
})

test_that("harvested_area is ignored for groups with no FAOSTAT area", {
  # Crop 27 has no FAOSTAT row: it keeps the spatialized-area density (55 / 20),
  # while crop 15 renormalizes to 130 / 100.
  data <- .sci_fixture_data()
  data$harvested_area <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~faostat_area_ha,
    1L, "15", 2020L, 100
  )
  out <- .sci_static(resolution = "polity", data = data)
  crop15 <- out[out$item_prod_code == "15", ]
  crop27 <- out[out$item_prod_code == "27", ]
  testthat::expect_equal(crop15$total_c_input_mgc_ha_yr, 130 / 100)
  testthat::expect_equal(crop27$total_c_input_mgc_ha_yr, 55 / 20)
})

test_that(".sci_harvested_area keeps crop ha rows and drops grass/livestock", {
  production <- tibble::tribble(
    ~area_code, ~item_prod_code, ~item_cbs_code, ~live_anim_code,
    ~year, ~unit, ~value,
    203L, 15, 2511L, NA, 2000L, "tonnes", 100,
    203L, 15, 2511L, NA, 2000L, "ha", 40,
    203L, 27, 2807L, NA, 2000L, "ha", 20,
    203L, 866, 2731L, 866L, 2000L, "heads", 5,
    203L, 3000, 3000L, NA, 2000L, "ha", 999
  )
  out <- whep:::.sci_harvested_area(production)
  testthat::expect_setequal(
    names(out),
    c("polity_code", "item_prod_code", "year", "faostat_area_ha")
  )
  testthat::expect_setequal(out$item_prod_code, c("15", "27"))
  crop15 <- out[out$item_prod_code == "15", ]
  testthat::expect_equal(crop15$faostat_area_ha, 40)
})

# -- Default input readers (wiring) -------------------------------------------

# A minimal get_primary_production()-shaped table: two crops (production +
# harvested area), one livestock row and one grassland row that must be dropped.
.sci_primary_prod_fixture <- function() {
  tibble::tribble(
    ~area_code, ~item_prod_code, ~item_cbs_code, ~live_anim_code,
    ~year, ~unit, ~value,
    203L, 15, 2511L, NA, 2000L, "tonnes", 100,
    203L, 15, 2511L, NA, 2000L, "ha", 40,
    203L, 27, 2807L, NA, 2000L, "tonnes", 50,
    203L, 27, 2807L, NA, 2000L, "ha", 20,
    203L, 866, 2731L, 866L, 2000L, "tonnes", 999,
    203L, 3000, 3000L, NA, 2000L, "ha", 999
  )
}

test_that(".sci_crop_prod_wide aborts, classed, when no crop rows exist", {
  no_crops <- .sci_primary_prod_fixture() |>
    dplyr::filter(.data$item_prod_code %in% c(866, 3000))
  testthat::expect_error(
    whep:::.sci_crop_prod_wide(no_crops, years = 1931:1942),
    class = "whep_sci_no_crop_production"
  )
  testthat::expect_error(
    whep:::.sci_crop_prod_wide(no_crops[0, ]),
    class = "whep_sci_no_crop_production"
  )
  # Rows with a unit but zero crop rows after filtering must not slip through.
  testthat::expect_no_error(
    whep:::.sci_crop_prod_wide(.sci_primary_prod_fixture())
  )
})

test_that(".sci_npp_from_primary_prod runs the crop chain to soil carbon", {
  out <- suppressWarnings(
    whep:::.sci_npp_from_primary_prod(.sci_primary_prod_fixture())
  )
  testthat::expect_setequal(
    names(out),
    c(
      "polity_code",
      "item_prod_code",
      "year",
      "residue_soil_c_t",
      "root_c_t",
      "weed_npp_c_t",
      "residue_soil_n_t",
      "root_n_t"
    )
  )
  # Only the two crops survive (livestock and grassland dropped).
  testthat::expect_setequal(out$item_prod_code, c("15", "27"))
  # The crop chain returns no weed carbon (weeds need the components step).
  testthat::expect_true(all(out$weed_npp_c_t == 0))
  # Soil-returned residue and root carbon are positive for a real crop.
  wheat <- out[out$item_prod_code == "15", ]
  testthat::expect_gt(wheat$residue_soil_c_t, 0)
  testthat::expect_gt(wheat$root_c_t, 0)
  # And their NITROGEN travels with them, which is what lets `input_cn` be the
  # ratio of the whole input rather than of the manure alone.
  testthat::expect_gt(wheat$residue_soil_n_t, 0)
  testthat::expect_gt(wheat$root_n_t, 0)
  # A plausible residue stoichiometry rather than merely non-zero.
  testthat::expect_gt(wheat$residue_soil_c_t / wheat$residue_soil_n_t, 20)
  testthat::expect_lt(wheat$residue_soil_c_t / wheat$residue_soil_n_t, 200)
})

test_that(".sci_combine_crop_patterns scales harvest_fraction by cropland", {
  patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 0.25, "15", 0.6,
    0.25, 0.25, "27", 0.4,
    0.75, 0.25, "15", 1.0
  )
  cropland <- tibble::tribble(
    ~lon, ~lat, ~year, ~cropland_ha,
    0.25, 0.25, 2000L, 100,
    0.25, 0.25, 2001L, 200,
    0.75, 0.25, 2000L, 50
  )
  out <- whep:::.sci_combine_crop_patterns(patterns, cropland)
  testthat::expect_setequal(
    names(out),
    c("lon", "lat", "item_prod_code", "crop_area_ha")
  )
  # Cell (0.25, 0.25) mean cropland = 150: crop 15 = 90, crop 27 = 60.
  wheat_a <- out[out$lon == 0.25 & out$item_prod_code == "15", ]
  testthat::expect_equal(wheat_a$crop_area_ha, 90)
  rice_a <- out[out$lon == 0.25 & out$item_prod_code == "27", ]
  testthat::expect_equal(rice_a$crop_area_ha, 60)
  # Cell (0.75, 0.25) cropland 50: crop 15 = 50.
  wheat_b <- out[out$lon == 0.75, ]
  testthat::expect_equal(wheat_b$crop_area_ha, 50)
})

test_that(".sci_manure_crop_layer emits the manure-engine crops contract", {
  # Production-shaped fixture: two crops (ha rows), one livestock and one
  # grassland row that must be dropped, in polity 203.
  production <- tibble::tribble(
    ~polity_code, ~item_prod_code, ~item_cbs_code, ~live_anim_code,
    ~year, ~unit, ~value,
    "ESP-1800-2025", 15, 2511L, NA, 2000L, "ha", 40,
    "ESP-1800-2025", 15, 2511L, NA, 2000L, "tonnes", 100,
    "ESP-1800-2025", 27, 2807L, NA, 2000L, "ha", 20,
    "ESP-1800-2025", 866, 2731L, 866L, 2000L, "heads", 5,
    "ESP-1800-2025", 3000, 3000L, NA, 2000L, "ha", 999
  )
  out <- whep:::.sci_manure_crop_layer(production)
  testthat::expect_setequal(
    names(out),
    c(
      "year",
      "territory",
      "sub_territory",
      "crop",
      "manure_n_receptivity",
      "crop_area_ha"
    )
  )
  # Only the two crops survive (livestock and grassland dropped).
  testthat::expect_setequal(out$crop, c("15", "27"))
  # territory is the polity_code, crop the item_prod_code string.
  testthat::expect_true(all(out$territory == "ESP-1800-2025"))
  testthat::expect_true(all(is.na(out$sub_territory)))
  # manure_n_receptivity is the harvested area (area-proportional allocation).
  crop15 <- out[out$crop == "15", ]
  testthat::expect_equal(crop15$manure_n_receptivity, 40)
  testthat::expect_equal(crop15$crop_area_ha, 40)
})

# Stub production, CBS and residue readers so the turnkey manure chain runs
# offline. Demand, allocation, excretion and the crop layer run for real.

# A herd large enough to excrete, the CBS feed that sustains it, and the
# harvested-area rows the crop layer allocates that manure onto. `area` must be
# a polity the Bouwman feed regions cover, so it is derived, not hardcoded.
.sci_manure_turnkey_area <- function() {
  region <- whep:::.feed_region_lookup(whep::polity_area_crosswalk)
  bouwman <- unique(whep::conv_bouwman$region_bouwman)
  region$area_code[region$region_bouwman %in% bouwman][1]
}

.sci_manure_turnkey_prod <- function(area) {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~live_anim_code, ~item_prod_code,
    ~unit, ~value,
    1970L, area, 960L, NA_character_, "960", "heads", 1e6,
    1970L, area, 2511L, NA_character_, "15", "ha", 40,
    1970L, area, 2511L, NA_character_, "15", "tonnes", 100,
    1970L, area, 2807L, NA_character_, "27", "ha", 20,
    1970L, area, 2807L, NA_character_, "27", "tonnes", 50,
    # Grassland: dropped by the crop layer, never a manure crop.
    1970L, area, 3000L, NA_character_, "3000", "ha", 999
  )
}

.sci_manure_turnkey_cbs <- function(area) {
  tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~feed,
    1970L, area, 2591L, 1e5
  )
}

# Preserve the reader's public defaults: the soil model reads its cereal
# method from that signature even when this offline fixture supplies the data.
.sci_turnkey_residues <- function(...) {
  whep:::.example_get_primary_residues()
}

test_that(".sci_read_manure wires the turnkey chain to cropland applied_c", {
  area <- .sci_manure_turnkey_area()
  residues <- .sci_turnkey_residues
  formals(residues) <- formals(whep::get_primary_residues)
  testthat::local_mocked_bindings(
    get_primary_production = function(...) .sci_manure_turnkey_prod(area),
    get_wide_cbs = function(...) .sci_manure_turnkey_cbs(area),
    get_primary_residues = residues
  )
  applied <- suppressWarnings(suppressMessages(
    whep:::.sci_read_manure(years = 1970L)
  ))
  testthat::expect_true(all(
    c("year", "territory", "land_use", "crop", "applied_c") %in%
      names(applied)
  ))
  cropland <- applied[applied$land_use == "Cropland" & !is.na(applied$crop), ]
  testthat::expect_gt(nrow(cropland), 0L)
  testthat::expect_gt(sum(cropland$applied_c, na.rm = TRUE), 0)
  # Manure lands only on the two crops the crop layer emitted, keyed by
  # item_prod_code -- never on the grassland row.
  testthat::expect_setequal(unique(cropland$crop), c("15", "27"))
})

test_that(".sci_bedding_supply traces the cereal straw bedding (whep#1005)", {
  prod <- .sci_primary_prod_fixture()
  destinies <- suppressWarnings(
    prod |>
      whep:::.sci_crop_prod_wide() |>
      whep:::.sci_crop_npp() |>
      whep::calculate_residue_destinies(method = "recovery_regional")
  )
  out <- suppressWarnings(whep:::.sci_bedding_supply(prod))
  testthat::expect_identical(out$territory, "ESP-1800-2025")
  testthat::expect_identical(out$year, 2000L)
  # Every tonne of bedding the residue split carves arrives in the supply.
  testthat::expect_equal(
    out$bedding_dm_t,
    sum(destinies$residue_bedding_dm_t)
  )
  testthat::expect_gt(out$bedding_dm_t, 0)
})

test_that(".sci_read_manure beds the housed manure by default", {
  area <- .sci_manure_turnkey_area()
  residues <- .sci_turnkey_residues
  formals(residues) <- formals(whep::get_primary_residues)
  testthat::local_mocked_bindings(
    get_primary_production = function(...) .sci_manure_turnkey_prod(area),
    get_wide_cbs = function(...) .sci_manure_turnkey_cbs(area),
    get_primary_residues = residues
  )
  seen <- NULL
  testthat::local_mocked_bindings(
    add_manure_bedding = function(split, bedding, options = list()) {
      seen <<- bedding
      split
    }
  )
  suppressWarnings(suppressMessages(whep:::.sci_read_manure(years = 1970L)))
  testthat::expect_false(is.null(seen))
  testthat::expect_gt(sum(seen$bedding_dm_t), 0)
})

# The unspatialized-carbon warning used to abort instead of warning once more
# than one crop went unmatched, because item_prod_code is INTEGER and cli then
# could not tell which value the plural markers referred to. It killed
# build_carbon_balance() on any multi-year span -- 1901-1905 warned fine,
# 1901-1910 died -- so a single-year run never showed it.
testthat::test_that("unspatialized carbon warns, and does not abort, for many crops", {
  components <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~c_mass_mg,
    "FRA-1962-2025", 15L,             100.5,
    "FRA-1962-2025", 56L,             200.25,
    "FRA-1962-2025", 71L,             300.125
  )
  # No weights at all, so every component is unmatched.
  weights <- tibble::tibble(
    polity_code = character(),
    item_prod_code = integer()
  )

  testthat::expect_warning(
    lost <- .sci_warn_unspatialized(
      .sci_classify_unspatialized(components, list(weights = weights)),
      "drop"
    ),
    "had no crop-pattern cells"
  )
  testthat::expect_equal(nrow(lost), 3L)
})

testthat::test_that("unspatialized carbon warning reads singular for one crop", {
  components <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~c_mass_mg,
    "FRA-1962-2025", 15L,             100.5
  )
  weights <- tibble::tibble(
    polity_code = character(),
    item_prod_code = integer()
  )

  testthat::expect_warning(
    .sci_warn_unspatialized(
      .sci_classify_unspatialized(components, list(weights = weights)),
      "drop"
    ),
    "1 polity-crop carbon component"
  )
})

testthat::test_that("the input C:N is formed from matched carbon and nitrogen", {
  # The ratio must come from components whose nitrogen is KNOWN, paired with
  # the carbon of those same components. Dividing ALL the carbon by SOME of
  # the nitrogen would overstate the ratio, and it would do so invisibly.
  gridded <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    item_prod_code = "15",
    year = 2000L,
    crop_area_ha = 10,
    input_type = c("crop_residue", "root", "manure"),
    c_mass_mg = c(800, 200, 300),
    # The root component's nitrogen is unknown; it must drop out of BOTH
    # sides rather than count as nitrogen-free.
    n_mass_mg = c(10, NA, 20)
  )
  out <- whep:::.sci_sum_components(
    gridded,
    c("area_code", "item_prod_code", "year")
  )
  testthat::expect_equal(out$input_n_mg, 30)
  testthat::expect_equal(out$input_c_with_n_mg, 1100)
  per_ha <- whep:::.sci_per_hectare(out)
  # 1100 / 30, NOT 1300 / 30.
  testthat::expect_equal(per_ha$input_cn, 1100 / 30)
})

testthat::test_that("the layer carries the residue, root and input nitrogen per hectare", {
  # The regime split re-forms each part's input C:N from its own residue and
  # root, so the layer has to say how much of the input nitrogen is theirs.
  # A component whose nitrogen is unknown stays unknown, not zero.
  gridded <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    item_prod_code = "15",
    year = 2000L,
    crop_area_ha = 10,
    input_type = c("crop_residue", "root", "manure"),
    c_mass_mg = c(800, 200, 300),
    n_mass_mg = c(10, NA, 20)
  )
  keys <- c("lon", "lat", "area_code", "item_prod_code", "year")
  out <- whep:::.sci_sum_components(gridded, keys) |>
    whep:::.sci_per_hectare() |>
    whep:::.sci_humified_fraction(keys, whep::residue_humification)
  testthat::expect_equal(out$residue_n_mgn_ha_yr, 1)
  testthat::expect_true(is.na(out$root_n_mgn_ha_yr))
  testthat::expect_equal(out$input_n_mgn_ha_yr, 3)
  # The input C:N is still the matched ratio, now readable from the layer.
  testthat::expect_equal(out$input_cn, 1100 / 30)
  testthat::expect_equal(
    out$input_cn * out$input_n_mgn_ha_yr,
    (800 + 300) / 10
  )
})

testthat::test_that("components with no nitrogen at all give an absent ratio", {
  # Absent, not infinite: an all-unknown nitrogen must not read as zero, which
  # would peg the derived SOM C:N at its ceiling.
  gridded <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    area_code = 1L,
    item_prod_code = "15",
    year = 2000L,
    crop_area_ha = 10,
    input_type = c("crop_residue", "manure"),
    c_mass_mg = c(800, 300)
  )
  out <- whep:::.sci_sum_components(
    gridded,
    c("area_code", "item_prod_code", "year")
  )
  per_ha <- whep:::.sci_per_hectare(out)
  testthat::expect_false(is.finite(per_ha$input_cn))
  # And that absence must resolve to the land-use default, not to a ceiling.
  testthat::expect_equal(
    whep:::.soc_marginal_cn(per_ha$input_cn, "Cropland"),
    10
  )
})

testthat::test_that("a manure-rich input forms narrower SOM than a straw-rich one", {
  # The mechanism, end to end at this stage: manure is nitrogen-rich, straw is
  # not, so a manure-fed soil forms organic matter with a narrower C:N.
  base <- function(c_mass, n_mass, type) {
    tibble::tibble(
      lon = 0.25,
      lat = 0.25,
      area_code = 1L,
      item_prod_code = "15",
      year = 2000L,
      crop_area_ha = 10,
      input_type = type,
      c_mass_mg = c_mass,
      n_mass_mg = n_mass
    )
  }
  keys <- c("area_code", "item_prod_code", "year")
  straw <- whep:::.sci_per_hectare(
    whep:::.sci_sum_components(base(1000, 12.5, "crop_residue"), keys)
  )
  manure <- whep:::.sci_per_hectare(
    whep:::.sci_sum_components(base(1000, 66.7, "manure"), keys)
  )
  testthat::expect_gt(straw$input_cn, manure$input_cn)
  cn_straw <- whep:::.soc_marginal_cn(straw$input_cn, "Cropland")
  cn_manure <- whep:::.soc_marginal_cn(manure$input_cn, "Cropland")
  testthat::expect_gt(cn_straw, cn_manure)
})

testthat::test_that(".sci_join_weights carries nitrogen, scaled like carbon", {
  # THE TEST THAT WAS MISSING. Every other input_cn test hand-builds a
  # `gridded` tibble that already carries `n_mass_mg` and hands it straight to
  # `.sci_sum_components()` -- asserting a shape the gridding join never
  # produced. The join dropped the column, `.sci_sum_components()`'s
  # missing-column guard rebuilt it as all-NA, and `input_cn` came out NA on
  # all 811,138 cropland rows of a real build while every test stayed green.
  components <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2020L,
    input_type = c("crop_residue", "manure"),
    c_mass_mg = c(100, 50),
    n_mass_mg = c(NA_real_, 5)
  )
  weights <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    lon = c(0.25, 0.75),
    lat = 0.25,
    area_weight = c(0.25, 0.75),
    crop_area_ha = c(10, 30)
  )

  out <- whep:::.sci_join_weights(components, weights)

  testthat::expect_true("n_mass_mg" %in% names(out))
  # Nitrogen must take the SAME area weight as carbon. Scaling only the carbon
  # would put a polity-level nitrogen mass on every cell and drive the input
  # C:N far too narrow.
  manure <- out[out$input_type == "manure", ]
  testthat::expect_equal(manure$c_mass_mg, c(50 * 0.25, 50 * 0.75))
  testthat::expect_equal(manure$n_mass_mg, c(5 * 0.25, 5 * 0.75))
  testthat::expect_equal(
    manure$c_mass_mg / manure$n_mass_mg,
    rep(10, 2)
  )
  # A component with unknown nitrogen stays unknown rather than becoming 0.
  testthat::expect_true(all(is.na(out$n_mass_mg[
    out$input_type == "crop_residue"
  ])))
})

testthat::test_that("input_cn survives the join into .sci_sum_components", {
  # End to end through the REAL join, which is what no existing test did.
  components <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2020L,
    input_type = c("crop_residue", "manure"),
    c_mass_mg = c(100, 50),
    n_mass_mg = c(NA_real_, 5)
  )
  weights <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    lon = 0.25,
    lat = 0.25,
    area_weight = 1,
    crop_area_ha = 10
  )

  out <- whep:::.sci_join_weights(components, weights) |>
    whep:::.sci_sum_components(keys = c("polity_code", "year")) |>
    whep:::.sci_per_hectare()

  # Only the manure carried a nitrogen, so the ratio is formed from the
  # matched pair 50/5 -- not from all 150 MgC over 5 MgN.
  testthat::expect_equal(out$input_cn, 10)
})

testthat::test_that(".sci_npp_from_primary_prod keeps the component nitrogen", {
  # `calculate_npp_carbon_nitrogen()` produces `residue_soil_n_t` and
  # `root_n_t`; the transmute used to drop them, which left `input_cn` formed
  # from the manure alone -- a manure C:N setting the C:N of organic matter
  # built from residues and roots as well.
  fns <- names(formals(whep:::.sci_npp_from_primary_prod))
  testthat::expect_true("primary_prod" %in% fns)

  body_txt <- paste(
    deparse(body(whep:::.sci_npp_from_primary_prod)),
    collapse = " "
  )
  for (col in c("residue_soil_n_t", "root_n_t")) {
    testthat::expect_match(body_txt, col, fixed = TRUE)
  }
  # And the carbon columns it always carried are still there.
  for (col in c("residue_soil_c_t", "root_c_t", "weed_npp_c_t")) {
    testthat::expect_match(body_txt, col, fixed = TRUE)
  }
})

testthat::test_that("a residue-plus-manure mix gives a mixed input C:N", {
  # The point of carrying the NPP nitrogen: the ratio must reflect ALL the
  # carbon, not just the stream that happened to have a nitrogen column.
  components <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    year = 2020L,
    input_type = c("crop_residue", "manure"),
    c_mass_mg = c(100, 50),
    n_mass_mg = c(100 / 80, 50 / 12)
  )
  weights <- tibble::tibble(
    polity_code = "ARM-1991-2025",
    item_prod_code = "15",
    lon = 0.25,
    lat = 0.25,
    area_weight = 1,
    crop_area_ha = 10
  )

  out <- whep:::.sci_join_weights(components, weights) |>
    whep:::.sci_sum_components(keys = c("polity_code", "year")) |>
    whep:::.sci_per_hectare()

  # 150 MgC over (100/80 + 50/12) MgN = 27.7, between the residue's 80 and the
  # manure's 12 rather than equal to either.
  testthat::expect_equal(out$input_cn, 150 / (100 / 80 + 50 / 12))
  testthat::expect_gt(out$input_cn, 12)
  testthat::expect_lt(out$input_cn, 80)
})

# -- Unspatialized carbon: reallocate vs drop (#599) ---------------------------

# A fixture where crop 27 has NPP and manure carbon but no crop-pattern cells,
# and the FAOSTAT national harvested area of both crops IS supplied -- the
# turnkey path always supplies it, so this is the shape a real build has.
.sci_unspatialized_data <- function() {
  data <- .sci_fixture_data()
  data$crop_patterns <- dplyr::filter(
    data$crop_patterns,
    .data$item_prod_code == "15"
  )
  data$harvested_area <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~faostat_area_ha,
    1L, "15", 2020L, 40,
    1L, "27", 2020L, 20
  )
  data
}

# The total carbon the components carry: the mass a conserving rule must keep.
.sci_component_mass <- function(data) {
  sum(data$npp$residue_soil_c_t) +
    sum(data$npp$root_c_t) +
    sum(data$npp$weed_npp_c_t) +
    sum(data$manure$applied_c)
}

# Every warning, not just the first: the reallocating path reports each fate
# separately, so a plain expect_warning() would let the others bubble.
.sci_run_reporting <- function(...) {
  seen <- character()
  value <- withCallingHandlers(
    .sci_static(...),
    warning = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(out = value, warnings = seen)
}

testthat::test_that("unspatialized carbon is reallocated under 'reallocate'", {
  data <- .sci_unspatialized_data()
  run <- .sci_run_reporting(
    resolution = "polity",
    data = data,
    method_unspatialized = "reallocate"
  )
  testthat::expect_match(run$warnings, "reallocating uniformly", all = FALSE)
  testthat::expect_setequal(run$out$item_prod_code, c("15", "27"))
  # Mass is conserved: per-hectare density times the crop area it is computed
  # on gives back every megagram the components carried.
  testthat::expect_equal(
    sum(run$out$total_c_input_mgc_ha_yr * run$out$crop_area_ha),
    .sci_component_mass(data)
  )
  testthat::expect_true(all(run$out$method_unspatialized == "reallocate"))
})

testthat::test_that("reallocated carbon follows the polity's cropland area", {
  data <- .sci_unspatialized_data()
  run <- .sci_run_reporting(
    resolution = "grid",
    data = data,
    method_unspatialized = "reallocate"
  )
  crop27 <- run$out[run$out$item_prod_code == "27", ]
  testthat::expect_equal(nrow(crop27), 2L)
  # Crop 15 is the polity's whole crop-pattern cropland here: 30 ha in cell A
  # and 10 ha in cell B, so the cropland shares are 30/40 and 10/40 of crop
  # 27's 20 ha national harvested area.
  testthat::expect_equal(crop27$crop_area_ha[crop27$lon == 0.25], 20 * 30 / 40)
  testthat::expect_equal(crop27$crop_area_ha[crop27$lon == 0.75], 20 * 10 / 40)
  # Crop 27 carries residue-soil 30 + root 10 + weed 5 + manure 10 = 55 Mg C
  # over its 20 ha, so both cells get the national density.
  testthat::expect_equal(crop27$total_c_input_mgc_ha_yr, rep(55 / 20, 2))
})

testthat::test_that("method_unspatialized = 'drop' keeps the old loss", {
  data <- .sci_unspatialized_data()
  run <- .sci_run_reporting(
    resolution = "polity",
    data = data,
    method_unspatialized = "drop"
  )
  testthat::expect_match(run$warnings, "no crop-pattern cells", all = FALSE)
  testthat::expect_setequal(run$out$item_prod_code, "15")
  testthat::expect_true(all(run$out$method_unspatialized == "drop"))
  testthat::expect_lt(
    sum(run$out$total_c_input_mgc_ha_yr * run$out$crop_area_ha),
    .sci_component_mass(data)
  )
})

testthat::test_that("an unknown allocation rule is refused", {
  testthat::expect_error(
    .sci_static(
      data = .sci_unspatialized_data(),
      method_unspatialized = "smear"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("reallocation needs a national area, and says so when absent", {
  # No harvested_area: there is no area basis for a density, so the carbon is
  # still dropped rather than smeared onto an invented area.
  data <- .sci_unspatialized_data()
  data$harvested_area <- NULL
  run <- .sci_run_reporting(
    resolution = "polity",
    data = data,
    method_unspatialized = "reallocate"
  )
  testthat::expect_match(
    run$warnings,
    "no national harvested area",
    all = FALSE
  )
  testthat::expect_setequal(run$out$item_prod_code, "15")
})

testthat::test_that("a polity absent from the cell support cannot be reallocated", {
  data <- .sci_unspatialized_data()
  # Polity 2 reports a crop but has no cell anywhere in the support.
  data$npp <- dplyr::bind_rows(
    data$npp,
    tibble::tibble(
      area_code = 2L,
      item_prod_code = "15",
      year = 2020L,
      residue_c_t = 10,
      residue_soil_c_t = 6,
      root_c_t = 4,
      weed_npp_c_t = 1
    )
  )
  data$harvested_area <- dplyr::bind_rows(
    data$harvested_area,
    tibble::tibble(
      area_code = 2L,
      item_prod_code = "15",
      year = 2020L,
      faostat_area_ha = 5
    )
  )
  run <- .sci_run_reporting(
    resolution = "polity",
    data = data,
    method_unspatialized = "reallocate"
  )
  testthat::expect_match(
    run$warnings,
    "no cell in the polity support",
    all = FALSE
  )
  testthat::expect_false("AFG-1919-2025" %in% run$out$polity_code)
})

testthat::test_that("the reallocated carbon survives into build_carbon_inputs", {
  data <- .sci_unspatialized_data()
  data$grass_natural <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    area_code = integer(),
    year = integer(),
    land_use = character(),
    c_input_mgc_ha_yr = numeric(),
    humified_fraction = numeric(),
    class_area_ha = numeric(),
    method_c_input = character()
  )
  # `crop_groups = "none"` keeps the single `cropland` class this test was
  # written against. The package default now resolves cropland into crop
  # GROUPS, which is its own behaviour with its own tests; pinning it here
  # keeps this one measuring the reallocation and nothing else.
  run <- withCallingHandlers(
    whep::build_carbon_inputs(
      resolution = "grid",
      data = data,
      crop_groups = list(method = "none"),
      method_unspatialized = "reallocate",
      method_crop_weights = "static",
      method_manure_placement = "crop_area"
    ),
    warning = function(w) invokeRestart("muffleWarning")
  )
  # Both cells keep a cropland class, and the class carbon mass is the whole
  # component mass -- the .ci_cropland_class() join used to drop the
  # reallocated crop a second time.
  cropland <- run[run$land_use == "cropland", ]
  testthat::expect_equal(nrow(cropland), 2L)
})

# -- Reallocated carbon keeps its nitrogen (#1123) ----------------------------

# The unspatialized fixture with a nitrogen on every component that has one in
# a real build: `.sci_npp_from_primary_prod()` carries residue_soil_n_t and
# root_n_t, and the manure stream carries applied_n. Weeds deliberately carry
# none (see `.sci_npp_component()`), so the C:N below is formed from the
# residue, root and manure carbon only.
.sci_unspatialized_n_data <- function() {
  data <- .sci_unspatialized_data()
  data$npp$residue_soil_n_t <- data$npp$residue_soil_c_t / 80
  data$npp$root_n_t <- data$npp$root_c_t / 50
  data$manure$applied_n <- data$manure$applied_c / 12
  data
}

# Crop 27's own input C:N: its residue (30 Mg C at 80), root (10 at 50) and
# manure (10 at 12) carbon over the nitrogen those three carry.
.sci_crop27_input_cn <- function() {
  (30 + 10 + 10) / (30 / 80 + 10 / 50 + 10 / 12)
}

testthat::test_that("a reallocated crop keeps its own input C:N", {
  run <- .sci_run_reporting(
    resolution = "polity",
    data = .sci_unspatialized_n_data()
  )
  crop27 <- run$out[run$out$item_prod_code == "27", ]
  testthat::expect_false(is.na(crop27$input_cn))
  testthat::expect_equal(crop27$input_cn, .sci_crop27_input_cn())
})

testthat::test_that("reallocation conserves the component nitrogen", {
  data <- .sci_unspatialized_n_data()
  run <- .sci_run_reporting(resolution = "grid", data = data)
  crop27 <- run$out[run$out$item_prod_code == "27", ]
  # The per-cell density is the national density on every cell, so the same
  # ratio holds cell by cell as well as for the polity.
  testthat::expect_equal(crop27$input_cn, rep(.sci_crop27_input_cn(), 2))
  # And the nitrogen the cells carry adds back to the polity nitrogen: the
  # carbon that matched a nitrogen, over the ratio, on each cell.
  matched_c <- (30 + 10 + 10) * crop27$crop_area_ha / sum(crop27$crop_area_ha)
  testthat::expect_equal(
    sum(matched_c / crop27$input_cn),
    30 / 80 + 10 / 50 + 10 / 12
  )
})

testthat::test_that("a branch that drops the nitrogen is refused", {
  # The defect both #1058 and #1123 were: a terminal select that keeps the
  # carbon and loses the nitrogen beside it. `.sci_sum_components()` rebuilds
  # the column as NA, so only a guard on the branch itself can see it.
  testthat::expect_error(
    whep:::.sci_check_gridded_n(tibble::tibble(c_mass_mg = 1)),
    "n_mass_mg"
  )
  kept <- tibble::tibble(c_mass_mg = 1, n_mass_mg = 0.1)
  testthat::expect_identical(whep:::.sci_check_gridded_n(kept), kept)
  testthat::expect_null(whep:::.sci_check_gridded_n(NULL))
})

testthat::test_that("the reallocating branch is guarded, not just the matched one", {
  # A matched branch that keeps the column must not excuse a reallocating one
  # that does not: the guard runs per branch, so mocking the reallocation to
  # drop it still aborts.
  data <- .sci_unspatialized_n_data()
  testthat::local_mocked_bindings(
    .sci_reallocate = function(chunk, weights, fallback, harvested_area) {
      tibble::tibble(
        lon = 0.25,
        lat = 0.25,
        area_code = 1L,
        item_prod_code = "27",
        year = 2020L,
        input_type = "root",
        c_mass_mg = 1,
        crop_area_ha = 1
      )
    }
  )
  testthat::expect_error(
    suppressWarnings(
      .sci_static(resolution = "polity", data = data)
    ),
    "n_mass_mg"
  )
})

# -- method_crop_weights = "spatialized" (whep#1002) ---------------------------

# Engine-shaped crop layer: the fixture's two cells, crop 15 only, with the
# placement flipped between two years so a year-invariant weight cannot pass.
# 2020: 30 ha rainfed + 10 ha irrigated in cell A, 10 ha in cell B (A = 0.8).
# 2021: 10 ha in cell A, 40 ha in cell B (A = 0.2).
.sci_gridded_crops_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 0.25, 1L,         15L,             2020L, 30,          10,
    0.75, 0.25, 1L,         15L,             2020L, 10,          0,
    0.25, 0.25, 1L,         15L,             2021L, 10,          0,
    0.75, 0.25, 1L,         15L,             2021L, 40,          0
  )
}

.sci_two_year_data <- function() {
  data <- .sci_fixture_data()
  data$crop_patterns <- NULL
  data$gridded_crops <- .sci_gridded_crops_fixture()
  second <- dplyr::mutate(data$npp, year = 2021L)
  data$npp <- dplyr::bind_rows(data$npp, second) |>
    dplyr::filter(.data$item_prod_code == "15")
  data$manure <- dplyr::bind_rows(
    data$manure,
    dplyr::mutate(data$manure, year = 2021L)
  ) |>
    dplyr::filter(.data$crop == "15")
  data
}

.sci_cell_share <- function(out, yr) {
  crop <- dplyr::filter(out, .data$year == yr) |>
    dplyr::mutate(c_mass = .data$total_c_input_mgc_ha_yr * .data$crop_area_ha)
  crop$c_mass[crop$lon == 0.25] / sum(crop$c_mass)
}

testthat::test_that("spatialized weights follow the engine's placement each year", {
  out <- .sci_crop_area_build(
    resolution = "grid",
    data = .sci_two_year_data()
  )
  testthat::expect_equal(.sci_cell_share(out, 2020L), 0.8)
  testthat::expect_equal(.sci_cell_share(out, 2021L), 0.2)
  testthat::expect_true(all(out$method_crop_weights == "spatialized"))
  # Mass closure holds in each year: residue-soil 60 + root 40 + weed 10 +
  # manure 20 = 130 Mg C per year.
  mass <- out |>
    dplyr::summarise(
      c = sum(.data$total_c_input_mgc_ha_yr * .data$crop_area_ha),
      .by = "year"
    )
  testthat::expect_equal(mass$c, c(130, 130))
})

testthat::test_that("static weights put every year on the same map", {
  data <- .sci_two_year_data()
  data$gridded_crops <- NULL
  data$crop_patterns <- .sci_grid_fixture()$crop_patterns
  out <- .sci_static(resolution = "grid", data = data)
  # Crop 15's static pattern is 30 ha in A and 10 ha in B in both years.
  testthat::expect_equal(.sci_cell_share(out, 2020L), 0.75)
  testthat::expect_equal(.sci_cell_share(out, 2021L), 0.75)
  testthat::expect_true(all(out$method_crop_weights == "static"))
})

testthat::test_that("the two weight methods agree on polity totals", {
  data <- .sci_two_year_data()
  spatial <- .sci_crop_area_build(resolution = "polity", data = data)
  data$gridded_crops <- NULL
  data$crop_patterns <- .sci_grid_fixture()$crop_patterns
  static <- .sci_static(resolution = "polity", data = data)
  mass <- \(x) sum(x$total_c_input_mgc_ha_yr * x$crop_area_ha)
  testthat::expect_equal(mass(spatial), mass(static))
  testthat::expect_equal(mass(spatial), 260)
})

testthat::test_that("a year the crop layer does not cover aborts", {
  data <- .sci_two_year_data()
  data$gridded_crops <- dplyr::filter(data$gridded_crops, .data$year == 2020L)
  testthat::expect_error(
    .sci_crop_area_build(resolution = "grid", data = data),
    class = "whep_sci_no_crop_cells"
  )
})

testthat::test_that("a static layer handed to the spatialized method is refused", {
  data <- .sci_two_year_data()
  data$gridded_crops <- NULL
  data$crop_patterns <- .sci_grid_fixture()$crop_patterns
  testthat::expect_error(
    .sci_crop_area_build(resolution = "grid", data = data),
    class = "whep_sci_weight_layer_mismatch"
  )
})

testthat::test_that("an unknown weight method is refused", {
  testthat::expect_error(
    .sci_crop_area_build(
      data = .sci_two_year_data(),
      method_crop_weights = "pattern"
    ),
    class = "rlang_error"
  )
})

testthat::test_that("a crop missing from one year's layer is reallocated then", {
  data <- .sci_two_year_data()
  data$harvested_area <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~faostat_area_ha,
    1L,         "15",            2020L, 50,
    1L,         "15",            2021L, 50
  )
  # 2021 keeps a crop 27 in the layer so the polity still has cropland cells,
  # but crop 15 is gone from it that year only.
  data$gridded_crops <- data$gridded_crops |>
    dplyr::mutate(
      item_prod_code = dplyr::if_else(.data$year == 2021L, 27L, 15L)
    )
  seen <- character()
  out <- withCallingHandlers(
    .sci_crop_area_build(resolution = "grid", data = data),
    warning = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_match(seen, "reallocating uniformly", all = FALSE)
  # 2021 follows the polity's cropland that year (10 of 50 ha in cell A).
  testthat::expect_equal(.sci_cell_share(out, 2021L), 0.2)
  testthat::expect_equal(.sci_cell_share(out, 2020L), 0.8)
})

testthat::test_that("the default runs the engine on the carbon support", {
  toy <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2020L, 1L,         15L,             40
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 0.25, 15L,             0.5,
      0.75, 0.25, 15L,             0.5
    ),
    gridded_cropland = tibble::tribble(
      ~lon, ~lat, ~year, ~cropland_ha,
      0.25, 0.25, 2020L, 300,
      0.75, 0.25, 2020L, 100
    )
  )
  reads <- 0L
  testthat::local_mocked_bindings(
    .sci_read_engine_inputs = function() {
      reads <<- reads + 1L
      toy
    }
  )
  data <- .sci_two_year_data()
  data$gridded_crops <- NULL
  data$npp <- dplyr::filter(data$npp, .data$year == 2020L)
  data$manure <- dplyr::filter(data$manure, .data$year == 2020L)
  out <- suppressMessages(
    .sci_crop_area_build(resolution = "grid", data = data)
  )
  # Equal harvest fractions, so the engine places crop 15 by cropland: 3:1.
  testthat::expect_equal(.sci_cell_share(out, 2020L), 0.75)
  testthat::expect_identical(reads, 1L)
})

testthat::test_that("the engine refuses a shared bucket and keeps source territories", {
  # Sudan (276) and South Sudan (277) report separately, but the carbon
  # support cannot assign either observation to its territory using only
  # their shared bucket 206. Reject that support instead of pooling totals.
  inputs <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2015L, 276L,       15L,             30,
      2015L, 277L,       15L,             10
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
      30.25, 10.25, 15L,           0.5,
      30.75, 10.25, 15L,           0.5
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      30.25, 10.25, 2015L, 100,
      30.75, 10.25, 2015L, 100
    )
  )
  support <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~cell_area_frac,
    30.25, 10.25, 206L,       1,
    30.75, 10.25, 206L,       1
  )
  testthat::with_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(276L, 277L),
        polity_area_code = c(206L, 206L)
      )
    },
    .package = "whep",
    testthat::expect_error(
      whep:::.sci_engine_crops(2015L, support, inputs),
      class = "whep_crop_allocation_identity"
    )
  )
  support$area_code <- c(276L, 277L)
  out <- suppressMessages(whep:::.sci_engine_crops(2015L, support, inputs)) |>
    dplyr::arrange(.data$area_code)
  testthat::expect_identical(out$area_code, c(276L, 277L))
  testthat::expect_equal(out$rainfed_ha + out$irrigated_ha, c(30, 10))
})

# -- The commodity balance's straw (whep#1519) ---------------------------------

# Wheat and rice (cereals), soybean (a non-cereal with its own IPCC Table
# 11.2 line) and rapeseed (a non-cereal without one), as
# get_primary_production() carries them: rice on a milled-equivalent basis.
.sci_cbs_straw_fixture <- function() {
  tibble::tribble(
    ~area_code, ~item_prod_code, ~item_cbs_code, ~live_anim_code,
    ~year, ~unit, ~value,
    203L, 15, 2511L, NA, 2010L, "tonnes", 100,
    203L, 15, 2511L, NA, 2010L, "ha", 40,
    203L, 27, 2807L, NA, 2010L, "tonnes", 67,
    203L, 27, 2807L, NA, 2010L, "ha", 20,
    203L, 236, 2555L, NA, 2010L, "tonnes", 60,
    203L, 236, 2555L, NA, 2010L, "ha", 20,
    203L, 270, 2558L, NA, 2010L, "tonnes", 30,
    203L, 270, 2558L, NA, 2010L, "ha", 10
  )
}

testthat::test_that("the soil chain prices cereal straw as the CBS does", {
  wide <- whep:::.sci_crop_prod_wide(.sci_cbs_straw_fixture())
  out <- whep:::.sci_crop_npp(wide)
  by_crop <- function(d, code) d[d$item_prod_code == code, ]
  # The CBS's cereal method, read from get_primary_residues()'s default so
  # the two sides cannot drift apart again.
  testthat::expect_identical(whep:::.cbs_cereal_residue_method(), "ipcc")
  wheat <- whep::calculate_crop_residues(
    by_crop(wide, "15"),
    method = "ipcc"
  )
  testthat::expect_equal(by_crop(out, "15")$residue_dm_t, wheat$residue_dm_t)
  testthat::expect_identical(by_crop(out, "15")$method_residue, "ipcc")
  # Rice reaches the IPCC line per tonne of paddy: the milled 67 t are the
  # paddy 100 t times the 0.67 extraction rate get_primary_production() took.
  rice <- by_crop(wide, "27") |>
    dplyr::mutate(production_t = 100) |>
    whep::calculate_crop_residues(method = "ipcc")
  testthat::expect_equal(by_crop(out, "27")$residue_dm_t, rice$residue_dm_t)
})

testthat::test_that("the soil chain prices lined non-cereals as the CBS does", {
  wide <- whep:::.sci_crop_prod_wide(.sci_cbs_straw_fixture())
  out <- whep:::.sci_crop_npp(wide)
  by_crop <- function(d, code) d[d$item_prod_code == code, ]
  # Soybean has its own IPCC Table 11.2 line, so the CBS prices it with
  # get_primary_residues()'s `non_cereal_residue` default (whep#1609).
  testthat::expect_identical(whep:::.cbs_non_cereal_residue_method(), "ipcc")
  testthat::expect_true("236" %in% whep:::.residue_ipcc_line_codes())
  soy <- whep::calculate_crop_npp(by_crop(wide, "236"), residue_method = "ipcc")
  testthat::expect_equal(by_crop(out, "236")$residue_dm_t, soy$residue_dm_t)
  testthat::expect_equal(by_crop(out, "236")$root_dm_t, soy$root_dm_t)
  testthat::expect_identical(by_crop(out, "236")$method_residue, "ipcc")
  # The two methods differ on this row, so the assertion above can fail.
  ensemble <- whep::calculate_crop_residues(by_crop(wide, "236"))
  testthat::expect_false(isTRUE(all.equal(
    by_crop(out, "236")$residue_dm_t,
    ensemble$residue_dm_t
  )))
  # Its product is untouched: only the residue model changes.
  testthat::expect_equal(
    by_crop(out, "236")$product_dm_t,
    ensemble$product_dm_t
  )
  # Rapeseed has no Table 11.2 line (its coefficient row is assumed,
  # unverified), so the CBS keeps the pin's ratio and the soil chain keeps
  # the ensemble: "ipcc" would price it at zero.
  testthat::expect_false("270" %in% whep:::.residue_ipcc_line_codes())
  rape <- whep::calculate_crop_residues(by_crop(wide, "270"))
  testthat::expect_equal(by_crop(out, "270")$residue_dm_t, rape$residue_dm_t)
  testthat::expect_identical(by_crop(out, "270")$method_residue, "ensemble")
  testthat::expect_equal(
    out$crop_npp_dm_t,
    out$product_dm_t + out$residue_dm_t + out$root_dm_t
  )
})

testthat::test_that("the lined crops are the ones the CBS estimates by yield", {
  codes <- whep:::.residue_ipcc_line_codes()
  # No cereal: cereals take the cereal method first.
  testthat::expect_length(intersect(codes, whep:::.residue_cereal_codes()), 0L)
  # The CBS's own per-name test agrees with the code list.
  names <- whep::items_prod_full |>
    dplyr::filter(as.character(.data$item_prod_code) %in% codes) |>
    dplyr::pull("item_prod")
  testthat::expect_true(all(whep:::.residue_has_ipcc_line(names)))
  testthat::expect_false(any(whep:::.residue_has_ipcc_line(
    c("Rape or colza seed", "Wheat")
  )))
})

testthat::test_that("a CBS non-cereal method the soil chain lacks aborts", {
  testthat::local_mocked_bindings(
    .cbs_non_cereal_residue_method = function() "pin"
  )
  wide <- whep:::.sci_crop_prod_wide(.sci_cbs_straw_fixture())
  testthat::expect_error(
    whep:::.sci_crop_npp(wide),
    class = "whep_soil_residue_method"
  )
})

testthat::test_that("soil-returned residue C follows the CBS straw", {
  prod <- .sci_cbs_straw_fixture()
  out <- suppressWarnings(whep:::.sci_npp_from_primary_prod(prod))
  wide <- whep:::.sci_crop_prod_wide(prod) |>
    dplyr::mutate(
      production_t = dplyr::if_else(
        .data$item_prod_code == "27",
        .data$production_t / 0.67,
        .data$production_t
      )
    )
  # The product goes back to milled rice; only straw and root are on paddy.
  milled <- function(d) {
    rice <- d$item_prod_code == "27"
    d$product_dm_t[rice] <- d$product_dm_t[rice] * 0.67
    d
  }
  expected <- dplyr::bind_rows(
    wide |>
      dplyr::filter(.data$item_prod_code %in% c("15", "27")) |>
      whep::calculate_crop_npp(residue_method = "ipcc") |>
      milled(),
    wide |>
      dplyr::filter(.data$item_prod_code == "236") |>
      whep::calculate_crop_npp(residue_method = "ipcc"),
    wide |>
      dplyr::filter(.data$item_prod_code == "270") |>
      whep::calculate_crop_npp()
  ) |>
    whep::calculate_residue_destinies(method = "recovery_regional") |>
    whep::calculate_npp_carbon_nitrogen() |>
    suppressWarnings() |>
    dplyr::arrange(.data$item_prod_code)
  out <- dplyr::arrange(out, .data$item_prod_code)
  testthat::expect_equal(out$residue_soil_c_t, expected$residue_soil_c_t)
  testthat::expect_equal(out$residue_soil_n_t, expected$residue_soil_n_t)
  testthat::expect_equal(out$root_c_t, expected$root_c_t)
})

testthat::test_that("rice grain stays milled, its straw priced on paddy", {
  wide <- whep:::.sci_crop_prod_wide(.sci_cbs_straw_fixture())
  rice_in <- wide[wide$item_prod_code == "27", ]
  out <- whep:::.sci_crop_npp(wide)
  rice <- out[out$item_prod_code == "27", ]
  plain <- whep::calculate_crop_npp(rice_in, residue_method = "ipcc")
  # The product is the 67 t of milled rice get_primary_production() books.
  testthat::expect_equal(rice$production_t, 67)
  testthat::expect_equal(rice$product_dm_t, plain$product_dm_t)
  testthat::expect_equal(rice$yield_dm_t_ha, plain$yield_dm_t_ha)
  # The straw is not: a 100 t paddy harvest leaves more of it.
  testthat::expect_gt(rice$residue_dm_t, plain$residue_dm_t)
  testthat::expect_equal(
    rice$crop_npp_dm_t,
    rice$product_dm_t + rice$residue_dm_t + rice$root_dm_t
  )
})

testthat::test_that("soil input years are checked before normalization", {
  purrr::walk(list(2020.5, NA_real_, Inf, 1e20, "2020"), \(yr) {
    data <- .sci_fixture_data_with_area()
    data$npp$year <- yr
    testthat::expect_error(
      .sci_static(resolution = "polity", data = data),
      class = "whep_crop_allocation_year"
    )
    data <- .sci_fixture_data_with_area()
    data$manure$year <- yr
    testthat::expect_error(
      .sci_static(resolution = "polity", data = data),
      class = "whep_crop_allocation_year"
    )
    data <- .sci_fixture_data_with_area()
    data$harvested_area$year <- yr
    testthat::expect_error(
      .sci_static(resolution = "polity", data = data),
      class = "whep_crop_allocation_year"
    )
    testthat::expect_error(
      .sci_static(
        years = yr,
        resolution = "polity",
        data = .sci_fixture_data_with_area()
      ),
      class = "whep_crop_allocation_year"
    )
  })
})

testthat::test_that("primary crop reshaping rejects invalid annual keys", {
  primary <- .sci_primary_prod_fixture()
  primary$year <- 2020.5
  testthat::expect_error(
    whep:::.sci_harvested_area(primary),
    class = "whep_crop_allocation_year"
  )
  testthat::expect_error(
    whep:::.sci_crop_prod_wide(primary),
    class = "whep_crop_allocation_year"
  )
})

testthat::test_that("supplied grid years are checked before year filtering", {
  data <- .sci_two_year_data()
  data$gridded_crops$year[1] <- 2020.5
  testthat::expect_error(
    .sci_crop_area_build(resolution = "grid", data = data),
    class = "whep_crop_allocation_year"
  )
})

# -- Native polity_code execution and exact parity (whep#1674) -----------------

.sci_polity_fixture_data <- function() {
  list(
    npp = tibble::tribble(
      ~polity_code,    ~item_prod_code, ~year,
      ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t, ~residue_soil_n_t, ~root_n_t,
      "ESP-1800-2025", "15", 2020L, 60, 40, 10, 1.2, 0.8,
      "ESP-1800-2025", "27", 2020L, 30, 10, 5,  0.6, 0.2,
      "ESP-1800-2025", "641", 2020L, 40, 20, 0, 1.0, 0.5
    ),
    manure = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~land_use, ~crop, ~applied_c, ~applied_n,
      2020L, "ESP-1800-2025", NA,             "Cropland", "15", 20,         1.6,
      2020L, "ESP-1800-2025", NA,             "Cropland", "27", 10,         0.8
    ),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~cell_area_frac,
      0.25, 0.25, "ESP-1800-2025", 1,
      0.75, 0.25, "ESP-1800-2025", 1
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction, ~crop_area_ha,
      0.25, 0.25, "15", 0.75, 30,
      0.75, 0.25, "15", 0.25, 10
    ),
    fodder_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
      0.75, 0.25, "641", 8
    ),
    harvested_area = tibble::tribble(
      ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
      "ESP-1800-2025", "15",  2020L, 40,
      "ESP-1800-2025", "27",  2020L, 20,
      "ESP-1800-2025", "641", 2020L, 16
    ),
    residue_humification = whep::residue_humification
  )
}

testthat::test_that("build_soil_carbon_inputs runs natively on polity_code with exact parity", {
  pol_data <- .sci_polity_fixture_data()
  area_data <- list(
    npp = dplyr::rename(pol_data$npp, area_code = "polity_code") |>
      dplyr::mutate(area_code = 203L),
    manure = dplyr::mutate(pol_data$manure, territory = "203"),
    country_grid = dplyr::rename(
      pol_data$country_grid,
      area_code = "polity_code"
    ) |>
      dplyr::mutate(area_code = 203L),
    crop_patterns = pol_data$crop_patterns,
    fodder_patterns = pol_data$fodder_patterns,
    harvested_area = dplyr::rename(
      pol_data$harvested_area,
      area_code = "polity_code"
    ) |>
      dplyr::mutate(area_code = 203L),
    residue_humification = pol_data$residue_humification
  )

  for (res in c("grid", "polity")) {
    for (m in c("fodder_pattern", "reallocate", "drop")) {
      out_pol <- suppressWarnings(suppressMessages(
        .sci_static(
          resolution = res,
          data = pol_data,
          method_unspatialized = m
        )
      ))
      out_area <- suppressWarnings(suppressMessages(
        .sci_static(
          resolution = res,
          data = area_data,
          method_unspatialized = m
        )
      ))
      testthat::expect_false("area_code" %in% names(out_pol))
      testthat::expect_true("polity_code" %in% names(out_pol))
      testthat::expect_true(all(out_pol$polity_code == "ESP-1800-2025"))
      testthat::expect_true(all(
        out_pol$reporting_polity_code == "ESP-1800-2025"
      ))

      key_cols <- intersect(
        c("lon", "lat", "item_prod_code", "year"),
        names(out_pol)
      )
      num_cols <- c(
        "crop_area_ha",
        "residue_c_mgc_ha_yr",
        "root_c_mgc_ha_yr",
        "weed_c_mgc_ha_yr",
        "manure_c_mgc_ha_yr",
        "total_c_input_mgc_ha_yr",
        "input_cn",
        "input_n_mgn_ha_yr",
        "residue_n_mgn_ha_yr",
        "root_n_mgn_ha_yr",
        "humified_fraction"
      )
      a <- dplyr::arrange(out_pol, dplyr::across(dplyr::all_of(key_cols)))
      b <- dplyr::arrange(out_area, dplyr::across(dplyr::all_of(key_cols)))
      testthat::expect_equal(nrow(a), nrow(b))
      for (col in num_cols) {
        testthat::expect_equal(a[[col]], b[[col]], tolerance = 1e-12)
      }
    }
  }
})

testthat::test_that("build_soil_carbon_inputs spatialized + livestock manure work on pure polity_code", {
  pol_data <- .sci_polity_fixture_data()
  pol_data$crop_patterns <- NULL
  pol_data$gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 0.25, "ESP-1800-2025", "15",            2020L, 30,          0,
    0.75, 0.25, "ESP-1800-2025", "15",            2020L, 10,          0,
    0.25, 0.25, "ESP-1800-2025", "27",            2020L, 5,           0,
    0.75, 0.25, "ESP-1800-2025", "27",            2020L, 15,          0
  )
  pol_data$manure <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use, ~crop, ~source_stream,
    ~applied_n, ~applied_c, ~over_cap,
    2020L, "ESP-1800-2025", "0.25_0.25", "Cropland", "15", "collected",   2.0, 20, FALSE,
    2020L, "ESP-1800-2025", "0.25_0.25", "Cropland", "27", "collected",   0.4, 4,  FALSE,
    2020L, "ESP-1800-2025", "0.75_0.25", "Cropland", NA,   "transported", 0.8, 8,  FALSE,
    2020L, "ESP-1800-2025", "0.25_0.25", "Cropland", NA,   "collected",   0.6, 6,  TRUE
  )

  out_grid <- suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "grid",
      data = pol_data,
      method_crop_weights = "spatialized",
      method_unspatialized = "fodder_pattern",
      method_manure_placement = "livestock"
    )
  ))
  testthat::expect_false("area_code" %in% names(out_grid))
  testthat::expect_true(all(out_grid$polity_code == "ESP-1800-2025"))
  # Total cropland manure mass conserved: 20 + 4 + 8 + 6 = 38 Mg C.
  testthat::expect_equal(
    sum(out_grid$manure_c_mgc_ha_yr * out_grid$crop_area_ha),
    38,
    tolerance = 1e-10
  )
  # Total carbon mass conserved across residue + root + weed + manure.
  expected_c <- sum(pol_data$npp$residue_soil_c_t) +
    sum(pol_data$npp$root_c_t) +
    sum(pol_data$npp$weed_npp_c_t) +
    38
  testthat::expect_equal(
    sum(out_grid$total_c_input_mgc_ha_yr * out_grid$crop_area_ha),
    expected_c,
    tolerance = 1e-10
  )

  # Engine path (.sci_engine_crops) works on pure polity_code support.
  engine_inputs <- list(
    country_areas = tibble::tribble(
      ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
      2020L, "ESP-1800-2025", 15L,             40
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 0.25, 15L,             0.5,
      0.75, 0.25, 15L,             0.5
    ),
    gridded_cropland = tibble::tribble(
      ~lon, ~lat, ~year, ~cropland_ha,
      0.25, 0.25, 2020L, 300,
      0.75, 0.25, 2020L, 100
    )
  )
  eng <- suppressMessages(
    whep:::.sci_engine_crops(2020L, pol_data$country_grid, engine_inputs)
  )
  testthat::expect_false("area_code" %in% names(eng))
  testthat::expect_true(all(eng$polity_code == "ESP-1800-2025"))
  testthat::expect_equal(sum(eng$rainfed_ha + eng$irrigated_ha), 40)
})

testthat::test_that("soil carbon production helpers match exactly on polity_code vs area_code", {
  prod_area <- .sci_primary_prod_fixture()
  prod_pol <- prod_area |>
    dplyr::select(-"area_code") |>
    dplyr::mutate(polity_code = "ESP-1800-2025")

  ha_area <- whep:::.sci_harvested_area(prod_area)
  ha_pol <- whep:::.sci_harvested_area(prod_pol)
  testthat::expect_false("area_code" %in% names(ha_pol))
  testthat::expect_equal(ha_pol$faostat_area_ha, ha_area$faostat_area_ha)

  npp_area <- suppressWarnings(whep:::.sci_npp_from_primary_prod(prod_area))
  npp_pol <- suppressWarnings(whep:::.sci_npp_from_primary_prod(prod_pol))
  testthat::expect_false("area_code" %in% names(npp_pol))
  testthat::expect_equal(
    npp_pol$residue_soil_c_t,
    npp_area$residue_soil_c_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(npp_pol$root_c_t, npp_area$root_c_t, tolerance = 1e-12)
  testthat::expect_equal(
    npp_pol$residue_soil_n_t,
    npp_area$residue_soil_n_t,
    tolerance = 1e-12
  )

  bed_area <- suppressWarnings(whep:::.sci_bedding_supply(prod_area))
  bed_pol <- suppressWarnings(whep:::.sci_bedding_supply(prod_pol))
  testthat::expect_equal(bed_pol$territory, "ESP-1800-2025")
  testthat::expect_equal(bed_pol$bedding_dm_t, bed_area$bedding_dm_t)

  layer_area <- whep:::.sci_manure_crop_layer(prod_area)
  layer_pol <- whep:::.sci_manure_crop_layer(prod_pol)
  testthat::expect_true(all(layer_pol$territory == "ESP-1800-2025"))
  testthat::expect_equal(layer_pol$crop_area_ha, layer_area$crop_area_ha)
})

# -- Lineage folding onto year-aware union cells (whep#1817) -------------------

testthat::test_that(".sci_engine_crops folds 1961 successor crop areas onto USSR union cells", {
  # Successor-keyed areas (Russia 185, Ukraine 230, Kazakhstan 108) meeting a
  # 1961 year-aware support carrying only the USSR union (`F228-1945-1991`).
  inputs_area <- list(
    country_areas = tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      1961L, 185L,       15L,             80,
      1961L, 230L,       15L,             25,
      1961L, 108L,       15L,             20
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
      37.75, 55.75, 15L,             0.5,
      30.75, 50.25, 15L,             0.3,
      71.25, 51.25, 15L,             0.2
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      37.75, 55.75, 1961L, 200,
      30.75, 50.25, 1961L, 200,
      71.25, 51.25, 1961L, 200
    )
  )
  union_grid <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~year, ~cell_area_frac,
    37.75, 55.75, "F228-1945-1991", 1961L, 1,
    30.75, 50.25, "F228-1945-1991", 1961L, 1,
    71.25, 51.25, "F228-1945-1991", 1961L, 1
  )

  # 1. area_code-keyed country_areas (pre-rebuild pin) folds onto union cells.
  out_area <- suppressMessages(
    whep:::.sci_engine_crops(1961L, union_grid, inputs_area)
  )
  testthat::expect_false("area_code" %in% names(out_area))
  testthat::expect_true(all(out_area$polity_code == "F228-1945-1991"))
  testthat::expect_equal(
    sum(out_area$rainfed_ha + out_area$irrigated_ha),
    125,
    tolerance = 1e-9
  )

  # 2. Pure polity_code-keyed country_areas (post-rebuild pin) folds identically.
  inputs_pol <- inputs_area
  inputs_pol$country_areas <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha,
    1961L, "RUS-1991-2014", 15L,             80,
    1961L, "UKR-1991-2014", 15L,             25,
    1961L, "KAZ-1991-2025", 15L,             20
  )
  out_pol <- suppressMessages(
    whep:::.sci_engine_crops(1961L, union_grid, inputs_pol)
  )
  testthat::expect_equal(out_pol, out_area, tolerance = 1e-12)

  # 3. Legacy area_code year-aware support (228L) also folds 185/230/108 -> 228L.
  union_legacy <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~cell_area_frac, ~method_cell_polity,
    37.75, 55.75, 228L,       1,               "year_aware",
    30.75, 50.25, 228L,       1,               "year_aware",
    71.25, 51.25, 228L,       1,               "year_aware"
  )
  out_leg <- suppressMessages(
    whep:::.sci_engine_crops(1961L, union_legacy, inputs_area)
  )
  testthat::expect_true(all(out_leg$area_code == 228L))
  testthat::expect_equal(
    sum(out_leg$rainfed_ha + out_leg$irrigated_ha),
    125,
    tolerance = 1e-9
  )

  # 4. Unresolvable polity emits a classed warning instead of dropping silently.
  inputs_unplaced <- inputs_pol
  inputs_unplaced$country_areas <- dplyr::bind_rows(
    inputs_pol$country_areas,
    tibble::tibble(
      year = 1961L,
      polity_code = "ZZZ-1900-1990",
      item_prod_code = 15L,
      harvested_area_ha = 50
    )
  )
  testthat::expect_warning(
    out_warn <- suppressMessages(
      whep:::.sci_engine_crops(1961L, union_grid, inputs_unplaced)
    ),
    class = "whep_sci_unplaced_crop_area"
  )
  testthat::expect_equal(
    sum(out_warn$rainfed_ha + out_warn$irrigated_ha),
    125,
    tolerance = 1e-9
  )
})

testthat::test_that("build_soil_carbon_inputs handles non-2015 year with 2015-stamped snapshot grid", {
  pol_data <- .sci_polity_fixture_data()
  pol_data$npp$year <- 1990L
  pol_data$manure$year <- 1990L
  pol_data$harvested_area$year <- 1990L
  pol_data$country_grid$year <- 2015L
  pol_data$crop_patterns <- NULL
  pol_data$gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 0.25, "ESP-1800-2025", "15",            1990L, 30,          0,
    0.75, 0.25, "ESP-1800-2025", "15",            1990L, 10,          0,
    0.25, 0.25, "ESP-1800-2025", "27",            1990L, 5,           0,
    0.75, 0.25, "ESP-1800-2025", "27",            1990L, 15,          0
  )
  pol_data$manure <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use, ~crop, ~source_stream,
    ~applied_n, ~applied_c, ~over_cap,
    1990L, "ESP-1800-2025", "0.25_0.25", "Cropland", "15", "collected", 2.0, 20, FALSE,
    1990L, "ESP-1800-2025", "0.25_0.25", "Cropland", "27", "collected", 0.4, 4,  FALSE
  )

  out <- suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "grid",
      years = 1990L,
      data = pol_data,
      method_crop_weights = "spatialized",
      method_unspatialized = "fodder_pattern",
      method_manure_placement = "livestock"
    )
  ))
  testthat::expect_identical(unique(out$year), 1990L)
  expected_c <- sum(pol_data$npp$residue_soil_c_t) +
    sum(pol_data$npp$root_c_t) +
    sum(pol_data$npp$weed_npp_c_t) +
    24
  testthat::expect_equal(
    sum(out$total_c_input_mgc_ha_yr * out$crop_area_ha),
    expected_c,
    tolerance = 1e-10
  )

  # Verify .sci_cell_intake() never receives a stale year = 2015L grid label
  seen_grids <- list()
  testthat::local_mocked_bindings(
    .sci_cell_intake_context = function(years) list(production = NULL),
    .sci_cell_applied = function(yr, d, cell_area) {
      seen_grids[[as.character(yr)]] <<- d$country_grid
      tibble::tibble(
        year = integer(),
        territory = character(),
        sub_territory = character(),
        land_use = character(),
        crop = character(),
        applied_n = numeric(),
        applied_c = numeric(),
        over_cap = logical()
      )
    },
    .package = "whep"
  )
  pol_data_intake <- pol_data
  pol_data_intake$manure <- NULL
  suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "grid",
      years = 1990L,
      data = pol_data_intake,
      method_crop_weights = "spatialized",
      method_unspatialized = "fodder_pattern",
      method_manure_placement = "livestock"
    )
  ))
  testthat::expect_false("year" %in% names(seen_grids[["1990"]]))

  # Unfolded multi-year polycell_support places 1990 on F228 and 1992 on RUS+UKR
  unfolded_sup <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,     ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha,
    37.75, 55.75, "F228-1945-1991",       1945L,     1991L,        100000,          100000,         90000,
    30.25, 50.25, "F228-1945-1991",       1945L,     1991L,        100000,          100000,         90000,
    37.75, 55.75, "RUS-1991-2014",        1991L,     2014L,        100000,          100000,         90000,
    30.25, 50.25, "UKR-1991-2014",        1991L,     2014L,        100000,          100000,         90000
  )
  diss_data <- list(
    npp = tibble::tribble(
      ~polity_code,     ~item_prod_code, ~year, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t, ~residue_soil_n_t, ~root_n_t,
      "F228-1945-1991", "15",            1990L, 100,               40,        0,             2.0,               0.8,
      "RUS-1991-2014",  "15",            1992L,  60,               24,        0,             1.2,               0.5,
      "UKR-1991-2014",  "15",            1992L,  40,               16,        0,             0.8,               0.3
    ),
    harvested_area = tibble::tribble(
      ~polity_code,     ~item_prod_code, ~year, ~faostat_area_ha,
      "F228-1945-1991", "15",            1990L, 100,
      "RUS-1991-2014",  "15",            1992L,  60,
      "UKR-1991-2014",  "15",            1992L,  40
    ),
    country_grid = unfolded_sup,
    crop_patterns = tibble::tribble(
      ~lon,  ~lat,  ~item_prod_code, ~crop_area_ha,
      37.75, 55.75, "15",            60,
      30.25, 50.25, "15",            40
    ),
    residue_humification = whep::residue_humification
  )
  seen_grids <- list()
  out_diss <- suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "grid",
      years = c(1990L, 1992L),
      data = diss_data,
      method_crop_weights = "static",
      method_unspatialized = "reallocate",
      method_manure_placement = "livestock"
    )
  ))
  testthat::expect_identical(unique(seen_grids[["1990"]]$year), 1990L)
  testthat::expect_identical(
    unique(seen_grids[["1990"]]$polity_code),
    "F228-1945-1991"
  )
  testthat::expect_identical(unique(seen_grids[["1992"]]$year), 1992L)
  testthat::expect_setequal(
    unique(seen_grids[["1992"]]$polity_code),
    c("RUS-1991-2014", "UKR-1991-2014")
  )
  testthat::expect_equal(
    sum(out_diss$total_c_input_mgc_ha_yr * out_diss$crop_area_ha),
    sum(diss_data$npp$residue_soil_c_t + diss_data$npp$root_c_t),
    tolerance = 1e-10
  )
})

testthat::test_that("turnkey build_soil_carbon_inputs reads overlap support so MAR-XESH excludes Western Sahara (#1812, #1816)", {
  sup <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,         ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha, ~support_role,
    -5.25,  33.75, "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -5.25,  33.75, "MAR-XESH-1975-2025",       1975L,     2025L,        100000,          100000,        100000, "overlap",
    -13.25, 24.25, "MAR-1979-2025",            1979L,     2025L,        100000,          100000,        100000, "partition",
    -13.25, 24.25, "ESH-1975-2025",            1975L,     2025L,        100000,          100000,        100000, "partition"
  )
  seen_role <- NULL
  testthat::local_mocked_bindings(
    read_polycell_support = function(..., role = "partition") {
      seen_role <<- role
      if (identical(role, "all")) {
        sup
      } else {
        dplyr::filter(sup, .data$support_role != "overlap")
      }
    },
    .package = "whep"
  )

  data <- list(
    npp = tibble::tribble(
      ~polity_code,         ~item_prod_code, ~year, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t, ~residue_soil_n_t, ~root_n_t,
      "MAR-XESH-1975-2025", "15",            2020L, 60,                40,        0,             1.2,               0.8,
      "ESH-1975-2025",      "15",            2020L, 30,                20,        0,             0.6,               0.4
    ),
    manure = tibble::tribble(
      ~year, ~territory,           ~sub_territory, ~land_use, ~crop, ~applied_c, ~applied_n,
      2020L, "MAR-XESH-1975-2025", NA,             "Cropland", "15", 10,         0.5,
      2020L, "ESH-1975-2025",      NA,             "Cropland", "15", 5,          0.25
    ),
    harvested_area = tibble::tribble(
      ~polity_code,         ~item_prod_code, ~year, ~faostat_area_ha,
      "MAR-XESH-1975-2025", "15",            2020L, 100,
      "ESH-1975-2025",      "15",            2020L, 50
    ),
    crop_patterns = tibble::tribble(
      ~lon,   ~lat,  ~item_prod_code, ~crop_area_ha,
      -5.25,  33.75, "15",            100,
      -13.25, 24.25, "15",            50
    ),
    residue_humification = whep::residue_humification
  )

  out <- suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "grid",
      years = 2020L,
      data = data,
      method_crop_weights = "static",
      method_unspatialized = "reallocate",
      method_manure_placement = "crop_area"
    )
  ))
  testthat::expect_identical(seen_role, "all")
  mar_rows <- dplyr::filter(out, .data$polity_code == "MAR-XESH-1975-2025")
  esh_rows <- dplyr::filter(out, .data$polity_code == "ESH-1975-2025")
  # Morocco carbon lands ONLY on (-5.25, 33.75), never on Western Sahara (-13.25)
  testthat::expect_equal(mar_rows$lon, -5.25)
  testthat::expect_equal(esh_rows$lon, -13.25)
  testthat::expect_equal(
    mar_rows$total_c_input_mgc_ha_yr * mar_rows$crop_area_ha,
    110,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    esh_rows$total_c_input_mgc_ha_yr * esh_rows$crop_area_ha,
    55,
    tolerance = 1e-10
  )
})

testthat::test_that("pre-1961 build_soil_carbon_inputs passes irrigated water check and places carved polities (#1860, #1862)", {
  sup <- tibble::tribble(
    ~lon,   ~lat,  ~polity_code,       ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha, ~support_role,
    # Somalia: BSS (0 irrig) + ITS (irrigated)
    45.25,   9.75, "BSS-1884-1960",          1884L,     1960L,        100000,          100000,        100000, "partition",
    45.25,   2.25, "ITS-1908-1960",          1908L,     1960L,        100000,          100000,        100000, "partition",
    # USSR + coastal Estonia (0 irrig) + interior USSR (irrigated) for 1940 & 1960
    24.75,  59.25, "F228-1940-1945",         1940L,     1945L,        100000,           40000,         40000, "partition",
    24.75,  59.25, "EST-1940-1945",          1940L,     1945L,        100000,           40000,         40000, "partition",
    37.75,  55.75, "F228-1940-1945",         1940L,     1945L,        100000,          100000,        100000, "partition",
    24.75,  59.25, "F228-1945-1991",         1945L,     1991L,        100000,           40000,         40000, "partition",
    24.75,  59.25, "EST-1945-1991",          1945L,     1991L,        100000,           40000,         40000, "partition",
    37.75,  55.75, "F228-1945-1991",         1945L,     1991L,        100000,          100000,        100000, "partition",
    # British India + PAK-1937-1947 in 1940; India, BGD, PAK-WP split after 1947
    77.25,  28.75, "IND-1937-1947",          1937L,     1947L,        100000,          100000,        100000, "partition",
    77.25,  28.75, "IND-1947-1949",          1947L,     1949L,        100000,          100000,        100000, "partition",
    77.25,  28.75, "IND-1949-2025",          1949L,     2025L,        100000,          100000,        100000, "partition",
    74.25,  31.75, "IND-1937-1947",          1937L,     1947L,        100000,          100000,        100000, "partition",
    74.25,  31.75, "PAK-1937-1947",          1937L,     1947L,        100000,          100000,        100000, "partition",
    74.25,  31.75, "PAK-1949-1971",          1949L,     1971L,        100000,          100000,        100000, "partition",
    74.25,  31.75, "PAK-WP-1949-1971",       1949L,     1971L,        100000,          100000,        100000, "overlap",
    90.25,  23.75, "IND-1937-1947",          1937L,     1947L,        100000,          100000,        100000, "partition",
    90.25,  23.75, "PAK-1937-1947",          1937L,     1947L,        100000,          100000,        100000, "partition",
    90.25,  23.75, "BGD-1947-1971",          1947L,     1971L,        100000,          100000,        100000, "partition",
    90.25,  23.75, "PAK-1947-1949",          1947L,     1949L,        100000,          100000,        100000, "partition"
  )

  eng <- list(
    country_areas = tibble::tribble(
      ~year, ~polity_code,       ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
      1940L, "SOM-1960-2025",    15L,             50,                 10,
      1940L, "EST-1991-2025",    15L,             20,                  2,
      1940L, "RUS-1991-2014",    15L,             80,                 20,
      1940L, "IND-1949-2025",    15L,             60,                 15,
      1940L, "PAK-WP-1949-1971", 15L,             40,                 25,
      1940L, "BGD-1947-1971",    15L,             30,                  5,
      1960L, "EST-1991-2025",    15L,             20,                  2,
      1960L, "RUS-1991-2014",    15L,             80,                 20
    ),
    crop_patterns = tibble::tribble(
      ~lon,  ~lat,  ~item_prod_code, ~harvest_fraction,
      45.25,  9.75, 15L,             0.5,
      45.25,  2.25, 15L,             0.5,
      24.75, 59.25, 15L,             0.5,
      37.75, 55.75, 15L,             0.5,
      77.25, 28.75, 15L,             0.5,
      74.25, 31.75, 15L,             0.5,
      90.25, 23.75, 15L,             0.5
    ),
    gridded_cropland = tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha, ~irrigated_ha,
      45.25,  9.75, 1940L, 100,           0,
      45.25,  2.25, 1940L, 100,          30,
      24.75, 59.25, 1940L, 100,           0,
      37.75, 55.75, 1940L, 200,          50,
      77.25, 28.75, 1940L, 100,          30,
      74.25, 31.75, 1940L, 100,          50,
      90.25, 23.75, 1940L, 100,          20,
      24.75, 59.25, 1960L, 100,           0,
      37.75, 55.75, 1960L, 200,          50
    )
  )

  testthat::local_mocked_bindings(
    read_polycell_support = function(...) sup,
    .sci_read_engine_inputs = function() eng,
    .package = "whep"
  )

  data_40 <- list(
    npp = tibble::tribble(
      ~polity_code,       ~item_prod_code, ~year, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t, ~residue_soil_n_t, ~root_n_t,
      "SOM-1960-2025",    "15",            1940L, 30,                20,        0,             0.6,               0.4,
      "F228-1945-1991",   "15",            1940L, 60,                40,        0,             1.2,               0.8,
      "IND-1949-2025",    "15",            1940L, 45,                30,        0,             0.9,               0.6,
      "PAK-WP-1949-1971", "15",            1940L, 36,                24,        0,             0.72,              0.48,
      "BGD-1947-1971",    "15",            1940L, 24,                16,        0,             0.48,              0.32
    ),
    harvested_area = tibble::tribble(
      ~polity_code,       ~item_prod_code, ~year, ~faostat_area_ha,
      "SOM-1960-2025",    "15",            1940L, 50,
      "F228-1945-1991",   "15",            1940L, 100,
      "IND-1949-2025",    "15",            1940L, 60,
      "PAK-WP-1949-1971", "15",            1940L, 40,
      "BGD-1947-1971",    "15",            1940L, 30
    ),
    manure = tibble::tibble(
      year = 1940L,
      territory = "SOM-1960-2025",
      sub_territory = NA_character_,
      land_use = "Cropland",
      crop = "15",
      applied_c = 0,
      applied_n = 0
    ),
    residue_humification = whep::residue_humification
  )

  # 1940 succeeds with ZERO whep_polity_input_irrigation errors and places every
  # active polity (including carved BGD + PAK-WP and united SOM + F228).
  out_40 <- suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "grid",
      years = 1940L,
      data = data_40,
      method_crop_weights = "spatialized",
      method_unspatialized = "reallocate",
      method_manure_placement = "crop_area"
    )
  ))
  testthat::expect_setequal(
    unique(out_40$polity_code),
    c(
      "SOM-1960-2025",
      "F228-1945-1991",
      "IND-1949-2025",
      "PAK-WP-1949-1971",
      "BGD-1947-1971"
    )
  )
  # India stays strictly on Delhi (77.25), never bleeding into Lahore or Dhaka.
  testthat::expect_identical(
    unique(dplyr::filter(out_40, .data$polity_code == "IND-1949-2025")$lon),
    77.25
  )
  testthat::expect_identical(
    unique(dplyr::filter(out_40, .data$polity_code == "PAK-WP-1949-1971")$lon),
    74.25
  )
  testthat::expect_identical(
    unique(dplyr::filter(out_40, .data$polity_code == "BGD-1947-1971")$lon),
    90.25
  )
  # Total carbon mass is conserved across all five polities.
  testthat::expect_equal(
    sum(out_40$total_c_input_mgc_ha_yr * out_40$crop_area_ha),
    sum(data_40$npp$residue_soil_c_t + data_40$npp$root_c_t),
    tolerance = 1e-10
  )

  # 1960 with EST-1991-2025 in country_areas + F228-1945-1991 active also passes.
  data_60 <- list(
    npp = tibble::tribble(
      ~polity_code,     ~item_prod_code, ~year, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t, ~residue_soil_n_t, ~root_n_t,
      "F228-1945-1991", "15",            1960L, 60,                40,        0,             1.2,               0.8
    ),
    harvested_area = tibble::tribble(
      ~polity_code,     ~item_prod_code, ~year, ~faostat_area_ha,
      "F228-1945-1991", "15",            1960L, 100
    ),
    manure = tibble::tibble(
      year = 1960L,
      territory = "F228-1945-1991",
      sub_territory = NA_character_,
      land_use = "Cropland",
      crop = "15",
      applied_c = 0,
      applied_n = 0
    ),
    residue_humification = whep::residue_humification
  )
  out_60 <- suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "grid",
      years = 1960L,
      data = data_60,
      method_crop_weights = "spatialized",
      method_unspatialized = "reallocate",
      method_manure_placement = "crop_area"
    )
  ))
  testthat::expect_identical(unique(out_60$polity_code), "F228-1945-1991")
  testthat::expect_equal(
    sum(out_60$total_c_input_mgc_ha_yr * out_60$crop_area_ha),
    100,
    tolerance = 1e-10
  )
})

testthat::test_that(".sci_crop_npp affine probe matches direct evaluation across crops and kinks", {
  # >500 rows with unit area exercises .scip_crop_npp_bucket() across cereal
  # (including rice 27), IPCC-lined non-cereal (236, 116), and other (260, 515)
  # buckets, plus very low yields where the root cap kinks and forces fallback.
  yields <- c(0.001, 0.01, seq(0.5, 10.0, length.out = 26L))
  grid <- tidyr::expand_grid(
    item_prod_code = c("15", "27", "56", "116", "236", "260", "515"),
    year = 2015L,
    region_hanpp = "West Europe",
    water_regime = c("Rainfed", "Irrigated"),
    yield_t_ha = yields
  )
  grid$production_t <- grid$yield_t_ha
  grid$area_ha <- 1

  for (anchor in c("ensemble", "cbs_anchored")) {
    fast <- whep:::.sci_crop_npp(grid, residue_anchor = anchor)
    # Force direct path on every bucket for ground-truth comparison.
    codes <- as.character(grid$item_prod_code)
    cereal <- codes %in% whep:::.residue_cereal_codes()
    lined <- !cereal & codes %in% whep:::.residue_ipcc_line_codes()
    other <- !cereal & !lined
    direct <- dplyr::bind_rows(
      whep:::.scip_crop_npp_direct(
        grid[cereal, , drop = FALSE],
        "cereal",
        anchor
      ),
      whep:::.scip_crop_npp_direct(
        grid[lined, , drop = FALSE],
        "lined",
        anchor
      ),
      whep:::.scip_crop_npp_direct(grid[other, , drop = FALSE], "other", anchor)
    )
    testthat::expect_identical(names(fast), names(direct))
    testthat::expect_identical(nrow(fast), nrow(direct))
    testthat::expect_equal(fast, direct, tolerance = 1e-12)
  }
})

testthat::test_that("wide gridding preserves mass, nitrogen, manure-only cells, and restricted provenance", {
  npp <- tibble::tribble(
    ~polity_code, ~item_prod_code, ~year, ~residue_soil_c_t, ~root_c_t,
    ~weed_npp_c_t, ~residue_soil_n_t, ~root_n_t,
    "ESP-1978-2025", "15", 2015L, 60, 40, 10, 1.5, 1.0,
    "ESP-1978-2025", "221", 2015L, 30, 20, 0, NA_real_, 0.5
  )
  ha <- tibble::tribble(
    ~polity_code, ~item_prod_code, ~year, ~faostat_area_ha,
    "ESP-1978-2025", "15", 2015L, 100,
    "ESP-1978-2025", "221", 2015L, 50,
    "ESP-1978-2025", "27", 2015L, 25
  )
  cg <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~cell_area_frac,
    -3.75, 40.25, "ESP-1978-2025", 1,
    -3.25, 40.25, "ESP-1978-2025", 1
  )
  gc <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    -3.75, 40.25, "ESP-1978-2025", "15", 2015L, 60, 20,
    -3.25, 40.25, "ESP-1978-2025", "15", 2015L, 20, 0,
    -3.75, 40.25, "ESP-1978-2025", "27", 2015L, 0, 25
  )
  manure_cell <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~applied_c, ~applied_n,
    2015L, "ESP-1978-2025", "-3.75_40.25", "Cropland", "15", 12, 1.2,
    2015L, "ESP-1978-2025", "-3.75_40.25", "Cropland", "27", 5, NA_real_
  )
  npp_restricted <- whep::whep_carry_access(
    npp,
    whep:::.mark_access(tibble::tibble(x = 1), "restricted")
  )
  out_grid <- suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "grid",
      years = 2015L,
      method_unspatialized = "reallocate",
      method_crop_weights = "spatialized",
      method_manure_placement = "livestock",
      data = list(
        npp = npp_restricted,
        manure = manure_cell,
        country_grid = cg,
        gridded_crops = gc,
        harvested_area = ha,
        residue_humification = whep::residue_humification
      )
    )
  ))
  testthat::expect_identical(whep::whep_data_access(out_grid), "restricted")
  # Manure-only crop 27 row survives with zero residue/root and NA input_cn.
  c27 <- out_grid[out_grid$item_prod_code == "27", , drop = FALSE]
  testthat::expect_identical(nrow(c27), 1L)
  testthat::expect_equal(c27$manure_c_mgc_ha_yr * c27$crop_area_ha, 5)
  testthat::expect_true(is.na(c27$input_cn))
  # Total carbon mass across all three crops equals NPP + applied manure.
  testthat::expect_equal(
    sum(out_grid$total_c_input_mgc_ha_yr * out_grid$crop_area_ha),
    110 + 50 + 12 + 5,
    tolerance = 1e-12
  )
  # Polity resolution under crop_area shortcut conserves exact polity mass.
  manure_nat <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~land_use, ~crop, ~applied_c, ~applied_n,
    2015L, "ESP-1978-2025", NA_character_, "Cropland", "Wheat", 20, 2.0
  )
  out_pol <- suppressWarnings(suppressMessages(
    whep::build_soil_carbon_inputs(
      resolution = "polity",
      years = 2015L,
      method_unspatialized = "reallocate",
      method_crop_weights = "spatialized",
      method_manure_placement = "crop_area",
      data = list(
        npp = npp,
        manure = manure_nat,
        country_grid = cg,
        gridded_crops = gc,
        harvested_area = ha,
        residue_humification = whep::residue_humification
      )
    )
  ))
  testthat::expect_equal(
    sum(out_pol$total_c_input_mgc_ha_yr * out_pol$crop_area_ha),
    110 + 50 + 20,
    tolerance = 1e-12
  )
})

testthat::test_that("soil carbon inputs obey degree-1 scaling, humification bounds, and zero-input invariants", {
  base_data <- .sci_polity_fixture_data()
  base_data$npp <- base_data$npp[seq_len(2L), ]
  base_data$harvested_area <- base_data$harvested_area[seq_len(2L), ]
  base_data$crop_patterns <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction, ~crop_area_ha,
    0.25, 0.25, "15", 0.75, 30,
    0.75, 0.25, "15", 0.25, 10,
    0.25, 0.25, "27", 0.25, 5,
    0.75, 0.25, "27", 0.75, 15
  )

  k <- 3.5
  scaled_data <- base_data
  scaled_data$npp <- base_data$npp |>
    dplyr::mutate(
      residue_soil_c_t = .data$residue_soil_c_t * k,
      root_c_t = .data$root_c_t * k,
      weed_npp_c_t = .data$weed_npp_c_t * k,
      residue_soil_n_t = .data$residue_soil_n_t * k,
      root_n_t = .data$root_n_t * k
    )
  scaled_data$manure <- base_data$manure |>
    dplyr::mutate(
      applied_c = .data$applied_c * k,
      applied_n = .data$applied_n * k
    )

  for (res in c("grid", "polity")) {
    out_1 <- .sci_static(resolution = res, data = base_data)
    out_k <- .sci_static(resolution = res, data = scaled_data)

    # Non-negativity on all physical quantities and zero selfref leak.
    testthat::expect_null(attr(out_1, ".internal.selfref"))
    nonneg_cols <- c(
      "crop_area_ha",
      "residue_c_mgc_ha_yr",
      "root_c_mgc_ha_yr",
      "weed_c_mgc_ha_yr",
      "manure_c_mgc_ha_yr",
      "total_c_input_mgc_ha_yr",
      "input_n_mgn_ha_yr",
      "humified_fraction"
    )
    for (col in nonneg_cols) {
      testthat::expect_true(all(out_1[[col]] >= 0))
    }

    # Exact linear scaling of all per-ha carbon and nitrogen rates; area,
    # C:N ratio, and humified fraction remain strictly invariant.
    rate_cols <- c(
      "residue_c_mgc_ha_yr",
      "root_c_mgc_ha_yr",
      "weed_c_mgc_ha_yr",
      "manure_c_mgc_ha_yr",
      "total_c_input_mgc_ha_yr",
      "input_n_mgn_ha_yr",
      "residue_n_mgn_ha_yr",
      "root_n_mgn_ha_yr"
    )
    for (col in rate_cols) {
      testthat::expect_equal(out_k[[col]], out_1[[col]] * k, tolerance = 1e-12)
    }
    testthat::expect_equal(out_k$crop_area_ha, out_1$crop_area_ha)
    testthat::expect_equal(out_k$input_cn, out_1$input_cn, tolerance = 1e-12)
    testthat::expect_equal(
      out_k$humified_fraction,
      out_1$humified_fraction,
      tolerance = 1e-12
    )

    # Humified fraction lies strictly inside the convex hull [min(h), max(h)].
    h_vals <- whep::residue_humification$humified_fraction[
      whep::residue_humification$input_type %in%
        c("crop_residue", "root", "weed", "manure")
    ]
    testthat::expect_true(all(
      out_1$humified_fraction >= min(h_vals) - 1e-12 &
        out_1$humified_fraction <= max(h_vals) + 1e-12
    ))
  }

  # Single-component purity: when only one component is positive, humified
  # fraction equals that exact component's coefficient.
  rh <- whep::residue_humification
  pure_cases <- list(
    list(type = "crop_residue", res = 50, rt = 0, wd = 0, mn = 0),
    list(type = "root", res = 0, rt = 50, wd = 0, mn = 0),
    list(type = "weed", res = 0, rt = 0, wd = 50, mn = 0),
    list(type = "manure", res = 0, rt = 0, wd = 0, mn = 50)
  )
  for (pc in pure_cases) {
    d_p <- base_data
    d_p$npp <- d_p$npp[1L, ] |>
      dplyr::mutate(
        residue_soil_c_t = pc$res,
        root_c_t = pc$rt,
        weed_npp_c_t = pc$wd
      )
    d_p$manure <- d_p$manure[1L, ] |> dplyr::mutate(applied_c = pc$mn)
    out_p <- suppressWarnings(.sci_static(resolution = "polity", data = d_p))
    exp_h <- rh$humified_fraction[rh$input_type == pc$type]
    testthat::expect_equal(out_p$humified_fraction, exp_h, tolerance = 1e-12)
  }

  # All-zero components produce 0 total C, 0 humified_fraction (never NaN),
  # and NA input_cn (never Inf/NaN).
  d_zero <- base_data
  d_zero$npp <- d_zero$npp[1L, ] |>
    dplyr::mutate(
      residue_soil_c_t = 0,
      root_c_t = 0,
      weed_npp_c_t = 0,
      residue_soil_n_t = 0,
      root_n_t = 0
    )
  d_zero$manure <- d_zero$manure[1L, ] |>
    dplyr::mutate(applied_c = 0, applied_n = 0)
  out_z <- suppressWarnings(.sci_static(resolution = "grid", data = d_zero))
  testthat::expect_true(all(out_z$total_c_input_mgc_ha_yr == 0))
  testthat::expect_true(all(out_z$humified_fraction == 0))
  testthat::expect_true(all(is.na(out_z$input_cn)))
})

testthat::test_that("multi-polity border cells conserve C, N, area, and humification between grid and polity", {
  # Border cell (0.25, 0.25) split 60/40 between ESP and FRA; interior cell
  # (0.75, 0.25) is 100% ESP.
  d_border <- list(
    npp = tibble::tribble(
      ~polity_code,    ~item_prod_code, ~year, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t, ~residue_soil_n_t, ~root_n_t,
      "ESP-1800-2025", "15",            2020L, 60,                40,        10,            1.5,               1.0,
      "FRA-1962-2025", "15",            2020L, 30,                15,        5,             0.75,              0.5
    ),
    manure = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~land_use, ~crop, ~applied_c, ~applied_n,
      2020L, "ESP-1800-2025", "0.25_0.25",    "Cropland", "15", 20,         2.0,
      2020L, "FRA-1962-2025", "0.25_0.25",    "Cropland", "15", 10,         1.0
    ),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~cell_area_frac,
      0.25, 0.25, "ESP-1800-2025", 0.6,
      0.25, 0.25, "FRA-1962-2025", 0.4,
      0.75, 0.25, "ESP-1800-2025", 1.0
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction, ~crop_area_ha,
      0.25, 0.25, "15",            0.5,               100,
      0.75, 0.25, "15",            0.5,               40
    ),
    fodder_patterns = .sci_fodder_fixture(),
    harvested_area = tibble::tribble(
      ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
      "ESP-1800-2025", "15",            2020L, 100,
      "FRA-1962-2025", "15",            2020L, 40
    ),
    residue_humification = whep::residue_humification
  )

  # Livestock placement: cell-specific manure differs across ESP's two cells,
  # yet polity resolution must exactly conserve area, C, N, and C-weighted
  # humified fraction from grid resolution with zero cross-polity leakage.
  g_liv <- whep::build_soil_carbon_inputs(
    resolution = "grid",
    data = d_border,
    method_crop_weights = "static",
    method_unspatialized = "drop",
    method_manure_placement = "livestock"
  )
  p_liv <- whep::build_soil_carbon_inputs(
    resolution = "polity",
    data = d_border,
    method_crop_weights = "static",
    method_unspatialized = "drop",
    method_manure_placement = "livestock"
  )

  agg_g <- g_liv |>
    dplyr::mutate(
      c_mass = .data$total_c_input_mgc_ha_yr * .data$crop_area_ha,
      n_mass = .data$input_n_mgn_ha_yr * .data$crop_area_ha,
      hum_c = .data$humified_fraction * .data$c_mass
    ) |>
    dplyr::summarise(
      area = sum(.data$crop_area_ha),
      c_mass = sum(.data$c_mass),
      n_mass = sum(.data$n_mass),
      hum = sum(.data$hum_c) / sum(.data$c_mass),
      .by = "polity_code"
    ) |>
    dplyr::arrange(.data$polity_code)
  p_ord <- dplyr::arrange(p_liv, .data$polity_code)

  testthat::expect_equal(p_ord$crop_area_ha, agg_g$area, tolerance = 1e-12)
  testthat::expect_equal(
    p_ord$total_c_input_mgc_ha_yr * p_ord$crop_area_ha,
    agg_g$c_mass,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    p_ord$input_n_mgn_ha_yr * p_ord$crop_area_ha,
    agg_g$n_mass,
    tolerance = 1e-12
  )
  testthat::expect_equal(p_ord$humified_fraction, agg_g$hum, tolerance = 1e-12)
  # ESP gets 110 + 20 = 130 Mg C; FRA gets 50 + 10 = 60 Mg C.
  testthat::expect_equal(agg_g$c_mass, c(130, 60), tolerance = 1e-12)

  # Single-cell polity (FRA) has identical numeric columns at grid and polity.
  fra_g <- g_liv[g_liv$polity_code == "FRA-1962-2025", ]
  fra_p <- p_liv[p_liv$polity_code == "FRA-1962-2025", ]
  testthat::expect_identical(nrow(fra_g), 1L)
  testthat::expect_equal(
    fra_g$total_c_input_mgc_ha_yr,
    fra_p$total_c_input_mgc_ha_yr
  )
  testthat::expect_equal(fra_g$humified_fraction, fra_p$humified_fraction)
  testthat::expect_equal(fra_g$input_cn, fra_p$input_cn)

  # Duplicate NPP rows for the same (polity_code, item_prod_code, year) sum
  # additively without losing or inflating area.
  d_dup <- d_border
  d_dup$manure$sub_territory <- NA_character_
  d_dup$npp <- dplyr::bind_rows(d_dup$npp, d_dup$npp[1L, ])
  out_dup <- whep::build_soil_carbon_inputs(
    resolution = "polity",
    data = d_dup,
    method_crop_weights = "static",
    method_unspatialized = "drop",
    method_manure_placement = "crop_area"
  )
  esp_dup <- out_dup[out_dup$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(esp_dup$crop_area_ha, 100)
  testthat::expect_equal(
    esp_dup$total_c_input_mgc_ha_yr * esp_dup$crop_area_ha,
    2 * 110 + 20,
    tolerance = 1e-12
  )
})

testthat::test_that("soil carbon inputs enforce validation guards, warnings, and method choices", {
  pol_data <- .sci_polity_fixture_data()

  # residue_anchor = "cbs_anchored" with pre-computed data$npp aborts.
  testthat::expect_error(
    whep::build_soil_carbon_inputs(
      data = pol_data,
      method_crop_weights = "static",
      method_manure_placement = "crop_area",
      residue_anchor = "cbs_anchored"
    ),
    class = "whep_sci_residue_anchor_conflict"
  )

  # Invalid enum arguments abort cleanly.
  testthat::expect_error(
    whep::build_soil_carbon_inputs(resolution = "county", data = pol_data),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_soil_carbon_inputs(
      method_manure_placement = "uniform",
      data = pol_data
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::build_soil_carbon_inputs(
      residue_anchor = "custom",
      data = pol_data
    ),
    class = "rlang_error"
  )

  # National manure (sub_territory = NA) under livestock placement aborts.
  testthat::expect_error(
    whep::build_soil_carbon_inputs(
      data = pol_data,
      method_crop_weights = "static",
      method_manure_placement = "livestock"
    ),
    class = "whep_sci_manure_grain_mismatch"
  )

  # Duplicate (lon, lat, polity_code) in country_grid aborts.
  d_dup_cg <- pol_data
  d_dup_cg$country_grid <- dplyr::bind_rows(
    pol_data$country_grid,
    pol_data$country_grid[1L, ]
  )
  testthat::expect_error(
    .sci_static(resolution = "grid", data = d_dup_cg),
    class = "whep_polity_grid_duplicate"
  )

  # Missing or duplicated residue_humification input_type aborts.
  rh_miss <- dplyr::filter(
    whep::residue_humification,
    .data$input_type != "weed"
  )
  rh_dup <- dplyr::bind_rows(
    whep::residue_humification,
    whep::residue_humification[1L, ]
  )
  testthat::expect_error(
    whep:::.sci_humification_lookup(rh_miss),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.sci_humification_lookup(rh_dup),
    class = "rlang_error"
  )

  # Ambiguous manure crop name ("fallow" maps to 3003 & Fallow) aborts,
  # while padded unambiguous names trim and resolve cleanly.
  testthat::expect_error(
    whep:::.sci_manure_crop_prod_code("fallow"),
    class = "rlang_error"
  )
  testthat::expect_identical(
    whep:::.sci_manure_crop_prod_code(c("  Wheat  ", " 15 ")),
    c("15", "15")
  )

  # Cropland manure with NA crop warns when applied_c > 0, silent on 0 or grassland.
  m_drop <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_c,
    2020L, "ESP-1800-2025", NA_character_,  "Cropland", NA,    15
  )
  testthat::expect_warning(
    res_drop <- whep:::.sci_manure_components(m_drop),
    "no crop and is dropped"
  )
  testthat::expect_identical(nrow(res_drop), 0L)

  m_silent <- tibble::tribble(
    ~year, ~territory,      ~sub_territory, ~land_use,   ~crop, ~applied_c,
    2020L, "ESP-1800-2025", NA_character_,  "Cropland",  NA,    0,
    2020L, "ESP-1800-2025", NA_character_,  "Grassland", NA,    25
  )
  testthat::expect_no_warning(
    res_silent <- whep:::.sci_manure_components(m_silent)
  )
  testthat::expect_identical(nrow(res_silent), 0L)

  # Zero-weed warning fires when weed_npp_c_t is all zero/NA.
  rlang::reset_warning_verbosity("sci_zero_weeds")
  testthat::expect_warning(
    whep:::.sci_warn_zero_weeds(tibble::tibble(weed_npp_c_t = c(0, NA_real_))),
    "Weed carbon is zero"
  )
  testthat::expect_no_warning(
    whep:::.sci_warn_zero_weeds(tibble::tibble(weed_npp_c_t = c(0, 1)))
  )

  # Supplying both crop_patterns and gridded_crops under "spatialized" is allowed
  # and uses gridded_crops.
  d_both <- pol_data
  d_both$npp <- d_both$npp[1L, ]
  d_both$manure <- d_both$manure[1L, ]
  d_both$harvested_area <- d_both$harvested_area[1L, ]
  d_both$gridded_crops <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 0.25, "ESP-1800-2025", "15",            2020L, 10,          0,
    0.75, 0.25, "ESP-1800-2025", "15",            2020L, 30,          0
  )
  out_both <- .sci_crop_area_build(
    resolution = "grid",
    data = d_both,
    method_crop_weights = "spatialized",
    method_unspatialized = "drop"
  )
  testthat::expect_equal(
    out_both$crop_area_ha[out_both$lon == 0.25],
    10
  )
  testthat::expect_identical(unique(out_both$method_residue_anchor), "supplied")
})

testthat::test_that("build_soil_carbon_inputs threads years and residue_anchor into mocked default readers", {
  seen <- new.env(parent = emptyenv())
  seen$npp_years <- NULL
  seen$npp_anchor <- NULL
  seen$ha_years <- NULL
  seen$man_anchor <- NULL
  testthat::local_mocked_bindings(
    .sci_read_npp = function(years = NULL, residue_anchor = "ensemble") {
      seen$npp_years <- years
      seen$npp_anchor <- residue_anchor
      tibble::tribble(
        ~polity_code,    ~item_prod_code, ~year, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t, ~residue_soil_n_t, ~root_n_t,
        "ESP-1800-2025", "15",            2020L, 60,                40,        10,            1.2,               0.8
      )
    },
    .sci_read_harvested_area = function(years = NULL) {
      seen$ha_years <- years
      tibble::tribble(
        ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
        "ESP-1800-2025", "15",            2020L, 40
      )
    },
    .sci_read_manure = function(years = NULL, residue_anchor = "ensemble") {
      seen$man_anchor <- residue_anchor
      tibble::tribble(
        ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_c, ~applied_n,
        2020L, "ESP-1800-2025", NA_character_,  "Cropland", "15",  20,         1.6
      )
    },
    .sci_read_crop_patterns = function() {
      tibble::tribble(
        ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
        0.25, 0.25, "15",            30,
        0.75, 0.25, "15",            10
      )
    },
    read_polycell_support = function(..., role = "partition") {
      tibble::tribble(
        ~lon, ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~polity_area_ha, ~land_area_ha, ~support_role,
        0.25, 0.25, "ESP-1800-2025", 1800L,       2025L,     100000,        100000,          100000,        "partition",
        0.75, 0.25, "ESP-1800-2025", 1800L,       2025L,     100000,        100000,          100000,        "partition"
      )
    },
    .package = "whep"
  )

  out <- whep::build_soil_carbon_inputs(
    resolution = "polity",
    years = 2020L,
    method_crop_weights = "static",
    method_unspatialized = "drop",
    method_manure_placement = "crop_area",
    residue_anchor = "cbs_anchored"
  )

  testthat::expect_identical(seen$npp_years, 2020L)
  testthat::expect_identical(seen$ha_years, 2020L)
  testthat::expect_identical(seen$npp_anchor, "cbs_anchored")
  testthat::expect_identical(seen$man_anchor, "cbs_anchored")
  testthat::expect_identical(out$method_residue_anchor, "cbs_anchored")
  testthat::expect_equal(out$total_c_input_mgc_ha_yr * out$crop_area_ha, 130)
})

testthat::test_that("data.table inputs keep parity/immutability and restricted provenance propagates from every slot", {
  base_d <- list(
    npp = tibble::tribble(
      ~polity_code,    ~item_prod_code, ~year, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t, ~residue_soil_n_t, ~root_n_t,
      "ESP-1800-2025", "15",            2020L, 60,                40,        10,            1.2,               0.8
    ),
    manure = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_c, ~applied_n,
      2020L, "ESP-1800-2025", NA_character_,  "Cropland", "15",  20,         1.6
    ),
    country_grid = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~cell_area_frac,
      0.25, 0.25, "ESP-1800-2025", 1,
      0.75, 0.25, "ESP-1800-2025", 1
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction, ~crop_area_ha,
      0.25, 0.25, "15",            0.75,              30,
      0.75, 0.25, "15",            0.25,              10
    ),
    fodder_patterns = .sci_fodder_fixture(),
    harvested_area = tibble::tribble(
      ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
      "ESP-1800-2025", "15",            2020L, 40
    ),
    residue_humification = whep::residue_humification
  )
  ref <- .sci_static(resolution = "grid", data = base_d)

  # data.table inputs on npp, manure, crop_patterns, harvested_area,
  # residue_humification match tibble output identically without mutation.
  dt_slots <- c(
    "npp",
    "manure",
    "crop_patterns",
    "harvested_area",
    "residue_humification"
  )
  d_dt <- base_d
  snaps <- list()
  for (nm in dt_slots) {
    d_dt[[nm]] <- data.table::as.data.table(base_d[[nm]])
    snaps[[nm]] <- serialize(d_dt[[nm]], NULL)
  }
  out_dt <- .sci_static(resolution = "grid", data = d_dt)
  testthat::expect_identical(out_dt, ref)
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  for (nm in dt_slots) {
    testthat::expect_identical(serialize(d_dt[[nm]], NULL), snaps[[nm]])
  }

  # Restricted provenance propagates from EVERY slot in data (both via
  # whep_carry_access and via a raw data_access = "restricted" column).
  for (nm in names(base_d)) {
    d_carried <- base_d
    d_carried[[nm]] <- whep::whep_carry_access(
      base_d[[nm]],
      tibble::tibble(data_access = "restricted")
    )
    out_c <- .sci_static(resolution = "grid", data = d_carried)
    testthat::expect_identical(whep::whep_data_access(out_c), "restricted")

    d_col <- base_d
    d_col[[nm]] <- dplyr::mutate(base_d[[nm]], data_access = "restricted")
    out_col <- .sci_static(resolution = "grid", data = d_col)
    testthat::expect_identical(whep::whep_data_access(out_col), "restricted")
  }
})

testthat::test_that("soil carbon helpers handle zero-area, NA, duplicate, empty, and affine fallback edges", {
  # .sci_spatialized_weights filters out zero/NA area cells and normalizes to 1.
  gc_mix <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 0.25, "ESP-1800-2025", "15",            2020L, 30,          0,
    0.75, 0.25, "ESP-1800-2025", "15",            2020L, 0,           0,
    1.25, 0.25, "ESP-1800-2025", "15",            2020L, NA_real_,    10,
    1.75, 0.25, "ESP-1800-2025", "15",            2020L, 10,          0
  )
  w_mix <- whep:::.sci_spatialized_weights(gc_mix)
  testthat::expect_identical(nrow(w_mix), 2L)
  testthat::expect_equal(sum(w_mix$area_weight), 1)
  testthat::expect_equal(w_mix$area_weight, c(0.75, 0.25))

  w_zero <- whep:::.sci_spatialized_weights(gc_mix[2L, ])
  testthat::expect_identical(nrow(w_zero), 0L)

  # .sci_areas_to_polity handles 0-row input and sums duplicate rows.
  empty_ca <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = character(),
    harvested_area_ha = numeric()
  )
  testthat::expect_identical(nrow(whep:::.sci_areas_to_polity(empty_ca)), 0L)

  dup_ca <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2020L, "ESP-1800-2025", "15",            30,                 5,
    2020L, "ESP-1800-2025", "15",            20,                 10
  )
  agg_ca <- whep:::.sci_areas_to_polity(
    dup_ca,
    support_polities = "ESP-1800-2025",
    years = 2020L
  )
  testthat::expect_identical(nrow(agg_ca), 1L)
  testthat::expect_equal(agg_ca$harvested_area_ha, 50)
  testthat::expect_equal(agg_ca$irrigated_area_ha, 15)

  # .sci_harvested_area and .sci_manure_crop_layer drop NA/0 sums, sum
  # duplicate ha rows, and handle 0-row inputs cleanly.
  pp_edge <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~item_cbs_code, ~live_anim_code, ~year, ~unit, ~value,
    "ESP-1800-2025", 15,              2511L,          NA,              2000L, "ha",  NA_real_,
    "ESP-1800-2025", 27,              2807L,          NA,              2000L, "ha",  0,
    "ESP-1800-2025", 56,              2514L,          NA,              2000L, "ha",  10,
    "ESP-1800-2025", 56,              2514L,          NA,              2000L, "ha",  15
  )
  ha_edge <- whep:::.sci_harvested_area(pp_edge)
  testthat::expect_identical(ha_edge$item_prod_code, "56")
  testthat::expect_equal(ha_edge$faostat_area_ha, 25)
  testthat::expect_identical(
    nrow(whep:::.sci_harvested_area(pp_edge[0L, ])),
    0L
  )

  mcl_edge <- whep:::.sci_manure_crop_layer(pp_edge)
  testthat::expect_identical(mcl_edge$crop, "56")
  testthat::expect_equal(mcl_edge$crop_area_ha, 25)
  testthat::expect_identical(
    nrow(whep:::.sci_manure_crop_layer(pp_edge[0L, ])),
    0L
  )

  # .sci_crop_prod_wide returns 0 rows cleanly when ha is absent (tonnes only)
  # or tonnes is absent (ha only).
  pp_ha <- pp_edge[3L, ]
  testthat::expect_identical(nrow(whep:::.sci_crop_prod_wide(pp_ha)), 0L)
  pp_t <- dplyr::mutate(pp_ha, unit = "tonnes")
  testthat::expect_identical(nrow(whep:::.sci_crop_prod_wide(pp_t)), 0L)

  # .sci_crop_npp affine path (>500 rows) matches direct evaluation with
  # constant-yield groups, small fallback groups, and 0/NA production_t,
  # and handles 0-row input cleanly.
  yields <- c(rep(2.0, 20L), seq(0.5, 5.0, length.out = 30L), 0, NA_real_)
  grid_aff <- tidyr::expand_grid(
    item_prod_code = c("15", "27", "56", "236", "260"),
    year = 2015L,
    region_hanpp = "West Europe",
    water_regime = c("Rainfed", "Irrigated"),
    idx = seq_along(yields)
  )
  grid_aff$yield_t_ha <- ifelse(
    grid_aff$item_prod_code == "56",
    3.0,
    yields[grid_aff$idx]
  )
  grid_aff$idx <- NULL
  grid_aff$production_t <- grid_aff$yield_t_ha
  grid_aff$area_ha <- 1
  small_grp <- tibble::tibble(
    item_prod_code = c("15", "15"),
    year = 2016L,
    region_hanpp = "West Europe",
    water_regime = "Rainfed",
    yield_t_ha = c(2.0, 4.0),
    production_t = c(2.0, 4.0),
    area_ha = c(1, 1)
  )
  grid_aff <- dplyr::bind_rows(grid_aff, small_grp)
  testthat::expect_true(whep:::.scip_can_affine_npp(grid_aff))
  fast <- whep:::.sci_crop_npp(grid_aff)
  codes <- as.character(grid_aff$item_prod_code)
  cereal <- codes %in% whep:::.residue_cereal_codes()
  lined <- !cereal & codes %in% whep:::.residue_ipcc_line_codes()
  other <- !cereal & !lined
  direct <- dplyr::bind_rows(
    whep:::.scip_crop_npp_direct(
      grid_aff[cereal, , drop = FALSE],
      "cereal",
      "ensemble"
    ),
    whep:::.scip_crop_npp_direct(
      grid_aff[lined, , drop = FALSE],
      "lined",
      "ensemble"
    ),
    whep:::.scip_crop_npp_direct(
      grid_aff[other, , drop = FALSE],
      "other",
      "ensemble"
    )
  )
  testthat::expect_equal(fast, direct, tolerance = 1e-12)
  testthat::expect_identical(nrow(whep:::.sci_crop_npp(grid_aff[0L, ])), 0L)
})

testthat::test_that("data.table fodder_patterns and duplicate crop/fodder pattern rows work cleanly", {
  # C2: data.table fodder_patterns must not crash .sci_fodder_merge/.sci_fodder_placed.
  cg <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~cell_area_frac,
    0.25, 0.25, "ESP-1800-2025", 1,
    0.75, 0.25, "ESP-1800-2025", 1
  )
  cp <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
    0.25, 0.25, "15",            30,
    0.75, 0.25, "15",            10
  )
  fp_tbl <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
    0.75, 0.25, "641",           8
  )
  fp_dt <- data.table::as.data.table(fp_tbl)
  fp_snap <- serialize(fp_dt, NULL)

  w_ref <- whep:::.sci_grid_weights(cg, cp)
  merged_dt <- whep:::.sci_fodder_merge(w_ref, cg, fp_dt)
  testthat::expect_s3_class(merged_dt$added, "tbl_df")
  testthat::expect_identical(nrow(merged_dt$added), 1L)
  testthat::expect_identical(merged_dt$added$item_prod_code, "641")
  testthat::expect_identical(serialize(fp_dt, NULL), fp_snap)
  testthat::expect_null(attr(merged_dt$weights, ".internal.selfref"))

  base_d <- list(
    npp = tibble::tribble(
      ~polity_code,    ~item_prod_code, ~year, ~residue_soil_c_t, ~root_c_t, ~weed_npp_c_t,
      "ESP-1800-2025", "15",            2020L, 60,                40,        10,
      "ESP-1800-2025", "641",           2020L, 40,                20,        0
    ),
    manure = tibble::tribble(
      ~year, ~territory,      ~sub_territory, ~land_use,  ~crop, ~applied_c,
      2020L, "ESP-1800-2025", NA_character_,  "Cropland", "15",  20
    ),
    country_grid = cg,
    crop_patterns = cp,
    fodder_patterns = fp_tbl,
    harvested_area = tibble::tribble(
      ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
      "ESP-1800-2025", "15",            2020L, 40,
      "ESP-1800-2025", "641",           2020L, 16
    ),
    residue_humification = whep::residue_humification
  )
  ref_out <- suppressWarnings(suppressMessages(
    .sci_static(
      resolution = "grid",
      data = base_d,
      method_unspatialized = "fodder_pattern"
    )
  ))
  dt_d <- base_d
  dt_d$fodder_patterns <- fp_dt
  dt_out <- suppressWarnings(suppressMessages(
    .sci_static(
      resolution = "grid",
      data = dt_d,
      method_unspatialized = "fodder_pattern"
    )
  ))
  testthat::expect_identical(dt_out, ref_out)
  testthat::expect_identical(serialize(fp_dt, NULL), fp_snap)

  # C4: duplicate (lon, lat, item_prod_code) rows aggregate instead of duplicating grid keys.
  cp_dup <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
    0.25, 0.25, "15",            10,
    0.25, 0.25, "15",            20,
    0.75, 0.25, "15",            10
  )
  w_dup <- whep:::.sci_grid_weights(cg, cp_dup)
  testthat::expect_identical(nrow(w_dup), 2L)
  testthat::expect_equal(w_dup$crop_area_ha, c(30, 10))
  testthat::expect_equal(w_dup$area_weight, c(0.75, 0.25))

  fp_dup <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~crop_area_ha,
    0.75, 0.25, "641",           3,
    0.75, 0.25, "641",           5
  )
  fw_dup <- whep:::.sci_fodder_polity_weights(cg, fp_dup)
  testthat::expect_identical(nrow(fw_dup), 1L)
  testthat::expect_equal(fw_dup$crop_area_ha, 8)
  testthat::expect_equal(fw_dup$area_weight, 1)

  dup_d <- base_d
  dup_d$crop_patterns <- cp_dup
  dup_d$fodder_patterns <- fp_dup
  dup_out <- suppressWarnings(suppressMessages(
    .sci_static(
      resolution = "grid",
      data = dup_d,
      method_unspatialized = "fodder_pattern"
    )
  ))
  testthat::expect_identical(dup_out, ref_out)
})

testthat::test_that("duplicate harvested_area, NA manure territory, and negative/non-finite carbon abort", {
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    item_prod_code = "15",
    crop_area_ha = 40
  )
  npp <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2020L,
    residue_soil_c_t = 60,
    root_c_t = 40,
    weed_npp_c_t = 10
  )
  man <- tibble::tibble(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = NA_character_,
    land_use = "Cropland",
    crop = "15",
    applied_c = 20
  )

  # C3: duplicate (polity_code, item_prod_code, year) rows in harvested_area abort.
  ha_dup <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod_code = c("15", "15"),
    year = c(2020L, 2020L),
    faostat_area_ha = c(40, 40)
  )
  testthat::expect_error(
    whep:::.sci_faostat_area(ha_dup),
    class = "whep_sci_duplicate_harvested_area"
  )
  testthat::expect_error(
    whep::build_soil_carbon_inputs(
      "grid",
      data = list(
        npp = npp,
        manure = man,
        country_grid = cg,
        crop_patterns = cp,
        harvested_area = ha_dup
      ),
      method_crop_weights = "static",
      method_unspatialized = "drop",
      method_manure_placement = "crop_area"
    ),
    class = "whep_sci_duplicate_harvested_area"
  )

  # C6: missing or blank territory in cropland manure aborts instead of returning NA.
  for (bad_terr in c(NA_character_, "", "   ")) {
    man_na <- dplyr::mutate(man, territory = bad_terr)
    testthat::expect_error(
      whep:::.sci_manure_components(man_na),
      class = "rlang_error"
    )
    testthat::expect_error(
      whep::build_soil_carbon_inputs(
        "polity",
        data = list(
          npp = npp,
          manure = man_na,
          country_grid = cg,
          crop_patterns = cp
        ),
        method_crop_weights = "static",
        method_unspatialized = "drop",
        method_manure_placement = "crop_area"
      ),
      class = "rlang_error"
    )
  }

  # C7: negative or non-finite carbon inputs abort instead of distorting humified_fraction.
  for (bad_val in c(-59, Inf, -Inf, NaN, NA_real_)) {
    npp_bad <- dplyr::mutate(npp, residue_soil_c_t = bad_val)
    testthat::expect_error(
      whep::build_soil_carbon_inputs(
        "polity",
        data = list(
          npp = npp_bad,
          manure = man,
          country_grid = cg,
          crop_patterns = cp
        ),
        method_crop_weights = "static",
        method_unspatialized = "drop",
        method_manure_placement = "crop_area"
      ),
      class = "whep_sci_invalid_carbon_mass"
    )
    man_bad <- dplyr::mutate(man, applied_c = bad_val)
    testthat::expect_error(
      whep::build_soil_carbon_inputs(
        "polity",
        data = list(
          npp = npp,
          manure = man_bad,
          country_grid = cg,
          crop_patterns = cp
        ),
        method_crop_weights = "static",
        method_unspatialized = "drop",
        method_manure_placement = "crop_area"
      ),
      class = "whep_sci_invalid_carbon_mass"
    )
    man_cell_bad <- dplyr::mutate(
      man,
      sub_territory = "0.25_0.25",
      applied_c = bad_val
    )
    testthat::expect_error(
      whep::build_soil_carbon_inputs(
        "grid",
        data = list(
          npp = npp,
          manure = man_cell_bad,
          country_grid = cg,
          crop_patterns = cp
        ),
        method_crop_weights = "static",
        method_unspatialized = "drop",
        method_manure_placement = "livestock"
      ),
      class = "whep_sci_invalid_carbon_mass"
    )
  }
  bad_wide <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2020L,
    crop_area_ha = 40,
    residue_c_mg = -59,
    root_c_mg = 40,
    weed_c_mg = 0,
    manure_c_mg = 20,
    input_n_mg = 0,
    input_c_with_n_mg = 0,
    residue_n_mg = 0,
    root_n_mg = 0
  )
  testthat::expect_error(
    whep:::.sci_humified_fraction(
      whep:::.sci_per_hectare(bad_wide),
      c("polity_code", "item_prod_code", "year"),
      whep::residue_humification
    ),
    class = "whep_sci_invalid_carbon_mass"
  )
})

testthat::test_that("0-row inputs preserve full schema and livestock placement keeps manure-only years", {
  cg <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "ESP-1800-2025",
    cell_area_frac = 1
  )
  cp <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    item_prod_code = "15",
    crop_area_ha = 40
  )
  npp0 <- tibble::tibble(
    polity_code = character(),
    item_prod_code = character(),
    year = integer(),
    residue_soil_c_t = numeric(),
    root_c_t = numeric(),
    weed_npp_c_t = numeric()
  )
  man0 <- tibble::tibble(
    year = integer(),
    territory = character(),
    sub_territory = character(),
    land_use = character(),
    crop = character(),
    applied_c = numeric()
  )

  # C5a: 0-row inputs return full documented schema at grid and polity resolutions.
  ref_grid <- whep::build_soil_carbon_inputs(
    "grid",
    data = list(
      npp = tibble::tibble(
        polity_code = "ESP-1800-2025",
        item_prod_code = "15",
        year = 2020L,
        residue_soil_c_t = 60,
        root_c_t = 40,
        weed_npp_c_t = 10
      ),
      manure = man0,
      country_grid = cg,
      crop_patterns = cp
    ),
    method_crop_weights = "static",
    method_unspatialized = "drop",
    method_manure_placement = "crop_area"
  )
  ref_pol <- whep::build_soil_carbon_inputs(
    "polity",
    data = list(
      npp = tibble::tibble(
        polity_code = "ESP-1800-2025",
        item_prod_code = "15",
        year = 2020L,
        residue_soil_c_t = 60,
        root_c_t = 40,
        weed_npp_c_t = 10
      ),
      manure = man0,
      country_grid = cg,
      crop_patterns = cp
    ),
    method_crop_weights = "static",
    method_unspatialized = "drop",
    method_manure_placement = "crop_area"
  )

  for (mp in c("crop_area", "livestock")) {
    out_g0 <- whep::build_soil_carbon_inputs(
      "grid",
      data = list(
        npp = npp0,
        manure = man0,
        country_grid = cg,
        crop_patterns = cp
      ),
      method_crop_weights = "static",
      method_unspatialized = "drop",
      method_manure_placement = mp
    )
    testthat::expect_identical(nrow(out_g0), 0L)
    testthat::expect_identical(names(out_g0), names(ref_grid))
    testthat::expect_identical(
      vapply(out_g0, typeof, character(1L)),
      vapply(ref_grid, typeof, character(1L))
    )

    out_p0 <- whep::build_soil_carbon_inputs(
      "polity",
      data = list(
        npp = npp0,
        manure = man0,
        country_grid = cg,
        crop_patterns = cp
      ),
      method_crop_weights = "static",
      method_unspatialized = "drop",
      method_manure_placement = mp
    )
    testthat::expect_identical(nrow(out_p0), 0L)
    testthat::expect_identical(names(out_p0), names(ref_pol))
    testthat::expect_identical(
      vapply(out_p0, typeof, character(1L)),
      vapply(ref_pol, typeof, character(1L))
    )
  }

  # C5b: under livestock placement, manure-only years are retained (not dropped).
  man_2020 <- tibble::tibble(
    year = 2020L,
    territory = "ESP-1800-2025",
    sub_territory = "0.25_0.25",
    land_use = "Cropland",
    crop = "15",
    applied_c = 20
  )
  out_man_only <- whep::build_soil_carbon_inputs(
    "grid",
    data = list(
      npp = npp0,
      manure = man_2020,
      country_grid = cg,
      crop_patterns = cp
    ),
    method_crop_weights = "static",
    method_unspatialized = "drop",
    method_manure_placement = "livestock"
  )
  testthat::expect_identical(nrow(out_man_only), 1L)
  testthat::expect_identical(out_man_only$year, 2020L)
  testthat::expect_equal(
    out_man_only$manure_c_mgc_ha_yr * out_man_only$crop_area_ha,
    20
  )
  testthat::expect_equal(
    out_man_only$total_c_input_mgc_ha_yr * out_man_only$crop_area_ha,
    20
  )

  # Also test manure-only year (2020) alongside NPP in a different year (2019)
  # under spatialized weights so .sci_year_weights() handles empty chunk cleanly.
  npp_2019 <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = 2019L,
    residue_soil_c_t = 60,
    root_c_t = 40,
    weed_npp_c_t = 10
  )
  gc_2yr <- tibble::tribble(
    ~lon, ~lat, ~polity_code,    ~item_prod_code, ~year, ~rainfed_ha, ~irrigated_ha,
    0.25, 0.25, "ESP-1800-2025", "15",            2019L, 40,          0,
    0.25, 0.25, "ESP-1800-2025", "15",            2020L, 40,          0
  )
  out_2yr <- whep::build_soil_carbon_inputs(
    "grid",
    data = list(
      npp = npp_2019,
      manure = man_2020,
      country_grid = cg,
      gridded_crops = gc_2yr
    ),
    method_crop_weights = "spatialized",
    method_unspatialized = "drop",
    method_manure_placement = "livestock"
  )
  testthat::expect_setequal(out_2yr$year, c(2019L, 2020L))
  r2020 <- out_2yr[out_2yr$year == 2020L, ]
  testthat::expect_equal(r2020$manure_c_mgc_ha_yr * r2020$crop_area_ha, 20)
})

# -- Performance refactor parity & edge cases (whep#390) ----------------------

testthat::test_that("keyed weights, packed cell keys, and split helpers match reference bit-for-bit (#390)", {
  pols <- c("ESP-1800-2025", "FRA-1800-2025")
  cg <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~cell_area_frac,
    -3.75, 40.25, "ESP-1800-2025", 1,
    -3.25, 40.25, "ESP-1800-2025", 1,
    2.25,  48.75, "FRA-1800-2025", 1,
    2.75,  48.75, "FRA-1800-2025", 1
  )
  # Shuffled crop weights (non-sorted order) + non-grid coordinates fallback test
  w_tbl <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~crop_area_ha, ~area_weight,
    2.75,  48.75, "FRA-1800-2025", "15",            30,            0.6,
    -3.25, 40.25, "ESP-1800-2025", "15",            10,            0.25,
    2.25,  48.75, "FRA-1800-2025", "15",            20,            0.4,
    -3.75, 40.25, "ESP-1800-2025", "15",            30,            0.75
  )
  w_orig <- tibble::as_tibble(w_tbl)
  idxed <- whep:::.scip_index_weights(list(
    weights = w_tbl,
    fallback = NULL,
    added = NULL
  ))
  # Original tibble must never be mutated by setkeyv() aliasing.
  testthat::expect_identical(w_tbl, w_orig)
  testthat::expect_identical(
    data.table::key(idxed$weights_dt),
    c("polity_code", "item_prod_code")
  )
  testthat::expect_setequal(idxed$present_keys$polity_code, pols)

  comp_wide <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year,
    ~residue_c_mg, ~root_c_mg, ~weed_c_mg, ~manure_c_mg,
    ~input_n_mg, ~input_c_with_n_mg, ~residue_n_mg, ~root_n_mg,
    "ESP-1800-2025", "15", 2020L, 60, 40, 10, 20, 2, 130, 1, 0.5,
    "FRA-1800-2025", "15", 2020L, 50, 30,  5, 10, 1,  95, 0.8, 0.2,
    "ESP-1800-2025", "27", 2020L, 30, 10,  5, 10, 1,  55, 0.5, 0.2
  )
  ha <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~faostat_area_ha,
    "ESP-1800-2025", "15",            2020L, 100,
    "FRA-1800-2025", "15",            2020L, 80,
    "ESP-1800-2025", "27",            2020L, 50
  )

  # .sci_join_weights: keyed data.table matches plain tibble bit-for-bit.
  j_tbl <- whep:::.sci_join_weights(comp_wide, w_tbl, ha)
  j_key <- whep:::.sci_join_weights(comp_wide, idxed$weights_dt, ha)
  testthat::expect_identical(j_key, j_tbl)
  testthat::expect_null(attr(j_key, ".internal.selfref"))

  # .sci_reallocate: keyed data.table matches plain tibble bit-for-bit.
  fb <- whep:::.sci_cropland_weights(w_tbl)
  r_tbl <- whep:::.sci_reallocate(comp_wide, w_tbl, fb, ha)
  r_key <- whep:::.sci_reallocate(comp_wide, idxed$weights_dt, fb, ha)
  testthat::expect_identical(r_key, r_tbl)
  testthat::expect_null(attr(r_key, ".internal.selfref"))

  # .sci_reallocate empty unplaced branch returns typed 0-row tibble.
  r_empty <- whep:::.sci_reallocate(comp_wide[1:2, ], idxed$weights_dt, fb, ha)
  testthat::expect_identical(nrow(r_empty), 0L)
  testthat::expect_identical(names(r_empty), names(r_key))

  # .sci_cropland_weights: packed integer key vs non-grid fallback parity.
  w_nongrid <- dplyr::mutate(w_tbl, lon = .data$lon + 0.00123)
  fb_ng <- whep:::.sci_cropland_weights(w_nongrid)
  testthat::expect_equal(
    fb_ng$cropland_weight,
    fb$cropland_weight,
    tolerance = 0
  )
  testthat::expect_null(whep:::.scip_pack_cell_key(
    w_nongrid$lon,
    w_nongrid$lat
  ))
  testthat::expect_null(whep:::.scip_pack_cell_key(numeric(0L), numeric(0L)))
  testthat::expect_null(whep:::.scip_pack_cell_key(c(NA_real_, 1), c(1, 1)))
  testthat::expect_null(whep:::.scip_pack_cell_key(c(200, 1), c(1, 1)))

  # .scip_merge_cell_manure_wide: packed key fast path matches fallback path.
  base_grid <- data.table::as.data.table(j_key)
  man_rows <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,    ~item_prod_code, ~year, ~crop_area_ha, ~c_mass_mg, ~n_mass_mg,
    -3.75, 40.25, "ESP-1800-2025", "15",            2020L, 75,            12,         0.8,
    -3.75, 40.25, "ESP-1800-2025", "15",            2020L, 75,             3,         0.2,
    2.25,  48.75, "FRA-1800-2025", "99",            2020L, 10,             5,         NA_real_
  )
  m_fast <- whep:::.scip_merge_cell_manure_wide(
    data.table::copy(base_grid),
    man_rows
  )
  # Non-grid coord triggers fallback join; numerical columns must match exactly.
  base_ng <- data.table::copy(base_grid)
  base_ng[, lon := lon + 0.00123]
  man_ng <- dplyr::mutate(man_rows, lon = .data$lon + 0.00123)
  m_fb <- whep:::.scip_merge_cell_manure_wide(base_ng, man_ng)
  testthat::expect_identical(m_fast$manure_c_mg, m_fb$manure_c_mg)
  testthat::expect_identical(m_fast$input_n_mg, m_fb$input_n_mg)
  testthat::expect_identical(m_fast$input_c_with_n_mg, m_fb$input_c_with_n_mg)
  testthat::expect_identical(nrow(m_fast), nrow(base_grid) + 1L)

  # .scip_split_by_year: contiguous, unsorted, single-year, NA, and 0-row.
  df_cont <- tibble::tibble(year = c(2000L, 2000L, 2001L, 2001L), v = 1:4)
  df_cont <- whep:::.mark_restricted_derived(df_cont)
  sp_cont <- whep:::.scip_split_by_year(df_cont)
  testthat::expect_identical(names(sp_cont), c("2000", "2001"))
  testthat::expect_identical(
    whep::whep_data_access(sp_cont[["2000"]]),
    "restricted"
  )
  df_unsort <- tibble::tibble(year = c(2001L, 2000L, 2001L), v = 1:3)
  sp_unsort <- whep:::.scip_split_by_year(df_unsort)
  testthat::expect_identical(sp_unsort[["2001"]]$v, c(1L, 3L))
  testthat::expect_identical(whep:::.scip_split_by_year(df_cont[0L, ]), list())
  df_na <- tibble::tibble(year = c(2000L, NA_integer_), v = 1:2)
  testthat::expect_identical(names(whep:::.scip_split_by_year(df_na)), "2000")

  # .sci_check_carbon_masses: zero-alloc range() rejects NA/NaN/Inf/negative.
  for (bad_val in list(NA_real_, NaN, Inf, -Inf, -0.01, "1")) {
    testthat::expect_error(
      whep:::.sci_check_carbon_masses(tibble::tibble(x = bad_val), "x", "test"),
      class = "whep_sci_invalid_carbon_mass"
    )
  }
  testthat::expect_silent(
    whep:::.sci_check_carbon_masses(
      tibble::tibble(x = numeric(0L)),
      "x",
      "test"
    )
  )
  testthat::expect_silent(
    whep:::.sci_check_carbon_masses(tibble::tibble(x = c(0, 1.5)), "x", "test")
  )

  # Lazy fallback skips polities with no unplaced crops and handles 0 unplaced.
  w_lazy_none <- whep:::.scip_year_support_weights(
    w_tbl,
    "reallocate",
    list(),
    comp_wide[1:2, ]
  )
  testthat::expect_identical(nrow(w_lazy_none$fallback), 0L)
  w_lazy_one <- whep:::.scip_year_support_weights(
    w_tbl,
    "reallocate",
    list(),
    comp_wide
  )
  testthat::expect_identical(
    unique(w_lazy_one$fallback$polity_code),
    "ESP-1800-2025"
  )
  testthat::expect_identical(w_tbl, w_orig)
})

# -- Multi-year > 2^31 integer-range coercion regression guard (whep#366) -----

testthat::test_that("multi-year SOC, carbon balance, and livestock flows emit no integer-range coercion warning above 2^31 (#366)", {
  big <- 5e9
  pol <- "ESP-1846-1914"
  yrs <- 1900:1902
  cg <- tibble::tibble(
    lon = c(-3.75, -3.25),
    lat = c(40.25, 40.25),
    polity_code = pol,
    cell_area_frac = c(1, 1)
  )
  cp <- tibble::tibble(
    lon = c(-3.75, -3.25),
    lat = c(40.25, 40.25),
    item_prod_code = c("15", "15"),
    crop_area_ha = c(big, big * 1.5)
  )
  fp <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    item_prod_code = "641",
    crop_area_ha = big
  )
  gc_df <- tidyr::expand_grid(
    lon = c(-3.75, -3.25),
    lat = 40.25,
    year = yrs
  ) |>
    dplyr::mutate(
      polity_code = pol,
      item_prod_code = "15",
      rainfed_ha = big,
      irrigated_ha = big * 0.5
    )
  npp <- tibble::tibble(
    polity_code = pol,
    item_prod_code = "15",
    year = yrs,
    residue_soil_c_t = big * c(2.0, 2.1, 2.2),
    root_c_t = big * c(1.0, 1.05, 1.1),
    weed_npp_c_t = big * c(0.1, 0.1, 0.1),
    residue_soil_n_t = big * c(0.05, 0.05, 0.05),
    root_n_t = big * c(0.02, 0.02, 0.02)
  )
  ha <- tibble::tibble(
    polity_code = pol,
    item_prod_code = "15",
    year = yrs,
    faostat_area_ha = big * c(3.0, 3.1, 3.2)
  )
  man_nat <- tibble::tibble(
    year = yrs,
    territory = pol,
    sub_territory = NA_character_,
    land_use = "Cropland",
    crop = "15",
    applied_c = big * c(0.5, 0.55, 0.6),
    applied_n = big * c(0.05, 0.055, 0.06)
  )
  man_cell <- dplyr::mutate(man_nat, sub_territory = "-3.75_40.25")
  gn <- tidyr::expand_grid(
    lon = c(-3.75, -3.25),
    lat = 40.25,
    year = yrs
  ) |>
    dplyr::mutate(
      polity_code = pol,
      land_use = "grassland",
      c_input_mgc_ha_yr = 2.5,
      humified_fraction = 0.25,
      method_c_input = "lpjml"
    )
  lu <- tidyr::expand_grid(
    lon = c(-3.75, -3.25),
    lat = 40.25,
    year = yrs,
    land_use = c("cropland", "grassland")
  ) |>
    dplyr::mutate(polity_code = pol, area_ha = big)
  cl <- tidyr::expand_grid(
    lon = c(-3.75, -3.25),
    lat = 40.25,
    year = yrs
  ) |>
    dplyr::mutate(polity_code = pol, climate_modifier = 1.0, clay_pct = 25)
  intake <- tibble::tibble(
    year = yrs,
    territory = pol,
    sub_territory = NA_character_,
    livestock_category = "Cattle_milk",
    item_cbs_code = 2513L,
    feed_quality = "high_quality",
    intake_dm_t = big * c(1.0, 1.1, 1.2)
  )
  gr <- list(
    crops = tibble::tibble(
      year = yrs,
      territory = pol,
      sub_territory = NA_character_,
      crop = "15",
      manure_n_receptivity = rep(big, 3L),
      crop_area_ha = rep(big, 3L)
    )
  )

  coercion_warns <- character()
  res <- withCallingHandlers(
    {
      s1 <- whep::build_soil_carbon_inputs(
        resolution = "grid",
        method_crop_weights = "static",
        method_manure_placement = "crop_area",
        data = list(
          npp = npp,
          manure = man_nat,
          country_grid = cg,
          crop_patterns = cp,
          fodder_patterns = fp,
          harvested_area = ha
        )
      )
      s2 <- whep::build_soil_carbon_inputs(
        resolution = "grid",
        method_crop_weights = "spatialized",
        method_manure_placement = "livestock",
        data = list(
          npp = npp,
          manure = man_cell,
          country_grid = cg,
          gridded_crops = gc_df,
          fodder_patterns = fp,
          harvested_area = ha
        )
      )
      ci <- whep::build_carbon_inputs(
        resolution = "grid",
        data = list(cropland = s2, grass_natural = gn),
        crop_groups = list(method = "none"),
        method_grazing = "lpjml"
      )
      cb <- whep::build_carbon_balance(
        data = list(c_inputs = ci, land_use = lu, climate = cl),
        crop_groups = list(method = "none"),
        method_grazing = "lpjml"
      )
      lnf <- whep::build_livestock_nutrient_flows(
        intake,
        resolution = "national",
        methods = list(allocation = list(cap_method = "fixed_ceiling")),
        gridded = gr
      )$applied
      list(s1 = s1, s2 = s2, ci = ci, cb = cb, lnf = lnf)
    },
    warning = function(w) {
      msg <- conditionMessage(w)
      if (grepl("coercion|integer range", msg, ignore.case = TRUE)) {
        coercion_warns <<- c(coercion_warns, msg)
      }
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_identical(coercion_warns, character())
  testthat::expect_true(all(is.finite(res$s1$crop_area_ha)))
  testthat::expect_true(all(res$s1$crop_area_ha > .Machine$integer.max))
  testthat::expect_true(all(is.finite(res$s2$total_c_input_mgc_ha_yr)))
  testthat::expect_true(all(is.finite(res$cb$stock_mgc_ha)))
  testthat::expect_true(all(is.finite(res$lnf$applied_n)))
})
