# Helper fixtures --------------------------------------------------------------
# Shared minimal tables live in helper_n_balance.R (`nb_fixture_*()`).

.nbi_pol <- "AUS-1901-2025"

.nbi_to_polity <- function(df, pol = .nbi_pol) {
  df |>
    dplyr::mutate(polity_code = pol, .after = "area_code") |>
    dplyr::select(-"area_code")
}

.nbi_carbon_balance <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~land_use,   ~year, ~area_ha, ~son_change_kgn_ha,
    0.25, 50.25, .nbi_pol,     "Cropland",  2010L, 50,       12,
    0.25, 50.25, .nbi_pol,     "Grassland", 2010L, 50,       -5
  )
}

.nbi_primary_prod <- function() {
  tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2010L, .nbi_pol,     2511L,          "ha",  700,
    2010L, .nbi_pol,     2807L,          "ha",  300
  )
}

.nbi_crop_patterns <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~item_prod_code,
    ~harvest_fraction,
    0.25,
    50.25,
    15L,
    0.6, # wheat
    0.25,
    50.25,
    27L,
    0.2 # rice
  )
}

.nbi_ag_land_support <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25, 50.25, .nbi_pol,     2511L,          2010L, "cropland",  700,
    0.25, 50.25, .nbi_pol,     2807L,          2010L, "cropland",  300,
    0.25, 50.25, .nbi_pol,     3000L,          2010L, "grassland", 500
  )
}

# Gridded grassland hectares, bypassing the LUH2 read when the support table is
# derived natively rather than injected.
.nbi_grassland_ha <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~year, ~area_ha,
    0.25, 50.25, .nbi_pol,     2010L, 500
  )
}

.nbi_legacy_full_data <- function() {
  list(
    bnf_input = nb_fixture_bnf_input(),
    npp_n_input = nb_fixture_npp_input(),
    livestock_intake = nb_fixture_livestock_intake(),
    gridded = nb_fixture_gridded(),
    nhx = nb_fixture_nhx(),
    noy = nb_fixture_noy(),
    urban_population = nb_fixture_urban_population(),
    # Named, because the default basis is the total population: the pinned
    # inputs below were measured on the urban basis.
    human_n_population_basis = "urban",
    # The fixture's one human-N cell carries ~39 kt N on 1,000 ha, far above
    # its 170 t room, with no other cropland in its polity: the room cap
    # (#1336) would leave every tonne where it is and warn on every build.
    # These tests pin the balance, not the cap, which test_n_human.R pins.
    human_n_method_local_residual = "uncapped",
    cropland_ha = nb_fixture_cropland_ha(),
    cell_polity = nb_fixture_cell_polity(),
    carbon_balance = dplyr::mutate(
      .nbi_carbon_balance(),
      area_code = 10L,
      .after = "polity_code"
    ) |>
      dplyr::select(-"polity_code"),
    primary_prod = dplyr::mutate(
      .nbi_primary_prod(),
      area_code = 10L,
      .after = "polity_code"
    ) |>
      dplyr::select(-"polity_code"),
    fertilizer = nb_fixture_fertilizer(),
    crop_allocation = .ca_static_allocation(
      nb_fixture_cell_polity(),
      .nbi_crop_patterns(),
      nb_fixture_type_cropland()
    ),
    # The national harvested areas the allocation's weights are scaled to when
    # the land support is derived: 600 ha wheat and 200 ha rice, the crop
    # pattern's 0.6 / 0.2 of the cell's 1000 ha.
    harvested_area = tibble::tribble(
      ~area_code, ~item_prod_code, ~year, ~faostat_area_ha,
      10L,        15L,             2010L, 600,
      10L,        27L,             2010L, 200
    ),
    type_cropland = nb_fixture_type_cropland(),
    ag_land_support = dplyr::mutate(
      .nbi_ag_land_support(),
      area_code = 10L,
      .after = "polity_code"
    ) |>
      dplyr::select(-"polity_code")
  )
}

.nbi_full_data <- function() {
  base <- .nbi_legacy_full_data()
  base$bnf_input <- .nbi_to_polity(base$bnf_input)
  base$npp_n_input <- .nbi_to_polity(base$npp_n_input)
  base$livestock_intake <- dplyr::mutate(
    base$livestock_intake,
    territory = .nbi_pol
  )
  base$gridded$crops <- dplyr::mutate(base$gridded$crops, territory = .nbi_pol)
  base$gridded$grass <- dplyr::mutate(base$gridded$grass, territory = .nbi_pol)
  base$cropland_ha <- .nbi_to_polity(base$cropland_ha)
  base$cell_polity <- .nbi_to_polity(base$cell_polity)
  base$carbon_balance <- .nbi_carbon_balance()
  base$primary_prod <- .nbi_primary_prod()
  base$crop_allocation <- list(
    weights = .nbi_to_polity(base$crop_allocation$weights),
    fallback = .nbi_to_polity(base$crop_allocation$fallback),
    share = base$crop_allocation$share
  )
  base$harvested_area <- .nbi_to_polity(base$harvested_area)
  base$ag_land_support <- .nbi_ag_land_support()
  base
}

# build_n_inputs() on the unchanged fixture, built once per run and shared
# (helper_n_balance.R): many tests read one property each off that same
# table. A test that changes an input still calls build_n_inputs() itself.
.nbi_inputs <- function(resolution = "grid") {
  memo_n_fixture(
    paste0("nbi_inputs_", resolution),
    function() {
      whep::build_n_inputs(data = .nbi_full_data(), resolution = resolution)
    }
  )
}

# Tests ------------------------------------------------------------------------

testthat::test_that("all seven implemented fert_type values are present", {
  out <- .nbi_inputs()

  expected <- c(
    "bnf",
    "recycling",
    "manure_solid",
    "manure_liquid",
    "excreta",
    "deposition",
    "human",
    "som_mineralization",
    "synthetic"
  )
  testthat::expect_true(all(expected %in% out$fert_type))
})

testthat::test_that("schema is complete at grid resolution", {
  testthat::skip_if_not_installed("pointblank")
  out <- .nbi_inputs()
  pointblank::expect_col_exists(
    out,
    c(
      "lon",
      "lat",
      "polity_code",
      "item_cbs_code",
      "year",
      "fert_type",
      "n_input_t"
    )
  )
  testthat::expect_false("area_code" %in% names(out))
})

testthat::test_that("the excreta species mix reaches only the excreta rows", {
  # The fixture's only herd is dairy cattle, a CPP species (IPCC 2019 Table
  # 11.1), so every excreta row is wholly CPP.
  for (resolution in c("grid", "polity")) {
    out <- .nbi_inputs(resolution)
    excreta <- out$fert_type == "excreta"
    testthat::expect_true(any(excreta))
    testthat::expect_equal(out$excreta_cpp_share[excreta], rep(1, sum(excreta)))
    testthat::expect_true(all(
      out$method_excreta_species[excreta] == "engine_livestock_category"
    ))
    testthat::expect_true(all(is.na(out$excreta_cpp_share[!excreta])))
    testthat::expect_true(all(is.na(out$method_excreta_species[!excreta])))
  }
})

testthat::test_that("synthetic gridded output re-aggregates to the polity total", {
  out <- .nbi_inputs("grid")
  synthetic <- out[out$fert_type == "synthetic", ]
  testthat::expect_true(nrow(synthetic) > 0)
  testthat::expect_equal(sum(synthetic$n_input_t), 100, tolerance = 1e-6)
})

testthat::test_that("SOM term clamps negative son_change_kgn_ha out", {
  out <- .nbi_inputs()
  som <- out[out$fert_type == "som_mineralization", ]
  testthat::expect_true(nrow(som) > 0)
  testthat::expect_true(all(som$n_input_t > 0))
  # The Grassland row (rate -5, immobilization) must not appear at all.
  expected_t <- 12 * 50 * 1 / 1000
  testthat::expect_equal(sum(som$n_input_t), expected_t, tolerance = 1e-6)
})

testthat::test_that("SOM mineralization is allocated across cropland crops", {
  out <- .nbi_inputs()
  som <- out[out$fert_type == "som_mineralization", ]
  testthat::expect_setequal(som$item_cbs_code, c(2511L, 2807L))
  testthat::expect_equal(sum(som$n_input_t), 0.6)
})

testthat::test_that("deposition and human N use agricultural item support", {
  out <- .nbi_inputs()
  dep <- out[out$fert_type == "deposition", ]
  urb <- out[out$fert_type == "human", ]
  testthat::expect_setequal(dep$item_cbs_code, c(2511L, 2807L, 3000L))
  testthat::expect_setequal(urb$item_cbs_code, c(2511L, 2807L))
  testthat::expect_false(anyNA(dep$item_cbs_code))
  testthat::expect_false(anyNA(urb$item_cbs_code))
})

testthat::test_that("deposition excludes forest and natural land mass", {
  out <- .nbi_inputs()
  dep <- dplyr::filter(out, .data$fert_type == "deposition")
  # 3e9 g N over a 3000 ha cell = 1000 kg N/ha. Agricultural support is
  # 1000 ha cropland + 500 ha grassland; the other 1500 ha is not charged.
  testthat::expect_equal(sum(dep$n_input_t), 1500)
  testthat::expect_equal(
    dep$n_input_t[dep$item_cbs_code == 3000L],
    500
  )
})

testthat::test_that("agricultural support is derived when not supplied", {
  data <- .nbi_full_data()
  data$ag_land_support <- NULL
  data$grassland_ha <- .nbi_grassland_ha()
  out <- whep::build_n_inputs(data = data)
  dep <- out[out$fert_type == "deposition", ]
  # The 1000 physical cropland ha are split by the crop allocation's harvested
  # hectares (600 wheat / 200 rice -> 0.75 / 0.25), not used as an area
  # themselves, plus 500 ha of
  # grassland: the same 1500 charged hectares the injected support gives.
  testthat::expect_setequal(dep$item_cbs_code, c(2511L, 2807L, 3000L))
  testthat::expect_equal(sum(dep$n_input_t), 1500)
  testthat::expect_equal(dep$n_input_t[dep$item_cbs_code == 2511L], 750)
  testthat::expect_equal(dep$n_input_t[dep$item_cbs_code == 2807L], 250)
  testthat::expect_equal(dep$n_input_t[dep$item_cbs_code == 3000L], 500)
})

testthat::test_that("non-item inputs abort when no support can be derived", {
  # Dropping data$type_cropland does not remove the input, it makes the reader
  # fall back to WHEP_TYPE_CROPLAND_PATH. Without pinning the variable the test
  # reads whatever gridded cropland the machine happens to have configured and
  # asserts "no land surface exists" while one is being loaded -- so it checks
  # the branch it is named after only where the data is absent, which is never
  # the machines that have it. Since whep#1475 an unset variable falls back to
  # the spatialize-type-cropland pin, so the pin is stubbed as unreachable too.
  withr::local_envvar(WHEP_TYPE_CROPLAND_PATH = NA)
  testthat::local_mocked_bindings(
    whep_read_file = function(...) cli::cli_abort("board is down"),
    .package = "whep"
  )
  data <- .nbi_full_data()
  data$ag_land_support <- NULL
  data$type_cropland <- NULL
  testthat::expect_error(
    whep::build_n_inputs(data = data),
    "WHEP_TYPE_CROPLAND_PATH|ag_land_support|land support"
  )
})

testthat::test_that("the manure engine resolution is never overwritten", {
  testthat::expect_equal(
    whep:::.ni_manure_resolution(list(), "grid"),
    "subnational"
  )
  testthat::expect_equal(
    whep:::.ni_manure_resolution(list(), "polity"),
    "national"
  )
  testthat::expect_equal(
    whep:::.ni_manure_resolution(list(resolution = "national"), "grid"),
    "national"
  )
})

testthat::test_that("the human-N polity key is never a silent NA", {
  # Legacy area_code guard in build_human_n() refuses a non-numeric area_code.
  legacy <- .nbi_legacy_full_data()
  legacy$cell_polity$area_code <- "ESP"
  legacy$cropland_ha$area_code <- "ESP"
  testthat::expect_error(
    whep:::.n_inputs_human(legacy),
    class = "whep_human_n_area_code_unresolved"
  )

  # Native polity_code vocabulary passes through with no NA and no warning.
  out <- testthat::expect_no_warning(whep:::.n_inputs_human(.nbi_full_data()))
  testthat::expect_false(anyNA(out$polity_code))
  testthat::expect_true(is.character(out$polity_code))
})

testthat::test_that("polity resolution is the cell-summed aggregate of grid", {
  grid <- .nbi_inputs("grid")
  polity <- .nbi_inputs("polity")

  expected <- grid |>
    dplyr::summarise(
      n_input_t = sum(.data$n_input_t),
      .by = c("polity_code", "item_cbs_code", "year", "fert_type")
    ) |>
    dplyr::arrange(
      .data$polity_code,
      .data$item_cbs_code,
      .data$year,
      .data$fert_type
    )
  got <- polity |>
    dplyr::arrange(
      .data$polity_code,
      .data$item_cbs_code,
      .data$year,
      .data$fert_type
    )

  testthat::expect_equal(
    sum(got$n_input_t),
    sum(expected$n_input_t),
    tolerance = 1e-6
  )
  testthat::expect_equal(nrow(got), nrow(expected))
})

testthat::test_that("manure_type maps to manure_solid/manure_liquid/excreta", {
  out <- .nbi_inputs()
  manure <- out[
    out$fert_type %in% c("manure_solid", "manure_liquid", "excreta"),
  ]
  testthat::expect_true(nrow(manure) > 0)
  # polity_code carried directly from the manure engine's territory string.
  testthat::expect_true(all(manure$polity_code == .nbi_pol))
})

testthat::test_that("manure territory resolves an iso3c code on legacy inputs", {
  intake <- nb_fixture_livestock_intake()
  intake$territory <- "ESP"
  gridded <- nb_fixture_gridded()
  gridded$crops$territory <- "ESP"
  gridded$grass$territory <- "ESP"
  data <- .nbi_legacy_full_data()
  data$livestock_intake <- intake
  data$gridded <- gridded

  testthat::expect_warning(
    out <- whep::build_n_inputs(data = data),
    "deprecated"
  )
  manure <- out[
    out$fert_type %in% c("manure_solid", "manure_liquid", "excreta"),
  ]
  testthat::expect_true(nrow(manure) > 0)
  testthat::expect_true(all(manure$area_code == 203L))
})

testthat::test_that("an unresolvable manure territory aborts rather than propagating NA", {
  intake <- nb_fixture_livestock_intake()
  intake$territory <- "NOT_A_REAL_CODE"
  gridded <- nb_fixture_gridded()
  gridded$crops$territory <- "NOT_A_REAL_CODE"
  gridded$grass$territory <- "NOT_A_REAL_CODE"
  data <- .nbi_legacy_full_data()
  data$livestock_intake <- intake
  data$gridded <- gridded

  testthat::expect_error(whep::build_n_inputs(data = data))
})

testthat::test_that("years filters the assembled output", {
  data <- .nbi_full_data()
  out <- whep::build_n_inputs(years = 2010L, data = data)
  testthat::expect_true(all(out$year == 2010L))
})

testthat::test_that("example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_n_inputs(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c(
      "lon",
      "lat",
      "polity_code",
      "item_cbs_code",
      "year",
      "fert_type",
      "n_input_t"
    )
  )
  expected_present <- c(
    "bnf",
    "synthetic",
    "deposition",
    "human",
    "som_mineralization"
  )
  testthat::expect_true(all(expected_present %in% out$fert_type))
})

testthat::test_that("resolution argument is validated", {
  testthat::expect_error(
    whep::build_n_inputs(resolution = "province", data = .nbi_full_data()),
    "resolution"
  )
})

testthat::test_that("recycling is the soil-returned residue by default", {
  # nb_fixture_npp_input() supplies residue_dm_t but not residue_soil_dm_t, so the
  # residue destinies are applied before the N partition: only the residue
  # left on the field is recycled, never the gross residue.
  out <- .nbi_inputs()
  rec <- out[out$fert_type == "recycling", ]
  testthat::expect_true(nrow(rec) > 0)
  testthat::expect_true(all(rec$method_recycling_n == "residue_soil_returned"))
  # By hand: root N plus the soil destiny of the residue, through the same
  # destiny call with the polity's regions.
  npp <- .nbi_to_polity(nb_fixture_npp_input()) |>
    whep::add_polity_region(
      cols = c("region_krausmann", "region_un_sub"),
      polity_col = "polity_code"
    ) |>
    whep::calculate_residue_destinies() |>
    whep::calculate_npp_carbon_nitrogen()
  testthat::expect_equal(
    sum(rec$n_input_t),
    npp$root_n_t + npp$residue_soil_n_t
  )
  testthat::expect_lt(npp$residue_soil_n_t, npp$residue_n_t)
})

testthat::test_that("gross residue N is recycled only on explicit request, stamped", {
  soil <- .nbi_inputs()
  data <- .nbi_full_data()
  data$recycling_residue_basis <- "total_residue"
  gross <- whep::build_n_inputs(data = data)
  rec <- gross[gross$fert_type == "recycling", ]
  testthat::expect_true(all(rec$method_recycling_n == "total_residue"))
  npp <- whep::calculate_npp_carbon_nitrogen(nb_fixture_npp_input())
  testthat::expect_equal(sum(rec$n_input_t), npp$root_n_t + npp$residue_n_t)
  testthat::expect_gt(
    sum(rec$n_input_t),
    sum(soil$n_input_t[soil$fert_type == "recycling"])
  )
  data$recycling_residue_basis <- "gross"
  testthat::expect_error(
    whep::build_n_inputs(data = data),
    "recycling_residue_basis"
  )
})

testthat::test_that("a supplied NPP table without the soil residue is refused under the soil basis", {
  # The destinies run on `npp_n_input`; a pre-computed NPP result handed in
  # as the balance's cache cannot be re-split, so it must carry the column.
  data <- list(
    .npp_cache = whep::calculate_npp_carbon_nitrogen(nb_fixture_npp_input())
  )
  testthat::expect_error(
    whep:::.n_inputs_recycling(data),
    class = "whep_recycling_basis_missing"
  )
})

testthat::test_that("recycling stamps the soil-returned basis when supplied", {
  data <- .nbi_full_data()
  data$npp_n_input <- dplyr::mutate(
    data$npp_n_input,
    residue_soil_dm_t = .data$residue_dm_t * 0.4
  )
  out <- whep::build_n_inputs(data = data)
  rec <- out[out$fert_type == "recycling", ]
  testthat::expect_true(nrow(rec) > 0)
  testthat::expect_true(all(rec$method_recycling_n == "residue_soil_returned"))
})

testthat::test_that("recycling basis switch changes n_input_t and is stamped", {
  total_data <- .nbi_full_data()
  total_data$recycling_residue_basis <- "total_residue"
  total_basis <- whep::build_n_inputs(data = total_data)
  soil_data <- .nbi_full_data()
  soil_data$npp_n_input <- dplyr::mutate(
    soil_data$npp_n_input,
    residue_soil_dm_t = .data$residue_dm_t * 0.4
  )
  soil_basis <- whep::build_n_inputs(data = soil_data)

  total_n <- total_basis$n_input_t[total_basis$fert_type == "recycling"]
  soil_n <- soil_basis$n_input_t[soil_basis$fert_type == "recycling"]
  # The soil-returned basis must be strictly smaller (residue removed for
  # feed/fuel is excluded), and the two calls must carry different stamps.
  testthat::expect_lt(soil_n, total_n)
  testthat::expect_false(
    identical(
      unique(total_basis$method_recycling_n[
        total_basis$fert_type == "recycling"
      ]),
      unique(soil_basis$method_recycling_n[
        soil_basis$fert_type == "recycling"
      ])
    )
  )
})

testthat::test_that("method_recycling_n is NA for non-recycling fert_types", {
  out <- .nbi_inputs()
  non_rec <- out[out$fert_type != "recycling", ]
  testthat::expect_true(all(is.na(non_rec$method_recycling_n)))
})

testthat::test_that("an unmapped Cropland crop name aborts rather than NA", {
  data <- .nbi_full_data()
  data$gridded$crops$crop <- "mixed cereals not a real crop"

  testthat::expect_error(
    whep::build_n_inputs(data = data),
    "item_cbs_code"
  )
})

testthat::test_that("a code-keyed Cropland crop resolves without NA", {
  # The default fixture crop is "44" (Barley's item_prod_code); its manure rows
  # must carry a real item_cbs_code, never NA_integer_.
  out <- .nbi_inputs()
  cropland_manure <- out[
    out$fert_type %in%
      c("manure_solid", "manure_liquid") &
      out$item_cbs_code != 3000L,
  ]
  testthat::expect_true(nrow(cropland_manure) > 0)
  testthat::expect_true(all(!is.na(cropland_manure$item_cbs_code)))
})

testthat::test_that("the crops layer the carbon path builds resolves (#788)", {
  # THE regression this file did not have: every nitrogen test injected its own
  # gridded fixture, so none ever fed the nitrogen path the layer the carbon
  # path actually produces. .sci_manure_crop_layer() keys `crop` by
  # as.character(item_prod_code); the nitrogen side used to resolve it by NAME
  # only and aborted on all of it (9298 rows / 1.383e9 ha for real 2010 data).
  production <- tibble::tribble(
    ~area_code, ~year, ~item_prod_code, ~item_cbs_code, ~live_anim_code,
    ~unit, ~value,
    10L, 2010L, "15", 2511L, NA_integer_, "ha", 100,
    10L, 2010L, "44", 2513L, NA_integer_, "ha", 50,
    10L, 2010L, "56", 2514L, NA_integer_, "ha", 25,
    # Grass and livestock rows the layer must exclude.
    10L, 2010L, "3000", 3000L, NA_integer_, "ha", 400,
    10L, 2010L, "867", 2731L, 866L, "ha", 10
  )
  layer <- whep:::.sci_manure_crop_layer(production)
  testthat::expect_setequal(layer$crop, c("15", "44", "56"))

  # Resolves with no abort and without taking the deprecated name bridge, and
  # to the crosswalk's own item_cbs_code -- an invariant, not a hand-picked
  # expectation. Narrowed to the bridge's own condition class: a bare
  # expect_no_warning() also catches dplyr's lifecycle warnings, which fire
  # from unrelated code and differ by dplyr version (the dplyr 1.2.0
  # deprecation that first exposed this is gone -- whep#850 removed the last
  # dplyr::case_match() call -- but the next one will arrive the same way).
  resolved <- testthat::expect_no_warning(
    whep:::.ni_crop_to_item_cbs(layer$crop),
    class = "whep_crop_key_name_deprecated"
  )
  expected <- whep:::.ni_item_cbs_from_prod(layer$crop)
  testthat::expect_equal(resolved, expected)
  testthat::expect_false(anyNA(resolved))
})

testthat::test_that("the code key survives the full nitrogen assembly (#788)", {
  # End to end through build_n_inputs(), with the crops layer keyed the way
  # .sci_manure_crop_layer() keys it, and without taking the name bridge.
  #
  # The assertion is narrowed twice over, for two different reasons:
  #  * NOT bare. A bare expect_no_warning() failed in CI on dplyr 1.2.0, which
  #    deprecates dplyr::case_match() and so warned from
  #    .ni_manure_fert_type() -- unrelated to the key under test, and invisible
  #    on an older dplyr. That call is gone (whep#850) and
  #    test_dplyr_deprecations.R now guards against its return, but the
  #    narrowing stays: the next dplyr deprecation would land the same way.
  #  * By MESSAGE, not by condition class. build_n_inputs() reaches the
  #    resolver from inside dplyr::mutate(), which catches an inner warning and
  #    re-signals its own chained one ("There was 1 warning in
  #    `dplyr::mutate()`"). The chained warning keeps the original TEXT but not
  #    its class, so a class filter here matches nothing and would pass
  #    vacuously. The class assertion lives on the direct call above instead.
  data <- .nbi_full_data()
  data$gridded$crops$crop <- "15"

  out <- testthat::expect_no_warning(
    whep::build_n_inputs(data = data),
    message = "Resolving the manure"
  )
  cropland_manure <- out[
    out$fert_type %in%
      c("manure_solid", "manure_liquid") &
      !is.na(out$item_cbs_code) &
      out$item_cbs_code != 3000L,
  ]
  testthat::expect_true(nrow(cropland_manure) > 0)
  # 15 is Wheat -> item_cbs_code 2511.
  testthat::expect_setequal(cropland_manure$item_cbs_code, 2511L)
})

testthat::test_that("a name-keyed crop still resolves but warns as deprecated", {
  # The condition class is asserted where it survives: on a direct call, with
  # no dplyr::mutate() in between to re-signal the warning and drop its class.
  testthat::expect_warning(
    whep:::.ni_crop_to_item_cbs("barley"),
    class = "whep_crop_key_name_deprecated"
  )

  data <- .nbi_full_data()
  data$gridded$crops$crop <- "barley"

  # End to end, the assertion is on the bridge's own wording rather than the
  # bare word "deprecated", which dplyr's lifecycle warnings carry too -- a
  # loose match could pass for the wrong reason.
  testthat::expect_warning(
    out <- whep::build_n_inputs(data = data),
    "Resolving the manure"
  )
  cropland_manure <- out[
    out$fert_type %in%
      c("manure_solid", "manure_liquid") &
      !is.na(out$item_cbs_code) &
      out$item_cbs_code != 3000L,
  ]
  testthat::expect_true(nrow(cropland_manure) > 0)
  # The name bridge must land on the same item_cbs_code the code key gives.
  testthat::expect_setequal(cropland_manure$item_cbs_code, 2513L)
})

testthat::test_that("trying codes before names can never steal a match", {
  # The resolution order is only safe while no item_prod NAME equals a
  # DIFFERENT item_prod_code. `Fallow` is the crosswalk's one name/code
  # collision and both its rows are the same item, so the order is unambiguous;
  # this guard fails if a future crosswalk edit breaks that.
  pairs <- whep::items_prod_full |>
    dplyr::transmute(
      code = as.character(.data$item_prod_code),
      name_lower = stringr::str_to_lower(.data$item_prod)
    ) |>
    dplyr::filter(!is.na(.data$code), !is.na(.data$name_lower))
  clashing <- pairs |>
    dplyr::filter(.data$name_lower %in% pairs$code) |>
    dplyr::filter(.data$name_lower != stringr::str_to_lower(.data$code))
  testthat::expect_equal(nrow(clashing), 0L)
})

testthat::test_that("item_prod_code is a unique key onto item_cbs_code", {
  # The reason the code key is canonical: it is 1:1, and the name key is not.
  by_code <- whep::items_prod_full |>
    dplyr::transmute(
      code = as.character(.data$item_prod_code),
      item_cbs_code = whep:::.as_integer_quiet(.data$item_cbs_code)
    ) |>
    dplyr::filter(!is.na(.data$code), !is.na(.data$item_cbs_code)) |>
    dplyr::distinct()
  testthat::expect_false(any(duplicated(by_code$code)))
})

testthat::test_that("unattributed Cropland manure is not mislabeled as grass", {
  applied <- tibble::tibble(
    year = 2010L,
    territory = "10",
    sub_territory = "0.25_50.25",
    land_use = "Cropland",
    crop = NA_character_,
    manure_type = "Solid",
    applied_n = 5
  )

  out <- whep:::.manure_to_n_inputs(applied)

  testthat::expect_equal(out$fert_type, "manure_solid")
  testthat::expect_true(is.na(out$item_cbs_code))
})

testthat::test_that("unattributed Cropland manure stays on cropland support", {
  inputs <- dplyr::bind_rows(
    whep:::.ni_empty(),
    tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = .nbi_pol,
      item_cbs_code = NA_integer_,
      year = 2010L,
      fert_type = "manure_solid",
      n_input_t = 5,
      method_recycling_n = NA_character_,
      method_synthetic = NA_character_
    )
  )

  out <- whep:::.ni_allocate_unattributed(
    inputs,
    list(ag_land_support = .nbi_ag_land_support())
  )

  testthat::expect_setequal(out$item_cbs_code, c(2511L, 2807L))
  testthat::expect_false(3000L %in% out$item_cbs_code)
  testthat::expect_equal(sum(out$n_input_t), 5)
  testthat::expect_equal(
    out$n_input_t[match(c(2511L, 2807L), out$item_cbs_code)],
    c(3.5, 1.5)
  )
})

# Two non-item streams, one of them on a cell the support does not cover, so
# the allocation loses mass and the guard fires. whep#792 reached that abort
# knowing only the total, which is why the stream decomposition is asserted.
.nbi_unallocatable_inputs <- function() {
  dplyr::bind_rows(
    whep:::.ni_empty(),
    tibble::tribble(
      ~lon, ~lat,  ~polity_code, ~year, ~fert_type,           ~n_input_t,
      0.25, 50.25, .nbi_pol,     2010L, "deposition",         4,
      0.75, 50.25, .nbi_pol,     2010L, "som_mineralization", 1400,
      0.75, 50.75, .nbi_pol,     2010L, "som_mineralization", 9
    ) |>
      dplyr::mutate(
        item_cbs_code = NA_integer_,
        method_recycling_n = NA_character_,
        method_synthetic = NA_character_
      )
  )
}

# The carbon balance is marched over a spin-up (whep#798) and handed to
# build_n_inputs() whole, while the land support is built for the driven year
# only. Every spin-up year of SOM mineralization therefore has no support at
# all, so it must be dropped before the allocation rather than after it.
.nbi_spinup_carbon_balance <- function() {
  dplyr::bind_rows(
    .nbi_carbon_balance(),
    tibble::tribble(
      ~lon, ~lat,  ~polity_code, ~land_use,  ~year, ~area_ha, ~son_change_kgn_ha,
      0.25, 50.25, .nbi_pol,     "Cropland", 2009L, 50,       4000,
      0.25, 50.25, .nbi_pol,     "Cropland", 2008L, 50,       4000
    )
  )
}

testthat::test_that("a marched carbon balance does not reach the allocation", {
  data <- .nbi_full_data()
  data$carbon_balance <- .nbi_spinup_carbon_balance()

  out <- whep::build_n_inputs(years = 2010L, data = data)

  som <- out[out$fert_type == "som_mineralization", ]
  testthat::expect_setequal(out$year, 2010L)
  # Only the driven year's 12 kg N/ha over 50 ha survives; the two spin-up
  # years are neither allocated nor counted against the support.
  testthat::expect_equal(sum(som$n_input_t), 0.6, tolerance = 1e-8)
})

testthat::test_that("the abort names years the support does not cover", {
  data <- .nbi_full_data()
  data$carbon_balance <- .nbi_spinup_carbon_balance()

  err <- testthat::expect_error(
    whep::build_n_inputs(data = data),
    class = "whep_n_unallocated_non_item"
  )
  message <- cli::ansi_strip(paste(
    rlang::cnd_message(err, prefix = FALSE),
    collapse = " "
  ))

  testthat::expect_match(message, "outside the support's span entirely")
  testthat::expect_match(message, "2008")
  testthat::expect_match(message, "2009")
})

testthat::test_that("unallocatable non-item nitrogen names its streams", {
  err <- testthat::expect_error(
    whep:::.ni_allocate_unattributed(
      .nbi_unallocatable_inputs(),
      list(ag_land_support = .nbi_ag_land_support())
    ),
    class = "whep_n_unallocated_non_item"
  )
  message <- cli::ansi_strip(paste(
    rlang::cnd_message(err, prefix = FALSE),
    collapse = " "
  ))

  # The stream carrying the implausible mass, and how much of it went nowhere.
  testthat::expect_match(message, "som_mineralization 1409 t N")
  testthat::expect_match(message, "Unallocated by stream")
  testthat::expect_match(message, "unallocated: 1409 t N")
  # Deposition allocated in full, so it must not appear as unallocated.
  testthat::expect_match(message, "deposition 4 t N")
  testthat::expect_match(message, "2 source rows sit on a cell-year with no")
})

# Non-item nitrogen stranded on a cell with no cropland support, in a polity
# that HAS cropland support elsewhere. That is the shape a real 2010 run takes:
# build_human_n() carries the urban nitrogen its transport step could not
# deliver back to the source cell, and 1985 of those cells hold no cropland, so
# the allocation join drops 38,425 t of 4.02 Mt (whep#446).
.nbi_stranded_inputs <- function() {
  dplyr::bind_rows(
    whep:::.ni_empty(),
    tibble::tribble(
      ~lon, ~lat,  ~polity_code, ~year, ~fert_type, ~n_input_t,
      0.25, 50.25, .nbi_pol,     2010L, "human",    10,
      0.75, 50.25, .nbi_pol,     2010L, "human",    4
    ) |>
      dplyr::mutate(
        item_cbs_code = NA_integer_,
        method_recycling_n = NA_character_,
        method_synthetic = NA_character_
      )
  )
}

testthat::test_that("stranded non-item nitrogen still aborts by default", {
  testthat::expect_error(
    whep:::.ni_allocate_unattributed(
      .nbi_stranded_inputs(),
      list(ag_land_support = .nbi_ag_land_support())
    ),
    class = "whep_n_unallocated_non_item"
  )
})

# whep#1914: a small non-zero stranded row must still abort under
# method_unsupported = "abort" (and irreducible "reallocate") even when total
# placed mass is large enough that relative diff falls under 1e-8.
testthat::test_that("small non-zero stranded N aborts despite large global mass (#1914)", {
  carbon_abort <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~land_use,  ~year, ~area_ha, ~son_change_kgn_ha,
    0.25, 50.25, .nbi_pol,     "Cropland", 2010L, 1e6,      1e4,
    0.75, 50.25, .nbi_pol,     "Cropland", 2010L, 1,        10
  )
  data_abort <- list(
    carbon_balance = carbon_abort,
    ag_land_support = .nbi_ag_land_support()
  )

  err_abort <- testthat::expect_error(
    suppressMessages(whep::build_n_inputs(
      years = 2010L,
      method_unsupported = "abort",
      data = data_abort
    )),
    class = "whep_n_unallocated_non_item"
  )
  msg_abort <- cli::ansi_strip(paste(
    rlang::cnd_message(err_abort, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg_abort, "unallocated: 0.01 t N", fixed = TRUE)
  testthat::expect_match(msg_abort, "1 source row sits on", fixed = TRUE)

  # Irreducible polity under "reallocate" with 0.01 t N vs 1e7 t N placed.
  carbon_real <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~land_use,  ~year, ~area_ha, ~son_change_kgn_ha,
    0.25, 50.25, .nbi_pol,        "Cropland", 2010L, 1e6,      1e4,
    0.75, 50.25, "ISL-1800-2025", "Cropland", 2010L, 1,        10
  )
  err_real <- testthat::expect_error(
    suppressMessages(whep::build_n_inputs(
      years = 2010L,
      method_unsupported = "reallocate",
      data = list(
        carbon_balance = carbon_real,
        ag_land_support = .nbi_ag_land_support()
      )
    )),
    class = "whep_n_unallocated_non_item"
  )
  msg_real <- cli::ansi_strip(paste(
    rlang::cnd_message(err_real, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg_real, "unallocated: 0.01 t N", fixed = TRUE)
})

testthat::test_that("zero and NA unplaced rows stay harmless while placed mass still reconciles", {
  zero_and_na <- dplyr::bind_rows(
    whep:::.ni_empty(),
    tibble::tribble(
      ~lon, ~lat,  ~polity_code, ~year, ~fert_type, ~n_input_t,
      0.25, 50.25, .nbi_pol,     2010L, "human",    1e7,
      0.75, 50.25, .nbi_pol,     2010L, "human",    0,
      0.75, 50.75, .nbi_pol,     2010L, "human",    NA_real_
    ) |>
      dplyr::mutate(
        item_cbs_code = NA_integer_,
        method_recycling_n = NA_character_,
        method_synthetic = NA_character_
      )
  )
  out <- suppressMessages(whep:::.ni_allocate_unattributed(
    zero_and_na,
    list(ag_land_support = .nbi_ag_land_support()),
    method_unsupported = "abort"
  ))
  testthat::expect_equal(sum(out$n_input_t), 1e7, tolerance = 1e-8)

  # A zero-mass unplaced row alongside a non-zero unplaced row still aborts
  # and reports only the non-zero lost row.
  mixed <- dplyr::bind_rows(
    zero_and_na,
    tibble::tibble(
      lon = 1.25,
      lat = 50.25,
      polity_code = .nbi_pol,
      item_cbs_code = NA_integer_,
      year = 2010L,
      fert_type = "som_mineralization",
      n_input_t = 0.01,
      method_recycling_n = NA_character_,
      method_synthetic = NA_character_
    )
  )
  err_mixed <- testthat::expect_error(
    suppressMessages(whep:::.ni_allocate_unattributed(
      mixed,
      list(ag_land_support = .nbi_ag_land_support()),
      method_unsupported = "abort"
    )),
    class = "whep_n_unallocated_non_item"
  )
  msg_mixed <- cli::ansi_strip(paste(
    rlang::cnd_message(err_mixed, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg_mixed, "unallocated: 0.01 t N", fixed = TRUE)
  testthat::expect_match(msg_mixed, "1 source row sits on", fixed = TRUE)

  # Even when every row is placed, a scaling mismatch in placement$rows aborts.
  sourced <- tibble::tibble(
    .source_row = 1L,
    lon = 0.25,
    lat = 50.25,
    polity_code = .nbi_pol,
    year = 2010L,
    fert_type = "human",
    n_input_t = 100
  )
  corrupted <- list(
    rows = tibble::tibble(n_input_t = 90),
    placed = 1L
  )
  err_placed <- testthat::expect_error(
    whep:::.ni_check_unallocated(
      sourced,
      corrupted,
      .nbi_ag_land_support(),
      "cropland_area"
    ),
    class = "whep_n_unallocated_non_item"
  )
  msg_placed <- cli::ansi_strip(paste(
    rlang::cnd_message(err_placed, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg_placed, "unallocated: 10 t N", fixed = TRUE)
})

testthat::test_that("reallocate places stranded nitrogen and conserves mass", {
  out <- whep:::.ni_allocate_unattributed(
    .nbi_stranded_inputs(),
    list(ag_land_support = .nbi_ag_land_support()),
    method_unsupported = "reallocate"
  )

  testthat::expect_equal(sum(out$n_input_t), 14)
  testthat::expect_setequal(out$item_cbs_code, c(2511L, 2807L))
  # Both rows land on the polity's only cropland cell, split 700/300 by area.
  testthat::expect_setequal(out$lon, 0.25)
  testthat::expect_equal(
    sum(out$n_input_t[out$item_cbs_code == 2511L]),
    14 * 0.7
  )
  testthat::expect_true(all(out$method_unsupported == "reallocate"))
})

testthat::test_that("drop discards stranded nitrogen and says how much", {
  testthat::expect_warning(
    out <- whep:::.ni_allocate_unattributed(
      .nbi_stranded_inputs(),
      list(ag_land_support = .nbi_ag_land_support()),
      method_unsupported = "drop"
    ),
    "4 t N"
  )

  testthat::expect_equal(sum(out$n_input_t), 10)
  testthat::expect_true(all(out$method_unsupported == "drop"))
})

testthat::test_that("reallocate still aborts when the polity has no cropland", {
  inputs <- dplyr::bind_rows(
    whep:::.ni_empty(),
    tibble::tibble(
      lon = 0.75,
      lat = 50.25,
      polity_code = "ISL-1944-2025",
      item_cbs_code = NA_integer_,
      year = 2010L,
      fert_type = "human",
      n_input_t = 4,
      method_recycling_n = NA_character_,
      method_synthetic = NA_character_
    )
  )

  testthat::expect_error(
    whep:::.ni_allocate_unattributed(
      inputs,
      list(ag_land_support = .nbi_ag_land_support()),
      method_unsupported = "reallocate"
    ),
    class = "whep_n_unallocated_non_item"
  )
})

# Two stranded rows: one in a polity that has cropland elsewhere, one in a
# polity with no cropland support at all. That is the shape of the real 2010
# run, where reallocation placed 1934 of 1985 stranded rows and 51 (834 t N,
# 0.021% of urban N) were in polities with no cropland anywhere.
testthat::test_that("reallocate_drop places what it can and drops the rest", {
  inputs <- dplyr::bind_rows(
    .nbi_stranded_inputs(),
    tibble::tibble(
      lon = 0.75,
      lat = 50.75,
      polity_code = "ISL-1944-2025",
      item_cbs_code = NA_integer_,
      year = 2010L,
      fert_type = "human",
      n_input_t = 2,
      method_recycling_n = NA_character_,
      method_synthetic = NA_character_
    )
  )

  testthat::expect_warning(
    out <- whep:::.ni_allocate_unattributed(
      inputs,
      list(ag_land_support = .nbi_ag_land_support()),
      method_unsupported = "reallocate_drop"
    ),
    "2 t N"
  )

  # 10 + 4 placed, the 2 t in polity 99 dropped.
  testthat::expect_equal(sum(out$n_input_t), 14)
  testthat::expect_true(all(out$method_unsupported == "reallocate_drop"))
})

# whep#1191: `unattributed_method` and `method_unsupported` share one support.
# These pin the coupled semantics so a future split is a visible choice.
testthat::test_that("the agricultural policy widens the stranded rescue", {
  run <- function(policy) {
    suppressMessages(whep:::.ni_allocate_unattributed(
      .nbi_stranded_inputs(),
      list(
        ag_land_support = .nbi_ag_land_support(),
        unattributed_method = policy
      ),
      method_unsupported = "reallocate"
    ))
  }
  narrow <- run("cropland_area")
  wide <- run("agricultural_area")
  grass <- function(x) sum(x$n_input_t[x$item_cbs_code == 3000L])

  testthat::expect_equal(sum(narrow$n_input_t), 14)
  testthat::expect_equal(sum(wide$n_input_t), 14)
  testthat::expect_equal(grass(narrow), 0)
  # Both the locally placed 10 t and the rescued 4 t see 500 of 1500 ha grass.
  testthat::expect_equal(grass(wide), 14 * 500 / 1500, tolerance = 1e-8)
})

testthat::test_that("a grassland-only cell is stranded only under cropland", {
  support <- dplyr::bind_rows(
    .nbi_ag_land_support(),
    tibble::tibble(
      lon = 0.75,
      lat = 50.25,
      polity_code = .nbi_pol,
      item_cbs_code = 3000L,
      year = 2010L,
      land_use = "grassland",
      area_ha = 200
    )
  )

  testthat::expect_error(
    suppressMessages(whep:::.ni_allocate_unattributed(
      .nbi_stranded_inputs(),
      list(ag_land_support = support)
    )),
    class = "whep_n_unallocated_non_item"
  )
  wide <- suppressMessages(whep:::.ni_allocate_unattributed(
    .nbi_stranded_inputs(),
    list(ag_land_support = support, unattributed_method = "agricultural_area")
  ))
  # Not stranded, so the default "abort" never fires: the 4 t stay local.
  testthat::expect_equal(sum(wide$n_input_t), 14)
  testthat::expect_equal(sum(wide$n_input_t[wide$lon == 0.75]), 4)
})

testthat::test_that("the rescue message names the land it spread over", {
  messages <- character()
  withCallingHandlers(
    whep:::.ni_allocate_unattributed(
      .nbi_stranded_inputs(),
      list(
        ag_land_support = .nbi_ag_land_support(),
        unattributed_method = "agricultural_area"
      ),
      method_unsupported = "reallocate"
    ),
    message = function(m) {
      messages <<- c(messages, cli::ansi_strip(conditionMessage(m)))
      invokeRestart("muffleMessage")
    }
  )
  rescue <- stringr::str_subset(messages, "Reallocated")

  testthat::expect_length(rescue, 1L)
  testthat::expect_match(rescue, "cropland and grassland cells", fixed = TRUE)
})

testthat::test_that("excluding leaves nothing for the stranded rule to see", {
  out <- suppressWarnings(whep:::.ni_allocate_unattributed(
    .nbi_stranded_inputs(),
    list(
      ag_land_support = .nbi_ag_land_support(),
      unattributed_method = "exclude"
    ),
    method_unsupported = "abort"
  ))

  testthat::expect_equal(nrow(out), 0L)
  testthat::expect_true(all(out$method_unsupported == "abort"))
})

# Multi-polity offline fixture exercising the full unattributed_method x
# method_unsupported interaction through public build_n_inputs() (whep#1191):
# - AUS-1901-2025: cropland+grassland cell (10 t), grassland-only cell (4 t),
#   landless cell (6 t).
# - ISL-1800-2025 (no cropland anywhere): grassland-only cell (3 t), landless
#   cell (2 t).
# - Optional QAT-1800-2025 (no agricultural land anywhere): landless cell (1 t).
.nbi_interaction_data <- function(include_empty_polity = FALSE) {
  pol_grass <- "ISL-1800-2025"
  pol_empty <- "QAT-1800-2025"
  support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25, 50.25, .nbi_pol,     2511L,          2010L, "cropland",  700,
    0.25, 50.25, .nbi_pol,     2807L,          2010L, "cropland",  300,
    0.25, 50.25, .nbi_pol,     3000L,          2010L, "grassland", 500,
    0.75, 50.25, .nbi_pol,     3000L,          2010L, "grassland", 200,
    2.25, 50.25, pol_grass,    3000L,          2010L, "grassland", 300
  )
  carbon <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~land_use,  ~year, ~area_ha, ~son_change_kgn_ha,
    0.25, 50.25, .nbi_pol,     "Cropland", 2010L, 1000,     10,
    0.75, 50.25, .nbi_pol,     "Cropland", 2010L, 1000,     4,
    1.25, 50.25, .nbi_pol,     "Cropland", 2010L, 1000,     6,
    2.25, 50.25, pol_grass,    "Cropland", 2010L, 1000,     3,
    2.75, 50.25, pol_grass,    "Cropland", 2010L, 1000,     2
  )
  if (isTRUE(include_empty_polity)) {
    carbon <- dplyr::bind_rows(
      carbon,
      tibble::tribble(
        ~lon, ~lat,  ~polity_code, ~land_use,  ~year, ~area_ha, ~son_change_kgn_ha,
        3.25, 50.25, pol_empty,    "Cropland", 2010L, 1000,     1
      )
    )
  }
  list(
    bnf_input = .nbi_to_polity(nb_fixture_bnf_input()),
    carbon_balance = carbon,
    ag_land_support = support
  )
}

testthat::test_that("build_n_inputs covers all unattributed_method x method_unsupported modes", {
  data_2pol <- .nbi_interaction_data(include_empty_polity = FALSE)
  som_rows <- function(x) {
    dplyr::filter(x, .data$fert_type == "som_mineralization")
  }
  grass_t <- function(x) sum(x$n_input_t[x$item_cbs_code == 3000L])
  crop_t <- function(x) sum(x$n_input_t[x$item_cbs_code != 3000L])

  # 1. cropland_area x abort: 4 stranded cells (4 + 6 + 3 + 2 = 15 t N).
  err_ca_abort <- testthat::expect_error(
    suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "cropland_area",
      method_unsupported = "abort",
      data = data_2pol
    )),
    class = "whep_n_unallocated_non_item"
  )
  testthat::expect_match(
    cli::ansi_strip(paste(
      rlang::cnd_message(err_ca_abort, prefix = FALSE),
      collapse = " "
    )),
    "unallocated: 15 t N",
    fixed = TRUE
  )

  # 2. cropland_area x reallocate: ISL has no cropland -> 5 t irreducible abort.
  err_ca_real <- testthat::expect_error(
    suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "cropland_area",
      method_unsupported = "reallocate",
      data = data_2pol
    )),
    class = "whep_n_unallocated_non_item"
  )
  testthat::expect_match(
    cli::ansi_strip(paste(
      rlang::cnd_message(err_ca_real, prefix = FALSE),
      collapse = " "
    )),
    "unallocated: 5 t N",
    fixed = TRUE
  )

  # 3. cropland_area x reallocate_drop: AUS rescued (20 t crop), ISL dropped (5 t).
  testthat::expect_warning(
    ca_rdrop <- suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "cropland_area",
      method_unsupported = "reallocate_drop",
      data = data_2pol
    )),
    "5 t N"
  )
  som_ca_rdrop <- som_rows(ca_rdrop)
  testthat::expect_equal(sum(som_ca_rdrop$n_input_t), 20, tolerance = 1e-8)
  testthat::expect_equal(crop_t(som_ca_rdrop), 20, tolerance = 1e-8)
  testthat::expect_equal(grass_t(som_ca_rdrop), 0)
  testthat::expect_setequal(ca_rdrop$method_unattributed, "cropland_area")
  testthat::expect_setequal(ca_rdrop$method_unsupported, "reallocate_drop")

  # 4. cropland_area x drop: 15 t dropped, only cell 0.25 (10 t crop) stays.
  testthat::expect_warning(
    ca_drop <- suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "cropland_area",
      method_unsupported = "drop",
      data = data_2pol
    )),
    "15 t N"
  )
  som_ca_drop <- som_rows(ca_drop)
  testthat::expect_equal(sum(som_ca_drop$n_input_t), 10, tolerance = 1e-8)
  testthat::expect_equal(grass_t(som_ca_drop), 0)
  testthat::expect_setequal(ca_drop$method_unsupported, "drop")

  # 5. agricultural_area x abort: grassland-only cells (4 t, 3 t) stay local;
  #    only truly landless cells (6 t, 2 t = 8 t N) abort.
  err_ag_abort <- testthat::expect_error(
    suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "agricultural_area",
      method_unsupported = "abort",
      data = data_2pol
    )),
    class = "whep_n_unallocated_non_item"
  )
  msg_ag_abort <- cli::ansi_strip(paste(
    rlang::cnd_message(err_ag_abort, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg_ag_abort, "unallocated: 8 t N", fixed = TRUE)
  testthat::expect_match(msg_ag_abort, "2 source rows", fixed = TRUE)
  testthat::expect_match(
    msg_ag_abort,
    "no cropland and grassland support",
    fixed = TRUE
  )

  # 6. agricultural_area x reallocate: succeeds where cropland_area aborted;
  #    conserves all 25 t N, rescuing both AUS (6 t over 1700 ha) and ISL (2 t
  #    over 300 ha grassland).
  ag_real <- suppressMessages(whep::build_n_inputs(
    years = 2010L,
    unattributed_method = "agricultural_area",
    method_unsupported = "reallocate",
    data = data_2pol
  ))
  som_ag_real <- som_rows(ag_real)
  exp_crop_real <- 10 * (1000 / 1500) + 6 * (1000 / 1700)
  exp_grass_real <- 10 * (500 / 1500) + 4 + 6 * (700 / 1700) + 3 + 2
  testthat::expect_equal(sum(som_ag_real$n_input_t), 25, tolerance = 1e-8)
  testthat::expect_equal(crop_t(som_ag_real), exp_crop_real, tolerance = 1e-8)
  testthat::expect_equal(grass_t(som_ag_real), exp_grass_real, tolerance = 1e-8)
  testthat::expect_setequal(ag_real$method_unattributed, "agricultural_area")
  testthat::expect_setequal(ag_real$method_unsupported, "reallocate")

  # 7. agricultural_area x reallocate_drop: 0 irreducible -> no warning,
  #    identical mass split to reallocate.
  testthat::expect_no_warning(
    ag_rdrop <- suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "agricultural_area",
      method_unsupported = "reallocate_drop",
      data = data_2pol
    ))
  )
  som_ag_rdrop <- som_rows(ag_rdrop)
  testthat::expect_equal(sum(som_ag_rdrop$n_input_t), 25, tolerance = 1e-8)
  testthat::expect_equal(crop_t(som_ag_rdrop), exp_crop_real, tolerance = 1e-8)
  testthat::expect_equal(
    grass_t(som_ag_rdrop),
    exp_grass_real,
    tolerance = 1e-8
  )
  testthat::expect_setequal(ag_rdrop$method_unsupported, "reallocate_drop")

  # 8. agricultural_area x drop: only landless cells (8 t) dropped; grassland-
  #    only cells (4 t, 3 t) stay local on CBS 3000.
  w_ag_drop <- testthat::expect_warning(
    ag_drop <- suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "agricultural_area",
      method_unsupported = "drop",
      data = data_2pol
    )),
    "8 t N"
  )
  testthat::expect_match(
    cli::ansi_strip(rlang::cnd_message(w_ag_drop, prefix = FALSE)),
    "no cropland and grassland support",
    fixed = TRUE
  )
  som_ag_drop <- som_rows(ag_drop)
  testthat::expect_equal(sum(som_ag_drop$n_input_t), 17, tolerance = 1e-8)
  testthat::expect_equal(
    crop_t(som_ag_drop),
    10 * (1000 / 1500),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    grass_t(som_ag_drop),
    10 * (500 / 1500) + 4 + 3,
    tolerance = 1e-8
  )
  testthat::expect_setequal(ag_drop$method_unsupported, "drop")

  # 9. exclude x every method_unsupported: never aborts, removes all 25 t SOM,
  #    keeps crop-attributed BNF untouched, stamps both method columns.
  for (ms in c("abort", "reallocate", "reallocate_drop", "drop")) {
    testthat::expect_warning(
      ex_out <- whep::build_n_inputs(
        years = 2010L,
        unattributed_method = "exclude",
        method_unsupported = ms,
        data = data_2pol
      ),
      class = "whep_n_unattributed_excluded"
    )
    testthat::expect_equal(nrow(som_rows(ex_out)), 0L)
    testthat::expect_true(all(ex_out$fert_type == "bnf"))
    testthat::expect_setequal(ex_out$method_unattributed, "exclude")
    testthat::expect_setequal(ex_out$method_unsupported, ms)
  }
})

testthat::test_that("agricultural_area still leaves ag-land-free polities irreducible", {
  data_3pol <- .nbi_interaction_data(include_empty_polity = TRUE)
  som_rows <- function(x) {
    dplyr::filter(x, .data$fert_type == "som_mineralization")
  }

  # QAT has neither cropland nor grassland, so agricultural_area + reallocate
  # still aborts on QAT's 1 t N.
  err <- testthat::expect_error(
    suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "agricultural_area",
      method_unsupported = "reallocate",
      data = data_3pol
    )),
    class = "whep_n_unallocated_non_item"
  )
  msg <- cli::ansi_strip(paste(
    rlang::cnd_message(err, prefix = FALSE),
    collapse = " "
  ))
  testthat::expect_match(msg, "unallocated: 1 t N", fixed = TRUE)
  testthat::expect_match(msg, "no cropland and grassland support", fixed = TRUE)

  # reallocate_drop rescues ISL (5 t) onto grassland and drops only QAT (1 t).
  w_ag <- testthat::expect_warning(
    ag_rdrop <- suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "agricultural_area",
      method_unsupported = "reallocate_drop",
      data = data_3pol
    )),
    "1 t N"
  )
  testthat::expect_match(
    cli::ansi_strip(rlang::cnd_message(w_ag, prefix = FALSE)),
    "no cropland and grassland support",
    fixed = TRUE
  )
  testthat::expect_equal(
    sum(som_rows(ag_rdrop)$n_input_t),
    25,
    tolerance = 1e-8
  )

  # Under cropland_area, reallocate_drop drops both ISL (5 t) and QAT (1 t).
  testthat::expect_warning(
    ca_rdrop <- suppressMessages(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "cropland_area",
      method_unsupported = "reallocate_drop",
      data = data_3pol
    )),
    "6 t N"
  )
  testthat::expect_equal(
    sum(som_rows(ca_rdrop)$n_input_t),
    20,
    tolerance = 1e-8
  )
})

testthat::test_that("human_n_method_residual runs before unattributed_method on grassland-only cells", {
  pol_grass <- "ISL-1800-2025"
  # Cell (2.25, 50.25) is 4 half-degree steps from AUS's cropland at (0.25, 50.25),
  # outside ring-1 transport, and has only grassland. ISL has only grassland at
  # (4.25, 50.25) and no cropland anywhere.
  cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~polity_frac, ~cell_area_ha,
    0.25, 50.25, .nbi_pol,     1,            3000,
    2.25, 50.25, .nbi_pol,     1,            3000,
    4.25, 50.25, pol_grass,    1,            3000
  )
  total_pop <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~year, ~population,
    0.25, 50.25, .nbi_pol,     2010L, 1000,
    2.25, 50.25, .nbi_pol,     2010L, 1000,
    4.25, 50.25, pol_grass,    2010L, 1000
  )
  cropland_ha <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~year, ~cropland_ha,
    0.25, 50.25, .nbi_pol,     2010L, 1000
  )
  support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25, 50.25, .nbi_pol,     2511L,          2010L, "cropland",  700,
    0.25, 50.25, .nbi_pol,     2807L,          2010L, "cropland",  300,
    0.25, 50.25, .nbi_pol,     3000L,          2010L, "grassland", 500,
    2.25, 50.25, .nbi_pol,     3000L,          2010L, "grassland", 200,
    4.25, 50.25, pol_grass,    3000L,          2010L, "grassland", 300
  )
  base_data <- list(
    total_population = total_pop,
    cropland_ha = cropland_ha,
    cell_polity = cell_polity,
    nhx = nb_fixture_nhx(),
    noy = nb_fixture_noy(),
    ag_land_support = support
  )

  # Default nearest + cropland_area + abort aborts on ISL (cropland-free polity).
  testthat::expect_error(
    suppressMessages(suppressWarnings(whep::build_n_inputs(
      years = 2010L,
      unattributed_method = "cropland_area",
      method_unsupported = "abort",
      data = base_data
    ))),
    class = "whep_n_unallocated_non_item"
  )

  # Default nearest + agricultural_area + abort succeeds: build_human_n() moves
  # AUS cell (2.25) onto cropland cell (0.25) BEFORE unattributed_method runs,
  # while ISL cell (4.25) stays stranded in build_human_n() and lands locally
  # on ISL's grassland (CBS 3000).
  ag_nearest <- suppressMessages(suppressWarnings(whep::build_n_inputs(
    years = 2010L,
    unattributed_method = "agricultural_area",
    method_unsupported = "abort",
    data = base_data
  )))
  human_nearest <- dplyr::filter(ag_nearest, .data$fert_type == "human")
  testthat::expect_equal(
    sum(human_nearest$n_input_t[human_nearest$lon == 2.25]),
    0
  )
  isl_rows <- dplyr::filter(human_nearest, .data$polity_code == pol_grass)
  testthat::expect_gt(sum(isl_rows$n_input_t), 0)
  testthat::expect_setequal(isl_rows$item_cbs_code, 3000L)

  # With human_n_method_residual = "keep", AUS cell (2.25) is not moved to
  # cropland first, so agricultural_area places its human N locally on CBS 3000.
  keep_data <- utils::modifyList(
    base_data,
    list(human_n_method_residual = "keep")
  )
  ag_keep <- suppressMessages(suppressWarnings(whep::build_n_inputs(
    years = 2010L,
    unattributed_method = "agricultural_area",
    method_unsupported = "abort",
    data = keep_data
  )))
  human_keep <- dplyr::filter(ag_keep, .data$fert_type == "human")
  aus_grass_cell <- dplyr::filter(human_keep, .data$lon == 2.25)
  testthat::expect_gt(sum(aus_grass_cell$n_input_t), 0)
  testthat::expect_setequal(aus_grass_cell$item_cbs_code, 3000L)
  # Both conserve total human N identically.
  testthat::expect_equal(
    sum(human_keep$n_input_t),
    sum(human_nearest$n_input_t),
    tolerance = 1e-8
  )

  # Atmospheric deposition joins directly onto ag_land_support (cropland and
  # grassland) before .ni_allocate_unattributed(), so exclude removes human N
  # without removing deposition.
  ex_out <- suppressMessages(suppressWarnings(whep::build_n_inputs(
    years = 2010L,
    unattributed_method = "exclude",
    method_unsupported = "abort",
    data = base_data
  )))
  testthat::expect_equal(sum(ex_out$fert_type == "human"), 0L)
  testthat::expect_equal(
    sum(ex_out$n_input_t[ex_out$fert_type == "deposition"]),
    sum(ag_nearest$n_input_t[ag_nearest$fert_type == "deposition"]),
    tolerance = 1e-8
  )
})

testthat::test_that("build_n_inputs refuses an unknown unsupported rule", {
  testthat::expect_error(
    whep::build_n_inputs(
      method_unsupported = "smear",
      data = .nbi_full_data()
    ),
    class = "rlang_error"
  )
})

testthat::test_that("build_n_inputs stamps the unsupported rule it used", {
  out <- whep::build_n_inputs(years = 2010L, data = .nbi_full_data())

  testthat::expect_true("method_unsupported" %in% names(out))
  testthat::expect_true(all(out$method_unsupported == "abort"))
})

testthat::test_that("every placed non-item tonne survives the allocation", {
  inputs <- dplyr::filter(
    .nbi_unallocatable_inputs(),
    is.na(.data$lon) | .data$lon == 0.25
  )

  out <- whep:::.ni_allocate_unattributed(
    inputs,
    list(ag_land_support = .nbi_ag_land_support())
  )

  testthat::expect_equal(sum(out$n_input_t), 4)
  testthat::expect_setequal(out$item_cbs_code, c(2511L, 2807L))
})

testthat::test_that("transported manure is retained as an unattributed agricultural input", {
  applied <- tibble::tibble(
    year = 2010L,
    territory = "10",
    sub_territory = "0.25_50.25",
    land_use = "transported",
    crop = NA_character_,
    manure_type = "Liquid",
    applied_n = 7
  )

  out <- whep:::.manure_to_n_inputs(applied)

  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$fert_type, "manure_liquid")
  testthat::expect_equal(out$n_input_t, 7)
  testthat::expect_true(is.na(out$item_cbs_code))
})

# whep#532: where nitrogen with no item_cbs_code goes is a choice, so it is
# selectable, reported and stamped. The manure row here is the shape the issue
# found in the gridded surplus: real mass, on agricultural land, with no crop.
.nbi_unattributed_manure <- function() {
  dplyr::bind_rows(
    whep:::.ni_empty(),
    tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = .nbi_pol,
      item_cbs_code = c(2511L, NA_integer_),
      year = 2010L,
      fert_type = c("manure_solid", "manure_liquid"),
      n_input_t = c(3, 20),
      method_recycling_n = NA_character_,
      method_synthetic = NA_character_,
      method_deposition_scope = NA_character_
    )
  )
}

testthat::test_that("the unattributed-nitrogen policy is stamped on every row", {
  out <- NULL
  testthat::expect_message(
    out <- whep::build_n_inputs(data = .nbi_full_data()),
    class = "whep_n_unattributed_allocated"
  )

  testthat::expect_true(rlang::has_name(out, "method_unattributed"))
  testthat::expect_setequal(out$method_unattributed, "cropland_area")
})

testthat::test_that("the excluded policy is still readable from the table", {
  out <- NULL
  testthat::expect_warning(
    out <- whep::build_n_inputs(
      data = .nbi_full_data(),
      unattributed_method = "exclude"
    ),
    class = "whep_n_unattributed_excluded"
  )

  # Under "exclude" no reallocated row survives, so a per-row stamp would make
  # the choice that removed the nitrogen invisible.
  testthat::expect_setequal(out$method_unattributed, "exclude")
  testthat::expect_false(any(is.na(out$item_cbs_code)))
})

# whep#532 asks for the tonnage a missing-item filter removes to be reported,
# not inferred. This ties the reported figure to the mass that actually left,
# so a message that drifts from the arithmetic fails here.
testthat::test_that("the excluded tonnage is the mass that actually left", {
  data <- .nbi_full_data()
  kept <- suppressMessages(whep::build_n_inputs(data = data))

  reported <- NULL
  dropped <- withCallingHandlers(
    whep::build_n_inputs(data = data, unattributed_method = "exclude"),
    whep_n_unattributed_excluded = function(cnd) {
      reported <<- cnd
      rlang::cnd_muffle(cnd)
    }
  )

  lost <- sum(kept$n_input_t) - sum(dropped$n_input_t)
  message <- cli::ansi_strip(paste(
    rlang::cnd_message(reported, prefix = FALSE),
    collapse = " "
  ))

  testthat::expect_gt(lost, 0)
  testthat::expect_match(
    message,
    paste(signif(lost, 6), "t N"),
    fixed = TRUE
  )
  # Every surviving row is crop-attributed, which is what made the loss
  # invisible: the table still looks complete.
  testthat::expect_false(any(is.na(dropped$item_cbs_code)))
})

testthat::test_that("the exclusion names the tonnage it drops", {
  w <- testthat::expect_warning(
    whep:::.ni_allocate_unattributed(
      .nbi_unattributed_manure(),
      list(
        ag_land_support = .nbi_ag_land_support(),
        unattributed_method = "exclude"
      )
    ),
    class = "whep_n_unattributed_excluded"
  )
  message <- cli::ansi_strip(paste(
    rlang::cnd_message(w, prefix = FALSE),
    collapse = " "
  ))

  testthat::expect_match(message, "20 t N")
  testthat::expect_match(message, "manure_liquid 20 t N")
})

testthat::test_that("excluding drops the no-crop manure and keeps the rest", {
  out <- suppressWarnings(
    whep:::.ni_allocate_unattributed(
      .nbi_unattributed_manure(),
      list(
        ag_land_support = .nbi_ag_land_support(),
        unattributed_method = "exclude"
      )
    )
  )

  testthat::expect_equal(sum(out$n_input_t), 3)
  testthat::expect_setequal(out$item_cbs_code, 2511L)
})

testthat::test_that("the cropland default keeps every no-crop tonne on crops", {
  out <- NULL
  testthat::expect_message(
    out <- whep:::.ni_allocate_unattributed(
      .nbi_unattributed_manure(),
      list(ag_land_support = .nbi_ag_land_support())
    ),
    class = "whep_n_unattributed_allocated"
  )

  testthat::expect_equal(sum(out$n_input_t), 23)
  testthat::expect_false(3000L %in% out$item_cbs_code)
  # 700/1000 and 300/1000 of the 20 t, plus the crop-attributed 3 t on 2511.
  testthat::expect_equal(
    sum(out$n_input_t[out$item_cbs_code == 2807L]),
    6,
    tolerance = 1e-8
  )
})

testthat::test_that("the agricultural policy offers grassland the same nitrogen", {
  out <- NULL
  testthat::expect_message(
    out <- whep:::.ni_allocate_unattributed(
      .nbi_unattributed_manure(),
      list(
        ag_land_support = .nbi_ag_land_support(),
        unattributed_method = "agricultural_area"
      )
    ),
    class = "whep_n_unattributed_allocated"
  )

  # Same mass, a different landing: 500 of the support's 1500 ha are grass.
  testthat::expect_equal(sum(out$n_input_t), 23)
  testthat::expect_equal(
    sum(out$n_input_t[out$item_cbs_code == 3000L]),
    20 * 500 / 1500,
    tolerance = 1e-8
  )
})

testthat::test_that("an unknown unattributed_method is refused", {
  testthat::expect_error(
    whep::build_n_inputs(
      data = .nbi_full_data(),
      unattributed_method = "spread_it_around"
    )
  )
  testthat::expect_error(
    whep:::.ni_allocate_unattributed(
      .nbi_unattributed_manure(),
      list(
        ag_land_support = .nbi_ag_land_support(),
        unattributed_method = "spread_it_around"
      )
    )
  )
})

# Synthetic fertiliser: Coello rate-weighted crop split (Task 1.4) ------------

.nis_primary_prod <- function() {
  tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2010L, .nbi_pol,     2511L,          "ha",  100,
    2010L, .nbi_pol,     2514L,          "ha",  100
  )
}
.nis_fertilizer <- function() {
  tibble::tribble(
    ~Element, ~Item, ~Year, ~`Area Code`, ~Value,
    "Agricultural Use", "Nutrient nitrogen N (total)", 2010L, 10L, 1000
  )
}
.nis_coello_rates <- function() {
  tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~kg_n_ha,
    2010L, .nbi_pol,     2511L,          150,
    2010L, .nbi_pol,     2514L,          50
  )
}

testthat::test_that("build_n_inputs conserves FAOSTAT synthetic total", {
  res <- whep::build_n_inputs(
    resolution = "polity",
    data = list(
      primary_prod = .nis_primary_prod(),
      fertilizer = .nis_fertilizer(),
      coello_rates = .nis_coello_rates(),
      synthetic_method = "coello"
    )
  ) |>
    dplyr::filter(.data$fert_type == "synthetic")
  testthat::expect_equal(sum(res$n_input_t), 1000) # national total held
  # wheat takes 0.75 of the 1000 t national total
  testthat::expect_equal(
    res$n_input_t[res$item_cbs_code == 2511L],
    750
  )
  testthat::expect_equal(
    res$n_input_t[res$item_cbs_code == 2514L],
    250
  )
  testthat::expect_true(all(res$method_synthetic == "coello"))
})

testthat::test_that("build_n_inputs area_share method conserves too", {
  res <- whep::build_n_inputs(
    resolution = "polity",
    data = list(
      primary_prod = .nis_primary_prod(),
      fertilizer = .nis_fertilizer(),
      coello_rates = .nis_coello_rates(),
      synthetic_method = "area_share"
    )
  ) |>
    dplyr::filter(.data$fert_type == "synthetic")
  testthat::expect_equal(sum(res$n_input_t), 1000)
  testthat::expect_equal(
    res$n_input_t[res$item_cbs_code == 2511L],
    500
  ) # equal area -> equal split
  testthat::expect_true(all(res$method_synthetic == "area_share"))
})

testthat::test_that("all-zero Coello rates fall back to conserving area shares", {
  zero_rates <- dplyr::mutate(.nis_coello_rates(), kg_n_ha = 0)
  res <- whep::build_n_inputs(
    resolution = "polity",
    data = list(
      primary_prod = .nis_primary_prod(),
      fertilizer = .nis_fertilizer(),
      coello_rates = zero_rates,
      synthetic_method = "coello"
    )
  ) |>
    dplyr::filter(.data$fert_type == "synthetic")
  testthat::expect_equal(sum(res$n_input_t), 1000)
  testthat::expect_equal(res$n_input_t, c(500, 500))
  testthat::expect_true(all(res$method_synthetic == "area_share"))
  testthat::expect_false(anyNA(res$n_input_t))
})

testthat::test_that("build_n_inputs keeps unfolded Sudan/South Sudan synthetic N", {
  res <- whep::build_n_inputs(
    resolution = "polity",
    data = list(
      primary_prod = tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
        2015L, "SDN-2011-2025", 2511L,          "ha",  100,
        2015L, "SDN-2011-2025", 2514L,          "ha",  100,
        2015L, "SSD-2011-2025", 2511L,          "ha",  100
      ),
      fertilizer = tibble::tribble(
        ~Element,           ~Item,                         ~Year, ~`Area Code`, ~Value,
        "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 276L,         700,
        "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 277L,         300,
        "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 5000L,        1e6
      ),
      synthetic_method = "area_share"
    )
  ) |>
    dplyr::filter(.data$fert_type == "synthetic")

  testthat::expect_setequal(
    res$polity_code,
    c("SDN-2011-2025", "SSD-2011-2025")
  )
  # World rollup 5000 contributes nothing; SDN and SSD keep their own totals.
  testthat::expect_equal(sum(res$n_input_t), 1000)
  testthat::expect_equal(
    sum(res$n_input_t[res$polity_code == "SDN-2011-2025"]),
    700
  )
  testthat::expect_equal(
    sum(res$n_input_t[res$polity_code == "SSD-2011-2025"]),
    300
  )
})

testthat::test_that("a duplicate-ISO3 territory no longer shifts later ones", {
  # Regression: the previous inline lookup joined on regions_full$code, where
  # ETH and SDN each carry a second historical row. The join grew the result and
  # shifted every LATER territory onto the wrong country -- c("ESP","ETH","DEU")
  # returned 203, 238, 62, silently turning Germany into Ethiopia PDR.
  #
  # The ISO3 form is now a deprecated bridge that warns, and these assertions
  # are about the resolved codes rather than the warning, so silence it here;
  # the warning itself is asserted in the test below.
  territory_codes <- function(x) {
    suppressWarnings(whep:::.manure_territory_to_area_code(x))
  }
  testthat::expect_equal(
    territory_codes(c("ESP", "ETH", "DEU")),
    c(203L, 238L, 79L)
  )
  testthat::expect_equal(territory_codes(c("SDN", "DEU")), c(276L, 79L))
  # Stringified area codes still pass straight through, mixed with ISO3.
  testthat::expect_equal(territory_codes(c("203", "ETH")), c(203L, 238L))
})

testthat::test_that("the ISO3 territory bridge warns and area codes do not", {
  # #463: territory carried two undocumented vocabularies. The pipeline emits
  # only stringified area codes (feed_intake_redistribute.R:805), while the
  # manure chain's own @examples used ISO3 literals, and the two disagree about
  # what the resolved code means: an ISO3 resolves through polity_area_code, a
  # FABIO aggregation bucket, which for 62 of the 257 ISO3 codes in
  # whep::regions_full is not that territory's own code (measured). 61 land on
  # 999, Rest of World; "SSD" lands on 206, Sudan (former), where the numeric
  # form "277" keeps South Sudan. So the bridge must be audible.
  testthat::expect_warning(
    testthat::expect_equal(
      whep:::.manure_territory_to_area_code(c("ESP", "203")),
      c(203L, 203L)
    ),
    "deprecated"
  )
  # The warning names the offending value, so a caller can find the fixture.
  testthat::expect_warning(
    whep:::.manure_territory_to_area_code("SSD"),
    "SSD"
  )
  # The measured collapse itself: the two vocabularies for South Sudan resolve
  # to different area codes, hence different polities downstream (206 is
  # SDN-2011-2025, 277 is SSD-2011-2025).
  testthat::expect_equal(
    suppressWarnings(whep:::.manure_territory_to_area_code("SSD")),
    277L
  )
  testthat::expect_equal(whep:::.manure_territory_to_area_code("277"), 277L)
  # The pipeline's own vocabulary stays silent: no warning for anyone who
  # follows the (now area-code) documented examples.
  testthat::expect_silent(
    whep:::.manure_territory_to_area_code(c("203", "79", NA))
  )
})

testthat::test_that("an unresolvable territory still aborts", {
  testthat::expect_error(
    whep:::.manure_territory_to_area_code(c("203", "NOTACODE")),
    "NOTACODE"
  )
})

testthat::test_that("the manure chain's examples use the pipeline vocabulary", {
  # #463: every @examples block in the manure chain identified a territory with
  # an ISO literal -- "ESP" in the allocation, transport and driver examples,
  # "ES" in the excretion and management ones -- while the pipeline itself
  # passes as.character(area_code). "ES" is not resolvable at all: pasting the
  # documented split_manure_management() fixture into build_n_inputs() aborted
  # with "Could not resolve territory to an area_code", and "ESP" resolved only
  # through the lossy iso3c bridge. The defect lives in the documentation, so
  # this scans the roxygen @examples blocks themselves; asserting on one
  # function's output would let the next ISO literal back in.
  #
  # R/ holds compiled objects rather than sources in an installed package, so
  # the scan skips wherever the five files are not readable and is load-bearing
  # under devtools::test() and in a source checkout.
  files <- c(
    "excretion.R",
    "manure_management.R",
    "manure_allocation.R",
    "manure_transport.R",
    "build_livestock_nutrient_flows.R"
  )
  roots <- c(testthat::test_path("..", "..", "R"), "../../00_pkg_src/whep/R")
  found <- lapply(roots, function(r) file.path(r, files))
  found <- Filter(function(p) all(file.exists(p)), found)
  testthat::skip_if(
    length(found) == 0L,
    "the manure chain's R sources are not available next to the tests"
  )
  paths <- found[[1]]

  # Every #' line below an @examples tag, up to the end of that roxygen block.
  example_lines <- function(path) {
    lines <- readLines(path, warn = FALSE)
    rox <- grepl("^#'", lines)
    starts <- which(rox & grepl("@examples", lines))
    unlist(lapply(starts, function(i) {
      j <- i + 1L
      while (j <= length(lines) && rox[[j]]) {
        j <- j + 1L
      }
      if (j > i + 1L) lines[seq(i + 1L, j - 1L)] else character()
    }))
  }
  lits <- unlist(lapply(paths, function(p) {
    ex <- example_lines(p)
    gsub('"', "", unlist(regmatches(ex, gregexpr('"[^"]*"', ex))))
  }))
  testthat::expect_gt(length(lits), 0L)

  iso_like <- unique(lits[grepl("^[A-Za-z]{2,3}$", lits)])
  testthat::expect_equal(
    iso_like,
    character(),
    info = paste0(
      "ISO-shaped literals in the manure chain's examples: ",
      paste(iso_like, collapse = ", ")
    )
  )
  # In these blocks the quoted all-digit literals ARE the territory values:
  # years and item codes are unquoted integers and cell ids carry a "_". Each
  # must resolve through the chain's terminal step, and resolve silently, since
  # a warning here would mean the examples still teach the bridge.
  codes <- unique(lits[grepl("^[0-9]+$", lits)])
  testthat::expect_gt(length(codes), 0L)
  testthat::expect_silent(whep:::.manure_territory_to_area_code(codes))
  testthat::expect_equal(
    whep:::.manure_territory_to_area_code(codes),
    as.integer(codes)
  )
})

# ---- C3b: the ledger states which territory category it consumes -------
#
# build_n_deposition() now emits one row per polycell per territory
# category, so .n_inputs_deposition() has to say which it takes. DA-14
# leaves the substantive question open -- whether the cropland ledger should
# be credited with only the terrestrial share of a cell's deposited mass --
# and these blocks assert that it is NOT answered here: `deposition_kgn_ha`
# is a whole-cell rate carried identically on every category row, so
# filtering to one category leaves every ledger value untouched.
#
# What the filter does buy is that the ledger cannot silently consume all
# three, which would charge each cell's agricultural land three times.

# The same one cell and one polity, with its 2,000 ha of territory
# decomposed 1,200 land / 500 inland water / 300 ice. Its 3,000 ha
# cell_area_ha and polity_frac = 1 are unchanged.
.nbi_decomposed_cell_polity <- function() {
  dplyr::mutate(
    .nbi_to_polity(nb_fixture_cell_polity()),
    polity_area_ha = 2000,
    land_area_ha = 1200,
    inland_water_ha = 500,
    ice_area_ha = 300
  )
}

# The control: the same territory, undecomposed. It splits by the same
# `polity_area_ha` key, so the ONLY difference from the fixture above is the
# presence of the category columns.
.nbi_undecomposed_cell_polity <- function() {
  dplyr::mutate(.nbi_to_polity(nb_fixture_cell_polity()), polity_area_ha = 2000)
}

.nbi_deposition_rows <- function(cell_polity) {
  data <- .nbi_full_data()
  data$cell_polity <- cell_polity
  whep::build_n_inputs(data = data) |>
    .nbi_deposition_only()
}

.nbi_deposition_only <- function(inputs) {
  inputs |>
    dplyr::filter(.data$fert_type == "deposition") |>
    dplyr::arrange(.data$item_cbs_code)
}

# The whole input table on the decomposed support, read by three tests.
.nbi_decomposed_inputs <- function() {
  memo_n_fixture("nbi_decomposed_inputs", function() {
    data <- .nbi_full_data()
    data$cell_polity <- .nbi_decomposed_cell_polity()
    whep::build_n_inputs(data = data)
  })
}

# A build_n_deposition() slice as .ni_deposition_in_scope() receives it: one
# cell, one polity, one whole-cell rate, its 1,000 t of mass split 600 land /
# 300 inland water / 100 ice, so the land scope is 0.6 of the territory scope.
.nbi_scope_rows <- function(categories, method = "land_water_ice") {
  tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = .nbi_pol,
    year = 2010L,
    area_category = categories,
    deposition_kgn_ha = 1000,
    deposition_n_t = c(600, 300, 100)[seq_along(categories)],
    method_deposition = "hani",
    method_area_split = method
  )
}

testthat::test_that("C3b: the default scope moves no ledger value", {
  decomposed <- .nbi_deposition_only(.nbi_decomposed_inputs())
  undecomposed <- .nbi_deposition_rows(.nbi_undecomposed_cell_polity())

  # Bit-identical, not merely close. DA-14 was decided on 2026-08-06 in
  # favour of the WHOLE territory: nitrogen deposited on a lake or a glacier
  # still drives indirect N2O and still reaches the eutrophication pathway,
  # so the impact terms have to account for it. The scope factor is therefore
  # exactly 1, and no published number moves on this commit -- asserted here
  # rather than argued in a commit message.
  testthat::expect_identical(decomposed, undecomposed)
  # And it is the pre-C3b number: 1000 kg N/ha over 1,000 ha of cropland and
  # 500 ha of grassland.
  testthat::expect_equal(sum(decomposed$n_input_t), 1500)
  testthat::expect_setequal(decomposed$item_cbs_code, c(2511L, 2807L, 3000L))
  # One row per (cell, polity, item), not three. Consuming all three
  # categories would charge the same hectares once per category: 4,500 t
  # rather than 1,500, every hectare of it plausible-looking.
  testthat::expect_identical(nrow(decomposed), 3L)
  testthat::expect_false(any(duplicated(decomposed$item_cbs_code)))
})

testthat::test_that("C3b: the land scope is selectable and takes the land share", {
  # The alternative DA-14 declined. The fixture's polity holds 2,000 ha of
  # territory of which 1,200 is land, so the terrestrial scope charges 60% of
  # what the territory scope does. The same construction on real 2014 HaNi
  # input measured 60.7385 Tg against 61.6285 Tg (AM-30), a 1.444% fall.
  data <- .nbi_full_data()
  data$cell_polity <- .nbi_decomposed_cell_polity()
  data$deposition_scope <- "land"
  land <- whep::build_n_inputs(data = data) |>
    dplyr::filter(.data$fert_type == "deposition")
  territory <- .nbi_deposition_only(.nbi_decomposed_inputs())

  testthat::expect_equal(sum(land$n_input_t), 900)
  testthat::expect_equal(sum(land$n_input_t) / sum(territory$n_input_t), 0.6)
  testthat::expect_identical(nrow(land), 3L)
})

testthat::test_that("C3b: the scope is recorded, and only on deposition rows", {
  data <- .nbi_full_data()
  data$cell_polity <- .nbi_decomposed_cell_polity()
  out <- .nbi_decomposed_inputs()
  land <- whep::build_n_inputs(
    data = c(data, list(deposition_scope = "land"))
  )

  # Without a recorded scope, a territory-scope table and a land-scope table
  # are indistinguishable after the fact -- which is exactly how two
  # incompatible conventions coexist unnoticed.
  dep <- out$fert_type == "deposition"
  testthat::expect_true(all(out$method_deposition_scope[dep] == "territory"))
  testthat::expect_true(all(is.na(out$method_deposition_scope[!dep])))
  testthat::expect_true(all(
    land$method_deposition_scope[land$fert_type == "deposition"] == "land"
  ))
  # It survives the polity aggregation, where a method column that is not a
  # grouping key would collapse rows of different scopes into one.
  polity <- whep::build_n_inputs(data = data, resolution = "polity")
  testthat::expect_true(rlang::has_name(polity, "method_deposition_scope"))
  testthat::expect_true(all(
    polity$method_deposition_scope[polity$fert_type == "deposition"] ==
      "territory"
  ))
})

testthat::test_that("the deposition field's provenance reaches the ledger", {
  # #1105. `method_deposition_scope` says which territory the term was
  # credited with; `method_deposition` says which PRODUCT it came from, and
  # that is the axis a corrected field moves along. Injecting one through
  # `data$nhx`/`data$noy` is exactly the documented route (#1097), so a run on
  # a corrected field and a run on plain HaNi must not be indistinguishable
  # once they reach the ledger.
  data <- .nbi_full_data()
  out <- .nbi_inputs()
  dep <- out$fert_type == "deposition"

  testthat::expect_true(rlang::has_name(out, "method_deposition"))
  testthat::expect_true(all(out$method_deposition[dep] == "supplied"))
  testthat::expect_true(all(is.na(out$method_deposition[!dep])))

  corrected <- data
  corrected$nhx <- dplyr::mutate(
    nb_fixture_nhx(),
    method_deposition = "hani_emep_corrected"
  )
  corrected$noy <- dplyr::mutate(
    nb_fixture_noy(),
    method_deposition = "hani_emep_corrected"
  )
  fixed <- whep::build_n_inputs(data = corrected)
  fixed_dep <- fixed$fert_type == "deposition"

  testthat::expect_true(
    all(fixed$method_deposition[fixed_dep] == "hani_emep_corrected")
  )
  # The label is a label: the same field under a different name moves no
  # tonne, so this column can be added to a published schema without moving
  # a published number.
  testthat::expect_equal(
    sum(fixed$n_input_t[fixed_dep]),
    sum(out$n_input_t[dep])
  )

  # And it survives the polity aggregation, where a method column that is not
  # a grouping key would collapse two products into one row.
  polity <- whep::build_n_inputs(data = corrected, resolution = "polity")
  testthat::expect_true(rlang::has_name(polity, "method_deposition"))
  testthat::expect_true(all(
    polity$method_deposition[polity$fert_type == "deposition"] ==
      "hani_emep_corrected"
  ))
})

testthat::test_that("C3b: a scope the support cannot serve aborts", {
  # No silent fallback, exactly as for `split =`. The interim crosswalk
  # carries no category columns, so its deposition table has one undecomposed
  # "territory" row per polycell. Serving that under a "land" label would
  # overstate the terrestrial term by the whole water and ice share.
  data <- .nbi_full_data()
  data$deposition_scope <- "land"

  testthat::expect_error(
    whep::build_n_inputs(data = data),
    "needs a decomposed territory"
  )
  testthat::expect_error(
    whep::build_n_inputs(data = data),
    "land_area_ha"
  )
  # And an unrecognised scope is refused rather than silently defaulting.
  data$deposition_scope <- "terrestrial"
  testthat::expect_error(
    whep::build_n_inputs(data = data),
    "deposition_scope.*must be"
  )
})

testthat::test_that("C3b: a scope filter matching nothing aborts", {
  # THE failure this guard exists for. Under .ni_empty() semantics a
  # deposition term that filters down to zero rows is indistinguishable from
  # one whose inputs were absent, so a mislabelled category would delete the
  # whole term from the ledger without a word.
  mislabelled <- .nbi_scope_rows(c("terrestrial", "inland_water", "ice"))

  testthat::expect_error(
    whep:::.ni_deposition_in_scope(mislabelled, "land"),
    "No deposition row falls inside scope"
  )
  testthat::expect_error(
    whep:::.ni_deposition_in_scope(mislabelled, "land"),
    "kept 0 of 3 rows"
  )
})

testthat::test_that("C3b: the scope filter keeps rows under both methods", {
  # The positive control for the block above: a filter that aborted on
  # everything would also pass an abort test, so both decompositions and both
  # scopes must be shown to survive it, with the right scope fraction.
  decomposed <- .nbi_scope_rows(c("land", "inland_water", "ice"))
  undecomposed <- .nbi_scope_rows("territory", method = "none")

  territory <- whep:::.ni_deposition_in_scope(decomposed, "territory")
  land <- whep:::.ni_deposition_in_scope(decomposed, "land")
  testthat::expect_identical(nrow(territory), 1L)
  testthat::expect_identical(territory$scope_frac, 1)
  testthat::expect_equal(land$scope_frac, 0.6)
  testthat::expect_identical(
    whep:::.ni_deposition_in_scope(undecomposed, "territory")$scope_frac,
    1
  )
  # An empty input stays empty rather than aborting: no deposition input at
  # all is a legitimate state, and it is not what the guard is looking for.
  testthat::expect_identical(
    nrow(whep:::.ni_deposition_in_scope(decomposed[0, ], "land")),
    0L
  )
})

testthat::test_that("C3b: a cell whose polities disagree on the rate aborts", {
  # AM-5 risk 1, guarded where the rate is CONSUMED as well as where it is
  # produced. Two rates in one cell mean rate x area recovers the cell's whole
  # mass once per polity, so the ledger would multiply deposition by the
  # number of polities sharing a border, behind entirely plausible rates.
  split_rate <- dplyr::mutate(
    .nbi_scope_rows(c("land", "inland_water", "ice")),
    deposition_kgn_ha = c(1000, 1000, 1200)
  )

  testthat::expect_error(
    whep:::.ni_deposition_in_scope(split_rate, "territory"),
    "one whole-cell rate per polycell"
  )
  # A cell that received nothing has 0/0 categories; that is not a defect and
  # must not become NaN in the ledger.
  empty_cell <- dplyr::mutate(
    .nbi_scope_rows(c("land", "inland_water", "ice")),
    deposition_kgn_ha = 0,
    deposition_n_t = 0
  )
  out <- whep:::.ni_deposition_in_scope(empty_cell, "land")
  testthat::expect_identical(out$scope_frac, 0)
  testthat::expect_false(anyNA(out$scope_frac))
})

# polity_validity threading (whep#727) ----------------------------------------

# Records the `polity_validity` each mocked builder was handed, then delegates
# to the real function so the assembly still runs end to end. The original
# closure is captured BEFORE the mock is installed, so calling it here does not
# re-enter the mock.
.nbi_validity_recorder <- function(seen, name, fn) {
  # Forced HERE, not at the first call: `fn` is passed as `whep::the_builder`,
  # and a promise forced after local_mocked_bindings() has run would resolve to
  # the mock itself and recurse until the C stack overflows.
  force(fn)
  force(name)
  function(...) {
    args <- list(...)
    seen[[name]] <- args$polity_validity
    do.call(fn, args)
  }
}

testthat::test_that("polity_validity reaches all four gridded builders", {
  seen <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    build_ag_land_support = .nbi_validity_recorder(
      seen,
      "ag_land_support",
      whep::build_ag_land_support
    ),
    build_n_deposition = .nbi_validity_recorder(
      seen,
      "deposition",
      whep::build_n_deposition
    ),
    build_human_n = .nbi_validity_recorder(
      seen,
      "human",
      whep::build_human_n
    ),
    spatialize_country_n_to_crops = .nbi_validity_recorder(
      seen,
      "spatialize",
      whep::spatialize_country_n_to_crops
    )
  )
  data <- .nbi_full_data()
  # Derived rather than injected, so build_ag_land_support() is really called.
  data$ag_land_support <- NULL
  data$grassland_ha <- .nbi_grassland_ha()
  out <- whep::build_n_inputs(data = data, polity_validity = "flag")

  testthat::expect_equal(seen$ag_land_support, "flag")
  testthat::expect_equal(seen$deposition, "flag")
  testthat::expect_equal(seen$human, "flag")
  testthat::expect_equal(seen$spatialize, "flag")
  testthat::expect_true(nrow(out) > 0L)
})

testthat::test_that("the polity_crop synthetic path forwards it too", {
  # The grid branch of the synthetic term is covered above; the polity_crop
  # branch is a second call site and gets its own check.
  seen <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    spatialize_country_n_to_crops = .nbi_validity_recorder(
      seen,
      "spatialize",
      whep::spatialize_country_n_to_crops
    )
  )
  data <- .nbi_full_data()
  data$cell_polity <- NULL
  data$urban_population <- NULL
  whep::build_n_inputs(
    resolution = "polity",
    data = data,
    polity_validity = "drop"
  )
  testthat::expect_equal(seen$spatialize, "drop")
})

testthat::test_that("polity_validity = flag adds the per-row flag column", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_n_inputs(data = .nbi_full_data(), polity_validity = "flag")
  pointblank::expect_col_exists(out, "reporting_polity_out_of_span")
  testthat::expect_type(out$reporting_polity_out_of_span, "logical")
  testthat::expect_false(anyNA(out$reporting_polity_out_of_span))
  kept <- .nbi_inputs()
  testthat::expect_false(
    "reporting_polity_out_of_span" %in% names(kept)
  )
})

testthat::test_that("the example fixture honours polity_validity", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_n_inputs(example = TRUE, polity_validity = "flag")
  pointblank::expect_col_exists(out, "reporting_polity_out_of_span")
})

testthat::test_that("polity_validity is validated", {
  testthat::expect_error(
    whep::build_n_inputs(
      polity_validity = "discard",
      data = .nbi_full_data()
    ),
    "polity_validity"
  )
})

testthat::test_that("the manure_type bridge maps its whole vocabulary", {
  # The mapping is load-bearing: fert_type is what the loss cascade and the
  # published balance group on. Pinned because whep#850 rewrote it off the
  # deprecated dplyr::case_match().
  vocabulary <- c("Excreta", "Solid", "Liquid")

  testthat::expect_equal(
    whep:::.ni_manure_fert_type(vocabulary),
    c("excreta", "manure_solid", "manure_liquid")
  )
  testthat::expect_equal(
    whep:::.ni_manure_fert_type(character()),
    character()
  )
  # Nothing outside the vocabulary gets a silent NA: it aborts, naming the
  # offending value.
  testthat::expect_error(
    whep:::.ni_manure_fert_type(c("Solid", "bogus")),
    "bogus"
  )
  testthat::expect_error(
    whep:::.ni_manure_fert_type(NA_character_),
    "Unexpected"
  )
})

# ---- Every requested stream must have arrived (whep#1034) --------------

# The seven streams, assembled exactly as build_n_inputs() assembles them but
# without the guard, so a test can hand the same frame to both the mass check
# the package already ships and the new one.
.nbi_assemble_streams <- function(data) {
  data$resolution <- whep:::.ni_manure_resolution(data, "grid")
  dplyr::bind_rows(
    whep:::.n_inputs_bnf(data),
    whep:::.n_inputs_recycling(data),
    whep:::.n_inputs_manure(data),
    whep:::.n_inputs_deposition(data),
    whep:::.n_inputs_human(data),
    whep:::.n_inputs_som(data),
    whep:::.n_inputs_synthetic(data)
  )
}

testthat::test_that("the allocation mass check cannot see a lost stream", {
  # .ni_check_unallocated() -- the only reconciliation in this assembly --
  # compares the assembled rows against themselves, so it is satisfied
  # exactly by an assembly the synthetic term never reached. That is the
  # state the guard has to catch instead.
  data <- .nbi_full_data()
  data[["fertilizer"]][["Area Code"]] <- 5000L
  assembled <- .nbi_assemble_streams(data)

  testthat::expect_false("synthetic" %in% assembled$fert_type)
  expect_supplied_guard(
    identity = is.data.frame(whep:::.ni_allocate_unattributed(assembled, data)),
    guard = whep:::.ni_check_streams(assembled, data)
  )
})

testthat::test_that("a supplied fertiliser table that lands nowhere is refused", {
  data <- .nbi_full_data()
  data[["fertilizer"]][["Area Code"]] <- 5000L

  testthat::expect_error(
    whep::build_n_inputs(data = data),
    class = "whep_absent_input"
  )
})

testthat::test_that("deposition fields off the support's span are refused", {
  data <- .nbi_full_data()
  data$nhx <- dplyr::mutate(data$nhx, year = 1999L)
  data$noy <- dplyr::mutate(data$noy, year = 1999L)

  testthat::expect_error(
    whep::build_n_inputs(data = data),
    "deposition"
  )
})

testthat::test_that("a relabelled carbon balance warns rather than aborting", {
  # som_mineralization is the one stream defined by a sign filter
  # (son_change_kgn_ha > 0), so an empty stream there can be an observation
  # as well as a symptom. Every other stream aborts.
  data <- .nbi_full_data()
  data$carbon_balance <- dplyr::mutate(data$carbon_balance, land_use = "Arable")

  testthat::expect_warning(
    out <- whep::build_n_inputs(data = data),
    class = "whep_absent_input"
  )
  testthat::expect_false("som_mineralization" %in% out$fert_type)
})

testthat::test_that("a stream whose inputs were never supplied stays legal", {
  # Leaving bnf_input out is how a caller says it does not want that term.
  data <- .nbi_full_data()
  data$bnf_input <- NULL

  out <- whep::build_n_inputs(data = data)

  testthat::expect_false("bnf" %in% out$fert_type)
  testthat::expect_true("synthetic" %in% out$fert_type)
})

testthat::test_that("the requested set follows the inputs that were supplied", {
  data <- .nbi_full_data()

  testthat::expect_setequal(
    whep:::.ni_requested_streams(data),
    names(whep:::.ni_stream_inputs())
  )
  testthat::expect_setequal(
    whep:::.ni_requested_streams(list()),
    character()
  )
  # build_nitrogen_balance() hands the NPP result in as `.npp_cache`, and
  # that asks for the recycling term just as `npp_n_input` does.
  testthat::expect_equal(
    whep:::.ni_requested_streams(list(.npp_cache = data$npp_n_input)),
    "recycling"
  )
})

testthat::test_that("every stream key maps to a fert_type this file emits", {
  testthat::expect_setequal(
    names(whep:::.ni_stream_inputs()),
    names(whep:::.ni_stream_fert_types())
  )
  testthat::expect_setequal(
    unlist(whep:::.ni_stream_fert_types(), use.names = FALSE),
    .nbi_inputs()$fert_type |> unique()
  )
})

testthat::test_that("gridded_pasture is never read as gridded (#1214)", {
  # R's `$` partially matches list names: without a `gridded` entry,
  # `data$gridded` returned `gridded_pasture` (an entry this same list
  # documents) and handed it to the manure allocation as its land layer.
  seen <- "not called"
  testthat::local_mocked_bindings(
    build_livestock_nutrient_flows = function(intake, ..., gridded = NULL) {
      seen <<- gridded
      list(applied = NULL)
    },
    .manure_to_n_inputs = function(applied, ...) NULL
  )
  whep:::.n_inputs_manure(list(
    livestock_intake = nb_fixture_livestock_intake(),
    gridded_pasture = nb_fixture_gridded()$grass
  ))
  testthat::expect_null(seen)
})

testthat::test_that("the human-N population basis is recorded, only on its rows", {
  # The human term's population basis is a choice (build_human_n()'s
  # population_basis), and its two stamps have to travel with the rows, or a
  # per-urban-inhabitant ledger and a per-total-inhabitant one are
  # indistinguishable after the fact.
  data <- .nbi_full_data()
  out <- .nbi_inputs()
  urban <- out$fert_type == "human"
  testthat::expect_true(any(urban))
  testthat::expect_true(all(
    out$method_human_population[urban] == "urban_population"
  ))
  testthat::expect_true(all(
    out$method_human_kgn_cap[urban] == "kg_n_per_urban_inhabitant"
  ))
  testthat::expect_true(all(is.na(out$method_human_population[!urban])))

  data$urban_population <- NULL
  data$total_population <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = .nbi_pol,
    year = 2010L,
    population = 30898536
  )
  data$human_n_population_basis <- "total"
  total <- whep::build_n_inputs(data = data)
  urban_total <- total$fert_type == "human"
  testthat::expect_true(all(
    total$method_human_population[urban_total] == "total_population"
  ))
  testthat::expect_true(all(
    total$method_human_kgn_cap[urban_total] == "kg_n_per_total_inhabitant"
  ))
  # Same people, a smaller per-capita rate: the stamp is not decorative.
  testthat::expect_lt(
    sum(total$n_input_t[urban_total]),
    sum(out$n_input_t[urban])
  )
  # The total population is the default basis.
  data$human_n_population_basis <- NULL
  testthat::expect_identical(whep::build_n_inputs(data = data), total)
  # It survives the polity aggregation as a grouping key.
  polity <- whep::build_n_inputs(data = data, resolution = "polity")
  testthat::expect_true(all(
    polity$method_human_population[polity$fert_type == "human"] ==
      "total_population"
  ))
})

testthat::test_that("an unknown human-N population basis is refused", {
  data <- .nbi_full_data()
  data$human_n_population_basis <- "rural"
  testthat::expect_error(
    whep::build_n_inputs(data = data),
    "human_n_population_basis"
  )
})

testthat::test_that("a basis whose population was not supplied is refused", {
  data <- .nbi_full_data()
  data$human_n_population_basis <- "total"
  testthat::expect_error(
    whep::build_n_inputs(data = data),
    class = "whep_human_n_population_basis_mismatch"
  )
})

testthat::test_that("stranded human-N rows keep their basis stamps when pooled", {
  stranded <- tibble::tibble(
    polity_code = .nbi_pol,
    year = 2010L,
    fert_type = "human",
    method_recycling_n = NA_character_,
    method_synthetic = NA_character_,
    method_deposition_scope = NA_character_,
    method_human_population = "total_population",
    method_human_kgn_cap = "kg_n_per_total_inhabitant",
    n_input_t = c(1, 2),
    .source_row = 1:2
  )
  pooled <- whep:::.ni_pool_stranded(stranded)
  testthat::expect_equal(nrow(pooled), 1L)
  testthat::expect_equal(pooled$method_human_population, "total_population")
  testthat::expect_equal(
    pooled$method_human_kgn_cap,
    "kg_n_per_total_inhabitant"
  )
})

testthat::test_that("reallocated fallback excreta keeps its species stamp", {
  # Collected manure labelled excreta for want of a type split, landed with
  # no crop item in cells without cropland: after reallocation it must still
  # read as applied manure, not as grazing excreta of unknown species.
  stranded <- .nbi_stranded_inputs() |>
    dplyr::mutate(
      fert_type = "excreta",
      method_manure = "livestock_intake",
      excreta_cpp_share = NA_real_,
      method_excreta_species = "fallback_label_no_species"
    )
  out <- whep:::.ni_allocate_unattributed(
    stranded,
    list(ag_land_support = .nbi_ag_land_support()),
    method_unsupported = "reallocate"
  )
  testthat::expect_equal(sum(out$n_input_t), 14)
  testthat::expect_true(all(
    out$method_excreta_species == "fallback_label_no_species"
  ))
  testthat::expect_true(all(is.na(out$excreta_cpp_share)))
})

testthat::test_that("a total population under the urban basis is refused by name", {
  # Every population slot is read by exact name, so no slot can partially
  # match another `data` entry and hand a string on as the population; the
  # mismatch is named instead.
  data <- .nbi_full_data()
  data$urban_population <- NULL
  data$total_population <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = .nbi_pol,
    year = 2010L,
    population = 30898536
  )
  data$human_n_population_basis <- "urban"
  testthat::expect_error(
    whep::build_n_inputs(data = data),
    class = "whep_human_n_population_basis_mismatch"
  )
})

# Manure source option (whep#1197) --------------------------------------------

# The golden outputs were written by the code BEFORE the manure-source option
# existed (whep main at 5421973b), from these same fixtures. The default source
# must reproduce them exactly; the only change is the added method_manure
# column, which names the engine on the manure rows.
#
# Regenerated once when the human-N rename (whep#1301) was merged in: the
# former "urban" rows are labelled "human" and gain the method_human_population
# and method_human_kgn_cap stamps. The fixtures pin the urban basis, so every
# value, and every non-human row, is bit-identical to the 5421973b output.
#
# whep#601 moved the manure-management EF3 onto the 2019 Refinement, which
# moves the N lost in storage and so the manure rows. The goldens predate it,
# so they are compared under `ef3_source = "as_shipped"`, which reproduces
# them bit for bit; `.nbi_with_shipped_ef3()` is the only difference.
.nbi_with_shipped_ef3 <- function(data) {
  data$methods <- list(losses = list(ef3_source = "as_shipped"))
  data
}

testthat::test_that("the default manure source reproduces the pre-option output", {
  golden <- readRDS(testthat::test_path(
    "fixtures",
    "n_inputs_default_golden.rds"
  ))
  manure <- c("excreta", "manure_solid", "manure_liquid")
  # The golden recycled the gross residue N; the recycling default is now the
  # soil-returned residue, so the gross basis is asked for to keep this
  # test's subject the manure source.
  data <- .nbi_with_shipped_ef3(.nbi_legacy_full_data())
  data$recycling_residue_basis <- "total_residue"
  # The excreta species mix is added beside the golden columns; every column
  # the golden pins must stay identical.
  added <- c(
    "method_manure",
    "method_manure_disposal",
    "excreta_cpp_share",
    "method_excreta_species",
    "method_crop_components"
  )
  for (resolution in c("grid", "polity")) {
    out <- suppressMessages(
      whep::build_n_inputs(data = data, resolution = resolution)
    )
    testthat::expect_identical(
      dplyr::select(out, -dplyr::all_of(added)),
      golden[[paste0("inputs_", resolution)]]
    )
    testthat::expect_true(all(
      out$method_manure[out$fert_type %in% manure] == "livestock_intake"
    ))
    testthat::expect_true(all(
      is.na(out$method_manure[!out$fert_type %in% manure])
    ))
    testthat::expect_true(all(
      out$method_manure_disposal[out$fert_type %in% manure] == "polity_room"
    ))
    testthat::expect_true(all(
      is.na(out$method_manure_disposal[!out$fert_type %in% manure])
    ))
  }
})

testthat::test_that("naming the default manure source changes nothing", {
  testthat::expect_identical(
    suppressMessages(
      whep::build_n_inputs(
        data = .nbi_full_data(),
        manure_method = "livestock_intake"
      )
    ),
    suppressMessages(.nbi_inputs())
  )
})

# Native polity_code execution and parity (Policy 11 / #1674) -----------------

.nbi_polity_full_data <- function() {
  base <- .nbi_full_data()
  base$fertilizer <- tibble::tibble(
    year = 2010L,
    polity_code = .nbi_pol,
    synthetic_n_t = 100
  )
  base
}

testthat::test_that("empty N-input schema defaults natively to polity_code", {
  empty <- whep:::.ni_empty()
  testthat::expect_true("polity_code" %in% names(empty))
  testthat::expect_false("area_code" %in% names(empty))
  testthat::expect_type(empty$polity_code, "character")
})

testthat::test_that("build_n_inputs runs all 7 streams natively on polity_code with exact parity", {
  pol_data <- .nbi_polity_full_data()
  pol_data$synthetic_method <- "area_share"
  area_data <- .nbi_legacy_full_data()
  area_data$synthetic_method <- "area_share"

  for (res in c("grid", "polity")) {
    pol_out <- suppressMessages(
      whep::build_n_inputs(resolution = res, data = pol_data)
    )
    area_out <- suppressMessages(
      whep::build_n_inputs(resolution = res, data = area_data)
    )
    testthat::expect_true("polity_code" %in% names(pol_out))
    testthat::expect_false("area_code" %in% names(pol_out))
    testthat::expect_true(all(pol_out$polity_code == "AUS-1901-2025"))
    testthat::expect_setequal(pol_out$fert_type, area_out$fert_type)
    pol_by_type <- pol_out |>
      dplyr::summarise(
        n_input_t = sum(.data$n_input_t),
        .by = c("polity_code", "item_cbs_code", "year", "fert_type")
      ) |>
      dplyr::arrange(.data$item_cbs_code, .data$fert_type)
    area_by_type <- area_out |>
      dplyr::summarise(
        n_input_t = sum(.data$n_input_t),
        .by = c("area_code", "item_cbs_code", "year", "fert_type")
      ) |>
      dplyr::arrange(.data$item_cbs_code, .data$fert_type)
    testthat::expect_equal(
      pol_by_type$n_input_t,
      area_by_type$n_input_t,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      sum(pol_out$n_input_t),
      sum(area_out$n_input_t),
      tolerance = 1e-10
    )
  }

  # Grid-to-polity mass conservation on pure polity_code path.
  pol_grid <- suppressMessages(
    whep::build_n_inputs(resolution = "grid", data = pol_data)
  )
  pol_agg <- suppressMessages(
    whep::build_n_inputs(resolution = "polity", data = pol_data)
  )
  testthat::expect_equal(
    sum(pol_grid$n_input_t),
    sum(pol_agg$n_input_t),
    tolerance = 1e-10
  )
})

testthat::test_that("polity_code deposition honours territory and land scopes", {
  pol_data <- .nbi_polity_full_data()
  pol_data$cell_polity <- dplyr::mutate(
    pol_data$cell_polity,
    polity_area_ha = 2000,
    land_area_ha = 1200,
    inland_water_ha = 500,
    ice_area_ha = 300
  )
  terr <- suppressMessages(whep::build_n_inputs(data = pol_data)) |>
    dplyr::filter(.data$fert_type == "deposition")
  pol_data$deposition_scope <- "land"
  land <- suppressMessages(whep::build_n_inputs(data = pol_data)) |>
    dplyr::filter(.data$fert_type == "deposition")

  testthat::expect_false("area_code" %in% names(land))
  testthat::expect_equal(sum(terr$n_input_t), 1500, tolerance = 1e-10)
  testthat::expect_equal(sum(land$n_input_t), 900, tolerance = 1e-10)
  testthat::expect_true(all(land$method_deposition_scope == "land"))

  # Refuses land scope when cell_polity lacks decomposition columns.
  undecomp <- .nbi_polity_full_data()
  undecomp$deposition_scope <- "land"
  testthat::expect_error(
    whep::build_n_inputs(data = undecomp),
    "needs a decomposed territory"
  )
})

testthat::test_that("polity_code synthetic N defaults to Coello, excludes grass, and handles Boundary-1 FAOSTAT", {
  prod_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
    2010L, "AUS-1901-2025", 2511L,          "ha",  100,
    2010L, "AUS-1901-2025", 2514L,          "ha",  100,
    2010L, "AUS-1901-2025", 3000L,          "ha",  500
  )
  fert_pol <- tibble::tibble(
    year = 2010L,
    polity_code = "AUS-1901-2025",
    synthetic_n_t = 1000
  )
  rates_pol <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~kg_n_ha,
    2010L, "AUS-1901-2025", 2511L,          150,
    2010L, "AUS-1901-2025", 2514L,           50
  )

  # Default method is "coello" on polity_code (no silent degradation to
  # area_share), and grassland 3000L is excluded from cropland synthetic N.
  res_pol <- whep::build_n_inputs(
    resolution = "polity",
    data = list(
      primary_prod = prod_pol,
      fertilizer = fert_pol,
      coello_rates = rates_pol
    )
  ) |>
    dplyr::filter(.data$fert_type == "synthetic")
  testthat::expect_false("area_code" %in% names(res_pol))
  testthat::expect_false(3000L %in% res_pol$item_cbs_code)
  testthat::expect_equal(sum(res_pol$n_input_t), 1000, tolerance = 1e-10)
  testthat::expect_equal(res_pol$n_input_t[res_pol$item_cbs_code == 2511L], 750)
  testthat::expect_equal(res_pol$n_input_t[res_pol$item_cbs_code == 2514L], 250)
  testthat::expect_true(all(res_pol$method_synthetic == "coello"))

  # Boundary-1 area_code coello_rates (e.g. whep::coello_synthetic_n) gives
  # bit-identical output on polity_code primary_prod.
  res_b1_rates <- whep::build_n_inputs(
    resolution = "polity",
    data = list(
      primary_prod = prod_pol,
      fertilizer = fert_pol,
      coello_rates = tibble::tribble(
        ~year, ~area_code, ~item_cbs_code, ~kg_n_ha,
        2010L, 10L,        2511L,          150,
        2010L, 10L,        2514L,          50
      )
    )
  ) |>
    dplyr::filter(.data$fert_type == "synthetic")
  testthat::expect_identical(res_b1_rates, res_pol)

  # All-zero rates fall back cleanly to conserving area shares with stamp.
  res_zero <- whep::build_n_inputs(
    resolution = "polity",
    data = list(
      primary_prod = prod_pol,
      fertilizer = fert_pol,
      coello_rates = dplyr::mutate(rates_pol, kg_n_ha = 0)
    )
  ) |>
    dplyr::filter(.data$fert_type == "synthetic")
  testthat::expect_equal(sum(res_zero$n_input_t), 1000, tolerance = 1e-10)
  testthat::expect_equal(res_zero$n_input_t, c(500, 500))
  testthat::expect_true(all(res_zero$method_synthetic == "area_share"))

  # Boundary-1 raw FAOSTAT fertilizer with unfolded Sudan/South Sudan + World
  # rollup (5000L dropped, 276L -> SDN-2011-2025, 277L -> SSD-2011-2025).
  res_sudan <- whep::build_n_inputs(
    resolution = "polity",
    synthetic_method = "area_share",
    data = list(
      primary_prod = tibble::tribble(
        ~year, ~polity_code,    ~item_cbs_code, ~unit, ~value,
        2015L, "SDN-2011-2025", 2511L,          "ha",  100,
        2015L, "SDN-2011-2025", 2514L,          "ha",  100,
        2015L, "SSD-2011-2025", 2511L,          "ha",  100
      ),
      fertilizer = tibble::tribble(
        ~Element,           ~Item,                         ~Year, ~`Area Code`, ~Value,
        "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 276L,         700,
        "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 277L,         300,
        "Agricultural Use", "Nutrient nitrogen N (total)", 2015L, 5000L,        1e6
      )
    )
  ) |>
    dplyr::filter(.data$fert_type == "synthetic")
  testthat::expect_false("area_code" %in% names(res_sudan))
  testthat::expect_setequal(
    res_sudan$polity_code,
    c("SDN-2011-2025", "SSD-2011-2025")
  )
  testthat::expect_equal(sum(res_sudan$n_input_t), 1000, tolerance = 1e-10)
  testthat::expect_equal(
    sum(res_sudan$n_input_t[res_sudan$polity_code == "SDN-2011-2025"]),
    700
  )
  testthat::expect_equal(
    sum(res_sudan$n_input_t[res_sudan$polity_code == "SSD-2011-2025"]),
    300
  )
})

testthat::test_that("polity_code standalone manure and stranded reallocation conserve mass", {
  pol <- "AUS-1901-2025"
  intake <- dplyr::mutate(nb_fixture_livestock_intake(), territory = pol)
  gridded <- nb_fixture_gridded()
  gridded$crops$territory <- pol
  gridded$grass$territory <- pol
  out <- whep::build_n_inputs(
    data = list(livestock_intake = intake, gridded = gridded)
  )
  testthat::expect_true("polity_code" %in% names(out))
  testthat::expect_false("area_code" %in% names(out))
  testthat::expect_true(all(out$polity_code == pol))

  # Stranded reallocation on pure polity_code inputs without area_code.
  support_pol <- .nbi_ag_land_support()
  stranded_pol <- dplyr::bind_rows(
    whep:::.ni_empty(),
    tibble::tribble(
      ~lon, ~lat, ~polity_code, ~year, ~fert_type, ~n_input_t,
      0.25, 50.25, pol,         2010L, "human",    10,
      0.75, 50.25, pol,         2010L, "human",    4
    ) |>
      dplyr::mutate(
        item_cbs_code = NA_integer_,
        method_recycling_n = NA_character_,
        method_synthetic = NA_character_
      )
  )
  rescued <- suppressMessages(whep:::.ni_allocate_unattributed(
    stranded_pol,
    list(ag_land_support = support_pol),
    method_unsupported = "reallocate"
  ))
  testthat::expect_false("area_code" %in% names(rescued))
  testthat::expect_equal(sum(rescued$n_input_t), 14, tolerance = 1e-12)
  testthat::expect_equal(
    sum(rescued$n_input_t[rescued$item_cbs_code == 2511L]),
    14 * 0.7,
    tolerance = 1e-12
  )
})

testthat::test_that("build_n_inputs accepts data.table inputs when livestock_intake is NULL", {
  # Regression test for WHEP_NBD_SKIP_HEAVY=1: get_primary_production(years=)
  # returns a data.table via .filter_years(), which previously reached
  # .crop_component_targets() -> ensure_columns() and aborted with
  # "`data` must be a tibble." when livestock_intake and carbon_balance were
  # skipped (NULL).
  pol_data <- .nbi_polity_full_data()
  pol_data$livestock_intake <- NULL
  pol_data$carbon_balance <- NULL
  pol_data$primary_prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~item_cbs_code, ~unit, ~value,
    2010L, "AUS-1901-2025", 15L,             2511L,          "ha",  700,
    2010L, "AUS-1901-2025", 27L,             2807L,          "ha",  300
  )

  ref <- suppressMessages(
    whep::build_n_inputs(years = 2010L, resolution = "grid", data = pol_data)
  )

  dt_data <- pol_data
  dt_data$primary_prod <- data.table::as.data.table(pol_data$primary_prod)
  dt_data$ag_land_support <- data.table::as.data.table(pol_data$ag_land_support)
  dt_data$fertilizer <- data.table::as.data.table(pol_data$fertilizer)
  dt_data$bnf_input <- data.table::as.data.table(pol_data$bnf_input)
  dt_data$npp_n_input <- data.table::as.data.table(pol_data$npp_n_input)

  got <- suppressMessages(
    whep::build_n_inputs(years = 2010L, resolution = "grid", data = dt_data)
  )

  testthat::expect_s3_class(got, "tbl_df")
  testthat::expect_null(attr(got, ".internal.selfref"))
  testthat::expect_false(any(
    got$fert_type %in% c("excreta", "manure_solid", "manure_liquid")
  ))
  testthat::expect_true("synthetic" %in% got$fert_type)
  testthat::expect_equal(got, ref, tolerance = 1e-12)

  # Also verify .ni_land_support strips .internal.selfref and handles empty,
  # mixed-case, and duplicate rows identically.
  dup_support <- dplyr::bind_rows(
    pol_data$ag_land_support,
    dplyr::mutate(pol_data$ag_land_support[1L, ], land_use = "CROPLAND"),
    dplyr::mutate(pol_data$ag_land_support[1L, ], area_ha = 0)
  )
  ls_out <- whep:::.ni_land_support(list(ag_land_support = dup_support))
  testthat::expect_s3_class(ls_out, "tbl_df")
  testthat::expect_null(attr(ls_out, ".internal.selfref"))
  testthat::expect_equal(
    ls_out$area_ha[ls_out$item_cbs_code == 2511L],
    1400,
    tolerance = 1e-12
  )

  empty_ls <- whep:::.ni_land_support(list(
    ag_land_support = pol_data$ag_land_support[0L, ]
  ))
  testthat::expect_s3_class(empty_ls, "tbl_df")
  testthat::expect_equal(nrow(empty_ls), 0L)
})

testthat::test_that(".n_inputs_som aggregates crop groups before spreading (whep#1832)", {
  # 4 positive cropland groups + 1 negative sequestration group + 1 grassland
  # row across 2 cells and 3 cropland items. Summing positive cropland release
  # per (lon, lat, polity_code, year) before allocation keeps cell-crop totals
  # identical while dropping SOM row count from O(n_groups * n_crops) to
  # O(n_crops).
  cb <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~land_use,                  ~year, ~area_ha, ~son_change_kgn_ha,
    0.25, 50.25, .nbi_pol,     "cropland_rainfed_cereals", 2010L, 40,       12,
    0.25, 50.25, .nbi_pol,     "cropland_irrigated_wheat", 2010L, 25,       8,
    0.25, 50.25, .nbi_pol,     "cropland_rainfed_pulses",  2010L, 15,       20,
    0.25, 50.25, .nbi_pol,     "cropland_rainfed_roots",   2010L, 30,       -6,
    0.25, 50.25, .nbi_pol,     "grassland",                2010L, 50,       9,
    0.75, 50.25, .nbi_pol,     "cropland_rainfed_cereals", 2010L, 60,       5,
    0.75, 50.25, .nbi_pol,     "cropland_rainfed_oilcrop", 2010L, 20,       15
  )
  support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25, 50.25, .nbi_pol,     2511L,          2010L, "cropland",  500,
    0.25, 50.25, .nbi_pol,     2807L,          2010L, "cropland",  300,
    0.25, 50.25, .nbi_pol,     2514L,          2010L, "cropland",  200,
    0.25, 50.25, .nbi_pol,     3000L,          2010L, "grassland", 400,
    0.75, 50.25, .nbi_pol,     2511L,          2010L, "cropland",  750,
    0.75, 50.25, .nbi_pol,     2807L,          2010L, "cropland",  250
  )

  raw_som <- whep:::.n_inputs_som(list(carbon_balance = cb))
  # One row per (lon, lat, polity_code, year) instead of one per crop group.
  testthat::expect_identical(nrow(raw_som), 2L)

  alloc <- suppressMessages(whep:::.ni_allocate_unattributed(
    raw_som,
    list(ag_land_support = support)
  ))
  # O(n_crops): 3 crops in cell 1 + 2 crops in cell 2 = 5 rows (not 3*3 + 2*2).
  testthat::expect_identical(nrow(alloc), 5L)

  # Exact cell totals (negative crop group -6 and grassland +9 excluded).
  cell1_t <- (40 * 12 + 25 * 8 + 15 * 20) / 1000
  cell2_t <- (60 * 5 + 20 * 15) / 1000
  expected <- tibble::tribble(
    ~lon, ~lat,  ~item_cbs_code, ~expected_t,
    0.25, 50.25, 2511L,          cell1_t * 0.5,
    0.25, 50.25, 2807L,          cell1_t * 0.3,
    0.25, 50.25, 2514L,          cell1_t * 0.2,
    0.75, 50.25, 2511L,          cell2_t * 0.75,
    0.75, 50.25, 2807L,          cell2_t * 0.25
  )
  cmp <- dplyr::inner_join(
    alloc,
    expected,
    by = c("lon", "lat", "item_cbs_code")
  )
  testthat::expect_identical(nrow(cmp), 5L)
  testthat::expect_equal(cmp$n_input_t, cmp$expected_t, tolerance = 1e-12)
})

testthat::test_that("build_n_inputs strips .cb_extracts and scopes primary_prod years (whep#1832)", {
  prod <- dplyr::bind_rows(
    dplyr::mutate(.nbi_primary_prod(), year = 1950L),
    .nbi_primary_prod(),
    dplyr::mutate(.nbi_primary_prod(), year = 2020L)
  )
  attr(prod, ".cb_extracts") <- list(heavy = seq_len(100L))

  stripped <- whep:::.ni_as_tibble(prod)
  testthat::expect_null(attr(stripped, ".cb_extracts"))

  scoped <- whep:::.ni_scope_primary_prod(prod, years = 2010L)
  testthat::expect_null(attr(scoped, ".cb_extracts"))
  testthat::expect_identical(sort(unique(scoped$year)), 2010L)

  seen <- NULL
  testthat::local_mocked_bindings(
    .ni_synthetic_shares_polity = function(primary_prod, ...) {
      seen <<- primary_prod
      tibble::tribble(
        ~year, ~polity_code, ~item_cbs_code, ~area_share, ~method_synthetic,
        2010L, .nbi_pol,     2511L,          0.7,         "area_share",
        2010L, .nbi_pol,     2807L,          0.3,         "area_share"
      )
    },
    .package = "whep"
  )
  d <- .nbi_full_data()
  d$primary_prod <- prod
  out <- suppressMessages(whep::build_n_inputs(years = 2010L, data = d))
  testthat::expect_true("synthetic" %in% out$fert_type)
  testthat::expect_null(attr(seen, ".cb_extracts"))
  testthat::expect_identical(sort(unique(seen$year)), 2010L)
})

testthat::test_that(".nbsp_summarise_excreta_dt covers non-excreta, single, and multi-method branches", {
  # 1. Pure non-excreta fast path (all NA method and share)
  non_exc <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~crop, ~land_use,  ~manure_type,
    ~applied_n, ~disposal_method,
    2010L, .nbi_pol,   "0.25_50.25",   "15",  "Cropland", "Solid",
    12,         "polity_room",
    2010L, .nbi_pol,   "0.25_50.25",   "15",  "Cropland", "Solid",
    8,          "polity_room",
    2010L, .nbi_pol,   "0.75_50.25",   "27",  "Cropland", "Liquid",
    5,          "polity_room"
  )
  out_ne <- whep:::.manure_to_n_inputs(non_exc)
  testthat::expect_identical(nrow(out_ne), 2L)
  testthat::expect_equal(out_ne$n_input_t, c(20, 5))
  testthat::expect_true(all(is.na(out_ne$excreta_cpp_share)))
  testthat::expect_true(all(is.na(out_ne$method_excreta_species)))

  # 2. Multi-method excreta collapse (sorted "|" delimiter + unknown share precedence + no_excreta_n)
  mix_rows <- tibble::tribble(
    ~polity_code, ~item_cbs_code, ~year, ~fert_type, ~n_input_t,
    ~excreta_cpp_share, ~method_excreta_species,
    .nbi_pol,     3000L,          2010L, "excreta",  10,
    0.8,                "faostat_species_group",
    .nbi_pol,     3000L,          2010L, "excreta",  30,
    0.4,                "engine_livestock_category",
    .nbi_pol,     3001L,          2010L, "excreta",  10,
    0.6,                "engine_livestock_category",
    .nbi_pol,     3001L,          2010L, "excreta",  5,
    NA_real_,           "faostat_species_group",
    .nbi_pol,     3002L,          2010L, "excreta",  0,
    NA_real_,           "engine_livestock_category"
  )
  res_mix <- whep:::.nbsp_summarise_excreta_dt(
    key_list = as.list(mix_rows[c(
      "polity_code",
      "item_cbs_code",
      "year",
      "fert_type"
    )]),
    by_cols = c("polity_code", "item_cbs_code", "year", "fert_type"),
    n_vec = mix_rows$n_input_t,
    share_vec = mix_rows$excreta_cpp_share,
    method_vec = mix_rows$method_excreta_species
  )
  testthat::expect_equal(res_mix$n_input_t, c(40, 15, 0))
  testthat::expect_equal(
    res_mix$excreta_cpp_share[[1L]],
    0.5,
    tolerance = 1e-12
  )
  testthat::expect_true(is.na(res_mix$excreta_cpp_share[[2L]]))
  testthat::expect_true(is.na(res_mix$excreta_cpp_share[[3L]]))
  testthat::expect_identical(
    res_mix$method_excreta_species,
    c(
      "engine_livestock_category|faostat_species_group",
      "faostat_species_group",
      "no_excreta_n"
    )
  )

  # 3. Zero-row input preserves schema (with and without method emission)
  empty_keys <- list(
    polity_code = character(),
    year = integer()
  )
  e_with <- whep:::.nbsp_summarise_excreta_dt(
    empty_keys,
    c("polity_code", "year"),
    double(),
    double(),
    character()
  )
  e_without <- whep:::.nbsp_summarise_excreta_dt(
    empty_keys,
    c("polity_code", "year"),
    double(),
    double(),
    NULL
  )
  testthat::expect_identical(nrow(e_with), 0L)
  testthat::expect_true("method_excreta_species" %in% names(e_with))
  testthat::expect_false("method_excreta_species" %in% names(e_without))
})

testthat::test_that(".ni_spread_over_support and .ni_manure_coords handle edge cases", {
  # Deduplicated sub_territory coordinates match unique parsing
  sub_t <- c("0.25_50.25", "0.75_50.25", "0.25_50.25", "0.75_50.25")
  coords <- whep:::.ni_manure_coords(sub_t)
  testthat::expect_equal(coords$lon, c(0.25, 0.75, 0.25, 0.75))
  testthat::expect_equal(coords$lat, c(50.25, 50.25, 50.25, 50.25))

  # Spread over support conserves mass across multiple streams and handles empty join
  sourced <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~year, ~fert_type, ~n_input_t, ~.source_row,
    0.25, 50.25, .nbi_pol,     2010L, "human",    100,        1L,
    0.25, 50.25, .nbi_pol,     2010L, "som",      40,         2L,
    9.25, 50.25, .nbi_pol,     2010L, "human",    25,         3L
  )
  cropland <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,  ~area_ha,
    0.25, 50.25, .nbi_pol,     2511L,          2010L, "cropland", 75,
    0.25, 50.25, .nbi_pol,     2807L,          2010L, "cropland", 25
  )
  out <- whep:::.ni_spread_over_support(
    sourced,
    cropland,
    c("lon", "lat", "polity_code", "year")
  )
  testthat::expect_identical(nrow(out), 4L)
  testthat::expect_equal(out$n_input_t, c(75, 25, 30, 10), tolerance = 1e-12)

  empty_out <- whep:::.ni_spread_over_support(
    sourced[3L, ],
    cropland,
    c("lon", "lat", "polity_code", "year")
  )
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_identical(names(empty_out), names(out))
})

# Offline invariants, scaling, disposal, bedding, and edge cases ---------------

testthat::test_that("build_n_inputs example and empty data work offline without reads", {
  testthat::local_mocked_bindings(
    whep_read_file = function(...) {
      cli::cli_abort("Unexpected remote read during offline test.")
    },
    .package = "whep"
  )

  ex <- whep::build_n_inputs(example = TRUE)
  testthat::expect_s3_class(ex, "tbl_df")
  testthat::expect_gt(nrow(ex), 0L)
  testthat::expect_true(all(ex$n_input_t >= 0))
  testthat::expect_null(attr(ex, ".internal.selfref", exact = TRUE))

  for (res in c("grid", "polity")) {
    for (pv in c("keep", "flag", "drop")) {
      out <- whep::build_n_inputs(
        resolution = res,
        polity_validity = pv,
        data = list()
      )
      testthat::expect_s3_class(out, "tbl_df")
      testthat::expect_identical(nrow(out), 0L)
      testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
      testthat::expect_identical("lon" %in% names(out), res == "grid")
      testthat::expect_identical("lat" %in% names(out), res == "grid")
      testthat::expect_identical(
        "reporting_polity_out_of_span" %in% names(out),
        pv == "flag"
      )
      testthat::expect_identical(
        out,
        whep::build_n_inputs(
          resolution = res,
          polity_validity = pv,
          data = list()
        )
      )
    }
  }
})

testthat::test_that("build_n_inputs is deterministic, additive, and conserves mass across cells and years", {
  pol <- .nbi_pol
  years <- c(2010L, 2011L)

  bnf_in <- dplyr::bind_rows(
    .nbi_to_polity(nb_fixture_bnf_input()),
    .nbi_to_polity(nb_fixture_bnf_input()) |>
      dplyr::mutate(lon = 0.75, crop_npp_n_t = 20, product_n_t = 8),
    .nbi_to_polity(nb_fixture_bnf_input()) |>
      dplyr::mutate(year = 2011L, crop_npp_n_t = 15, product_n_t = 6)
  )
  npp_in <- dplyr::bind_rows(
    .nbi_to_polity(nb_fixture_npp_input()),
    .nbi_to_polity(nb_fixture_npp_input()) |>
      dplyr::mutate(
        lon = 0.75,
        year = 2011L,
        product_dm_t = 120,
        residue_dm_t = 180,
        root_dm_t = 40
      )
  )
  cp_in <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~polity_frac, ~cell_area_ha,
    0.25, 50.25, pol,          1,            3000,
    0.75, 50.25, pol,          1,            3000
  )
  nhx_in <- tibble::tribble(
    ~lon, ~lat,  ~year, ~value_g,
    0.25, 50.25, 2010L, 2e9,
    0.75, 50.25, 2010L, 1e9,
    0.25, 50.25, 2011L, 1.5e9,
    0.75, 50.25, 2011L, 0.5e9
  )
  noy_in <- tibble::tribble(
    ~lon, ~lat,  ~year, ~value_g,
    0.25, 50.25, 2010L, 1e9,
    0.75, 50.25, 2010L, 0.5e9,
    0.25, 50.25, 2011L, 0.5e9,
    0.75, 50.25, 2011L, 0.5e9
  )
  cb_in <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~land_use,   ~year, ~area_ha, ~son_change_kgn_ha,
    0.25, 50.25, pol,          "Cropland",  2010L, 50,       12,
    0.75, 50.25, pol,          "Cropland",  2010L, 80,       5,
    0.25, 50.25, pol,          "Cropland",  2011L, 40,       10,
    0.75, 50.25, pol,          "Grassland", 2011L, 60,       -8
  )
  prod_in <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2010L, pol,          2511L,          "ha",  700,
    2010L, pol,          2807L,          "ha",  300,
    2011L, pol,          2511L,          "ha",  600,
    2011L, pol,          2807L,          "ha",  400
  )
  fert_in <- tibble::tribble(
    ~year, ~polity_code, ~synthetic_n_t,
    2010L, pol,          100,
    2011L, pol,          150
  )
  supp_in <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25, 50.25, pol,          2511L,          2010L, "cropland",  400,
    0.25, 50.25, pol,          2807L,          2010L, "cropland",  100,
    0.25, 50.25, pol,          3000L,          2010L, "grassland", 200,
    0.75, 50.25, pol,          2511L,          2010L, "cropland",  300,
    0.75, 50.25, pol,          2807L,          2010L, "cropland",  200,
    0.25, 50.25, pol,          2511L,          2011L, "cropland",  350,
    0.25, 50.25, pol,          2807L,          2011L, "cropland",  150,
    0.75, 50.25, pol,          2511L,          2011L, "cropland",  250,
    0.75, 50.25, pol,          2807L,          2011L, "cropland",  250
  )
  ca_type <- tibble::tribble(
    ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
    0.25, 50.25, 2010L, "c3ann",    500,
    0.75, 50.25, 2010L, "c3ann",    500,
    0.25, 50.25, 2011L, "c3ann",    500,
    0.75, 50.25, 2011L, "c3ann",    500
  )
  ca_pat <- tibble::tribble(
    ~lon, ~lat,  ~item_prod_code, ~harvest_fraction,
    0.25, 50.25, 15L,             0.6,
    0.75, 50.25, 15L,             0.4,
    0.25, 50.25, 27L,             0.3,
    0.75, 50.25, 27L,             0.7
  )
  ca_raw <- .ca_static_allocation(
    dplyr::mutate(cp_in, area_code = 10L, .after = "polity_code") |>
      dplyr::select(-"polity_code"),
    ca_pat,
    ca_type
  )
  ca_in <- list(
    weights = .nbi_to_polity(ca_raw$weights),
    fallback = .nbi_to_polity(ca_raw$fallback),
    share = ca_raw$share
  )

  d_all <- list(
    bnf_input = bnf_in,
    npp_n_input = npp_in,
    nhx = nhx_in,
    noy = noy_in,
    cell_polity = cp_in,
    carbon_balance = cb_in,
    primary_prod = prod_in,
    fertilizer = fert_in,
    crop_allocation = ca_in,
    ag_land_support = supp_in
  )

  grid_1 <- suppressMessages(
    whep::build_n_inputs(
      years = years,
      resolution = "grid",
      synthetic_method = "area_share",
      data = d_all
    )
  )
  grid_2 <- suppressMessages(
    whep::build_n_inputs(
      years = years,
      resolution = "grid",
      synthetic_method = "area_share",
      data = d_all
    )
  )
  testthat::expect_identical(grid_1, grid_2)
  testthat::expect_true(all(grid_1$n_input_t >= 0))
  testthat::expect_true(all(is.finite(grid_1$n_input_t)))

  # Multi-cell, multi-year grid-to-polity exact mass conservation.
  pol_out <- suppressMessages(
    whep::build_n_inputs(
      years = years,
      resolution = "polity",
      synthetic_method = "area_share",
      data = d_all
    )
  )
  grid_sum <- grid_1 |>
    dplyr::summarise(
      n_grid = sum(.data$n_input_t),
      .by = c("polity_code", "item_cbs_code", "year", "fert_type")
    )
  pol_sum <- pol_out |>
    dplyr::summarise(
      n_pol = sum(.data$n_input_t),
      .by = c("polity_code", "item_cbs_code", "year", "fert_type")
    )
  cmp <- dplyr::full_join(
    grid_sum,
    pol_sum,
    by = c("polity_code", "item_cbs_code", "year", "fert_type")
  )
  testthat::expect_false(anyNA(cmp$n_grid))
  testthat::expect_false(anyNA(cmp$n_pol))
  testthat::expect_equal(cmp$n_grid, cmp$n_pol, tolerance = 1e-10)

  # Stream additivity: combined mass equals sum of single-stream builds.
  solo_bnf <- suppressMessages(
    whep::build_n_inputs(years = years, data = list(bnf_input = bnf_in))
  )
  solo_rec <- suppressMessages(
    whep::build_n_inputs(years = years, data = list(npp_n_input = npp_in))
  )
  solo_dep <- suppressMessages(
    whep::build_n_inputs(
      years = years,
      data = list(
        nhx = nhx_in,
        noy = noy_in,
        cell_polity = cp_in,
        ag_land_support = supp_in
      )
    )
  )
  solo_som <- suppressMessages(
    whep::build_n_inputs(
      years = years,
      data = list(carbon_balance = cb_in, ag_land_support = supp_in)
    )
  )
  solo_syn <- suppressMessages(
    whep::build_n_inputs(
      years = years,
      resolution = "polity",
      synthetic_method = "area_share",
      data = list(
        primary_prod = prod_in,
        fertilizer = fert_in
      )
    )
  )
  solo_total <- sum(
    solo_bnf$n_input_t,
    solo_rec$n_input_t,
    solo_dep$n_input_t,
    solo_som$n_input_t,
    solo_syn$n_input_t
  )
  testthat::expect_equal(sum(grid_1$n_input_t), solo_total, tolerance = 1e-10)

  # Input row-order invariance at polity totals.
  d_rev <- d_all
  d_rev$bnf_input <- bnf_in[rev(seq_len(nrow(bnf_in))), ]
  d_rev$carbon_balance <- cb_in[rev(seq_len(nrow(cb_in))), ]
  d_rev$ag_land_support <- supp_in[rev(seq_len(nrow(supp_in))), ]
  d_rev$primary_prod <- prod_in[rev(seq_len(nrow(prod_in))), ]
  d_rev$fertilizer <- fert_in[rev(seq_len(nrow(fert_in))), ]
  pol_rev <- suppressMessages(
    whep::build_n_inputs(
      years = years,
      resolution = "polity",
      synthetic_method = "area_share",
      data = d_rev
    )
  )
  ord_cols <- c("polity_code", "item_cbs_code", "year", "fert_type")
  testthat::expect_equal(
    dplyr::arrange(pol_rev, dplyr::across(dplyr::all_of(ord_cols)))$n_input_t,
    dplyr::arrange(pol_out, dplyr::across(dplyr::all_of(ord_cols)))$n_input_t,
    tolerance = 1e-10
  )
})

testthat::test_that("grid-to-polity collapse computes N-weighted excreta_cpp_share", {
  pol <- .nbi_pol
  intake <- tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_quality, ~intake_dm_t,
    2010L, pol,        "0.25_50.25",   "Cattle_milk",       NA,
    "grass",       400,
    2010L, pol,        "0.75_50.25",   "Sheep",             NA,
    "grass",       300
  )
  gridded <- list(
    crops = tibble::tribble(
      ~year, ~territory, ~sub_territory, ~crop, ~manure_n_receptivity,
      ~crop_n_cap,
      2010L, pol,        "0.25_50.25",   "44",  6,                     200,
      2010L, pol,        "0.75_50.25",   "44",  6,                     200
    ),
    grass = tibble::tribble(
      ~year, ~territory, ~sub_territory, ~grass_n_cap,
      2010L, pol,        "0.25_50.25",   200,
      2010L, pol,        "0.75_50.25",   200
    )
  )
  d <- list(
    livestock_intake = intake,
    gridded = gridded,
    resolution = "subnational"
  )
  grid_out <- suppressMessages(
    whep::build_n_inputs(resolution = "grid", data = d)
  )
  pol_out <- suppressMessages(
    whep::build_n_inputs(resolution = "polity", data = d)
  )
  g_ex <- dplyr::filter(grid_out, .data$fert_type == "excreta")
  p_ex <- dplyr::filter(pol_out, .data$fert_type == "excreta")

  testthat::expect_identical(nrow(g_ex), 2L)
  testthat::expect_identical(nrow(p_ex), 1L)
  testthat::expect_equal(sum(g_ex$n_input_t), p_ex$n_input_t, tolerance = 1e-12)
  expected_share <- sum(g_ex$n_input_t * g_ex$excreta_cpp_share) /
    sum(g_ex$n_input_t)
  testthat::expect_gt(expected_share, 0)
  testthat::expect_lt(expected_share, 1)
  testthat::expect_equal(
    p_ex$excreta_cpp_share,
    expected_share,
    tolerance = 1e-12
  )
})

testthat::test_that("N-input streams scale linearly with input magnitudes", {
  base <- .nbi_polity_full_data()
  k <- 3.5

  # Synthetic (both coello and area_share, grid and polity resolutions)
  for (sm in c("coello", "area_share")) {
    d1 <- list(
      primary_prod = base$primary_prod,
      fertilizer = base$fertilizer,
      nhx = base$nhx,
      noy = base$noy,
      cell_polity = base$cell_polity,
      crop_allocation = base$crop_allocation,
      ag_land_support = base$ag_land_support
    )
    d2 <- d1
    d2$fertilizer <- dplyr::mutate(
      d1$fertilizer,
      synthetic_n_t = .data$synthetic_n_t * k
    )
    o1 <- suppressMessages(
      whep::build_n_inputs(synthetic_method = sm, data = d1)
    ) |>
      dplyr::filter(.data$fert_type == "synthetic")
    o2 <- suppressMessages(
      whep::build_n_inputs(synthetic_method = sm, data = d2)
    ) |>
      dplyr::filter(.data$fert_type == "synthetic")
    testthat::expect_equal(o2$n_input_t, o1$n_input_t * k, tolerance = 1e-10)
  }

  # Deposition (both territory and land scopes)
  cp_decomp <- dplyr::mutate(
    base$cell_polity,
    polity_area_ha = 2000,
    land_area_ha = 1200,
    inland_water_ha = 500,
    ice_area_ha = 300
  )
  for (sc in c("territory", "land")) {
    d1 <- list(
      nhx = base$nhx,
      noy = base$noy,
      cell_polity = cp_decomp,
      ag_land_support = base$ag_land_support,
      deposition_scope = sc
    )
    d2 <- d1
    d2$nhx <- dplyr::mutate(d1$nhx, value_g = .data$value_g * k)
    d2$noy <- dplyr::mutate(d1$noy, value_g = .data$value_g * k)
    o1 <- suppressMessages(whep::build_n_inputs(data = d1))
    o2 <- suppressMessages(whep::build_n_inputs(data = d2))
    testthat::expect_equal(o2$n_input_t, o1$n_input_t * k, tolerance = 1e-10)
  }

  # SOM mineralization
  d_som1 <- list(
    carbon_balance = base$carbon_balance,
    ag_land_support = base$ag_land_support
  )
  d_som2 <- d_som1
  d_som2$carbon_balance <- dplyr::mutate(
    d_som1$carbon_balance,
    son_change_kgn_ha = .data$son_change_kgn_ha * k
  )
  som1 <- suppressMessages(whep::build_n_inputs(data = d_som1))
  som2 <- suppressMessages(whep::build_n_inputs(data = d_som2))
  testthat::expect_equal(som2$n_input_t, som1$n_input_t * k, tolerance = 1e-10)

  # BNF
  d_bnf1 <- list(bnf_input = base$bnf_input)
  d_bnf2 <- list(
    bnf_input = dplyr::mutate(
      base$bnf_input,
      crop_npp_n_t = .data$crop_npp_n_t * k,
      product_n_t = .data$product_n_t * k,
      weed_npp_n_t = .data$weed_npp_n_t * k,
      area_ha = .data$area_ha * k
    )
  )
  bnf1 <- whep::build_n_inputs(data = d_bnf1)
  bnf2 <- whep::build_n_inputs(data = d_bnf2)
  testthat::expect_equal(bnf2$n_input_t, bnf1$n_input_t * k, tolerance = 1e-10)

  # Recycling (both soil-returned and total residue bases)
  for (rb in c("residue_soil_returned", "total_residue")) {
    d_rec1 <- list(npp_n_input = base$npp_n_input, recycling_residue_basis = rb)
    d_rec2 <- list(
      npp_n_input = dplyr::mutate(
        base$npp_n_input,
        product_dm_t = .data$product_dm_t * k,
        residue_dm_t = .data$residue_dm_t * k,
        root_dm_t = .data$root_dm_t * k
      ),
      recycling_residue_basis = rb
    )
    rec1 <- whep::build_n_inputs(data = d_rec1)
    rec2 <- whep::build_n_inputs(data = d_rec2)
    testthat::expect_equal(
      rec2$n_input_t,
      rec1$n_input_t * k,
      tolerance = 1e-10
    )
  }
})

testthat::test_that("disposal_method and residual_fate_shares govern residual manure and validate inputs", {
  pol <- .nbi_pol
  intake_big <- dplyr::mutate(
    nb_fixture_livestock_intake(),
    territory = pol,
    intake_dm_t = .data$intake_dm_t * 20
  )
  gridded_2cell <- list(
    crops = tibble::tribble(
      ~year, ~territory, ~sub_territory, ~crop, ~manure_n_receptivity,
      ~crop_n_cap,
      2010L, pol,        "0.25_50.25",   "44",  6,                     5,
      2010L, pol,        "10.25_50.25",  "44",  6,                     500
    ),
    grass = tibble::tribble(
      ~year, ~territory, ~sub_territory, ~grass_n_cap,
      2010L, pol,        "0.25_50.25",   2,
      2010L, pol,        "10.25_50.25",  50
    )
  )
  support_2cell <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,   ~area_ha,
    0.25,  50.25, pol,          2513L,          2010L, "cropland",  100,
    0.25,  50.25, pol,          3000L,          2010L, "grassland", 100,
    10.25, 50.25, pol,          2513L,          2010L, "cropland",  500,
    10.25, 50.25, pol,          3000L,          2010L, "grassland", 100
  )
  d_base <- list(
    livestock_intake = intake_big,
    gridded = gridded_2cell,
    ag_land_support = support_2cell
  )

  out_room <- suppressMessages(
    whep::build_n_inputs(disposal_method = "polity_room", data = d_base)
  )
  out_over <- suppressMessages(
    whep::build_n_inputs(disposal_method = "over_apply_local", data = d_base)
  )
  # Both conserving methods preserve 100% of total manure N mass.
  testthat::expect_equal(
    sum(out_room$n_input_t),
    sum(out_over$n_input_t),
    tolerance = 1e-10
  )
  testthat::expect_true(all(out_room$method_manure_disposal == "polity_room"))
  testthat::expect_true(
    all(out_over$method_manure_disposal == "over_apply_local")
  )
  # polity_room shifts post-transport residual onto the distant spare-room cell.
  testthat::expect_gt(
    sum(out_room$n_input_t[out_room$lon == 10.25]),
    sum(out_over$n_input_t[out_over$lon == 10.25])
  )

  # split_fates excludes non-ag fates (forest_natural + disposal) and informs.
  shares <- c(
    cropland = 0.3,
    grassland = 0.2,
    forest_natural = 0.3,
    disposal = 0.2
  )
  gridded_tight <- list(
    crops = gridded_2cell$crops[1L, ],
    grass = gridded_2cell$grass[1L, ]
  )
  d_tight <- list(
    livestock_intake = intake_big,
    gridded = gridded_tight,
    ag_land_support = support_2cell[1:2, ]
  )
  out_tight_room <- suppressMessages(
    whep::build_n_inputs(disposal_method = "polity_room", data = d_tight)
  )
  testthat::expect_message(
    out_split <- whep::build_n_inputs(
      disposal_method = "split_fates",
      residual_fate_shares = shares,
      data = d_tight
    ),
    class = "whep_manure_non_ag_excluded"
  )
  testthat::expect_lt(sum(out_split$n_input_t), sum(out_tight_room$n_input_t))
  testthat::expect_true(all(out_split$method_manure_disposal == "split_fates"))

  # Validation error paths for disposal_method and residual_fate_shares.
  testthat::expect_error(
    whep::build_n_inputs(disposal_method = "burn_it", data = list())
  )
  testthat::expect_error(
    whep::build_n_inputs(disposal_method = "split_fates", data = list())
  )
  testthat::expect_error(
    whep::build_n_inputs(
      disposal_method = "split_fates",
      residual_fate_shares = c(
        cropland = 0.5,
        grassland = 0.5,
        forest_natural = 0.5,
        disposal = 0
      ),
      data = list()
    )
  )
  testthat::expect_error(
    whep::build_n_inputs(
      disposal_method = "polity_room",
      residual_fate_shares = shares,
      data = list()
    )
  )
})

testthat::test_that("residue_destiny_input returns exact bedding N into manure inputs", {
  pol <- .nbi_pol
  intake_pol <- dplyr::mutate(nb_fixture_livestock_intake(), territory = pol)
  gridded_pol <- nb_fixture_gridded()
  gridded_pol$crops$territory <- pol
  gridded_pol$grass$territory <- pol
  npp_pol <- .nbi_to_polity(nb_fixture_npp_input())

  no_bed <- suppressMessages(
    whep::build_n_inputs(
      data = list(livestock_intake = intake_pol, gridded = gridded_pol)
    )
  )
  with_bed <- suppressMessages(
    whep::build_n_inputs(
      data = list(
        livestock_intake = intake_pol,
        gridded = gridded_pol,
        residue_destiny_input = npp_pol
      )
    )
  )
  bed_supply <- whep:::.ni_manure_bedding(list(residue_destiny_input = npp_pol))
  testthat::expect_gt(sum(bed_supply$bedding_n_t), 0)
  testthat::expect_equal(
    sum(with_bed$n_input_t) - sum(no_bed$n_input_t),
    sum(bed_supply$bedding_n_t),
    tolerance = 1e-10
  )

  # Zero bedding fraction adds zero N (exact parity with omitting destiny).
  zero_bed <- suppressMessages(
    whep::build_n_inputs(
      data = list(
        livestock_intake = intake_pol,
        gridded = gridded_pol,
        residue_destiny_input = npp_pol,
        residue_bedding = "fraction",
        residue_bedding_fraction = 0
      )
    )
  )
  testthat::expect_equal(zero_bed, no_bed, tolerance = 1e-12)
})

testthat::test_that("build_n_inputs validates arguments, spatial keys, and support contracts", {
  pol <- .nbi_pol

  testthat::expect_error(
    whep::build_n_inputs(synthetic_method = "invalid", data = list())
  )
  testthat::expect_error(
    whep::build_n_inputs(manure_method = "invalid", data = list())
  )
  testthat::expect_error(
    whep::build_n_inputs(years = "2010", data = list())
  )
  testthat::expect_error(
    whep::build_n_inputs(
      data = list(
        cell_polity = .nbi_to_polity(nb_fixture_cell_polity()),
        ag_land_support = .nbi_ag_land_support(),
        deposition_scope = "ocean"
      )
    ),
    "deposition_scope"
  )
  testthat::expect_error(
    whep::build_n_inputs(
      data = list(crop_patterns = .nbi_crop_patterns())
    ),
    "build_n_inputs"
  )

  # Grid resolution refuses missing lon/lat (e.g. synthetic without cell_polity).
  testthat::expect_error(
    whep::build_n_inputs(
      resolution = "grid",
      synthetic_method = "area_share",
      data = list(
        primary_prod = .nbi_primary_prod(),
        fertilizer = tibble::tibble(
          year = 2010L,
          polity_code = pol,
          synthetic_n_t = 100
        )
      )
    ),
    "missing spatial keys"
  )

  # Fertilizer without synthetic_n_t / n_t / Value aborts clearly.
  testthat::expect_error(
    whep:::.ni_synthetic_totals_polity(
      tibble::tibble(year = 2010L, polity_code = pol, amount = 100)
    ),
    "synthetic_n_t"
  )

  # Support validation: missing column, invalid land_use, wrong grassland code.
  testthat::expect_error(
    whep:::.ni_land_support(list(
      ag_land_support = dplyr::select(.nbi_ag_land_support(), -"area_ha")
    ))
  )
  testthat::expect_error(
    whep:::.ni_land_support(list(
      ag_land_support = dplyr::mutate(
        .nbi_ag_land_support(),
        land_use = "forest"
      )
    )),
    "agricultural support only"
  )
  testthat::expect_error(
    whep:::.ni_land_support(list(
      ag_land_support = tibble::tribble(
        ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,   ~area_ha,
        0.25, 50.25, pol,          2511L,          2010L, "grassland", 500
      )
    )),
    "3000"
  )

  # Non-positive, NA, and Inf area_ha rows are filtered from support cleanly.
  noisy_supp <- dplyr::bind_rows(
    .nbi_ag_land_support(),
    tibble::tribble(
      ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,  ~area_ha,
      0.25, 50.25, pol,          2511L,          2010L, "cropland", 0,
      0.25, 50.25, pol,          2511L,          2010L, "cropland", -10,
      0.25, 50.25, pol,          2511L,          2010L, "cropland", NA_real_,
      0.25, 50.25, pol,          2511L,          2010L, "cropland", Inf,
      0.25, 50.25, pol,          NA_integer_,    2010L, "cropland", 100
    )
  )
  clean_supp <- whep:::.ni_land_support(list(ag_land_support = noisy_supp))
  testthat::expect_equal(
    dplyr::arrange(clean_supp, .data$item_cbs_code),
    dplyr::arrange(.nbi_ag_land_support(), .data$item_cbs_code),
    tolerance = 1e-12
  )
})

testthat::test_that("duplicate keys collapse cleanly and full data.table inputs stay immutable", {
  pol <- .nbi_pol
  # Duplicate fertilizer and primary_prod rows sum without multiplying totals.
  fert_dup <- tibble::tribble(
    ~year, ~polity_code, ~synthetic_n_t,
    2010L, pol,          40,
    2010L, pol,          60
  )
  prod_dup <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2010L, pol,          2511L,          "ha",  400,
    2010L, pol,          2511L,          "ha",  300,
    2010L, pol,          2807L,          "ha",  300
  )
  out_dup <- whep::build_n_inputs(
    resolution = "polity",
    synthetic_method = "area_share",
    data = list(primary_prod = prod_dup, fertilizer = fert_dup)
  )
  testthat::expect_equal(sum(out_dup$n_input_t), 100, tolerance = 1e-12)
  testthat::expect_equal(
    out_dup$n_input_t[out_dup$item_cbs_code == 2511L],
    70,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_dup$n_input_t[out_dup$item_cbs_code == 2807L],
    30,
    tolerance = 1e-12
  )

  # Full 7-stream data.table parity and caller immutability.
  full_tbl <- .nbi_polity_full_data()
  full_dt <- full_tbl
  hashes <- list()
  for (nm in names(full_dt)) {
    if (is.data.frame(full_dt[[nm]])) {
      full_dt[[nm]] <- data.table::as.data.table(full_dt[[nm]])
      hashes[[nm]] <- rlang::hash(full_dt[[nm]])
    }
  }
  full_dt$gridded$crops <- data.table::as.data.table(full_tbl$gridded$crops)
  full_dt$gridded$grass <- data.table::as.data.table(full_tbl$gridded$grass)
  h_crops <- rlang::hash(full_dt$gridded$crops)
  h_grass <- rlang::hash(full_dt$gridded$grass)

  ref <- suppressMessages(whep::build_n_inputs(data = full_tbl))
  got <- suppressMessages(whep::build_n_inputs(data = full_dt))

  testthat::expect_s3_class(got, "tbl_df")
  testthat::expect_null(attr(got, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(got, ref, tolerance = 1e-12)
  for (nm in names(hashes)) {
    testthat::expect_identical(rlang::hash(full_dt[[nm]]), hashes[[nm]])
  }
  testthat::expect_identical(rlang::hash(full_dt$gridded$crops), h_crops)
  testthat::expect_identical(rlang::hash(full_dt$gridded$grass), h_grass)
})

testthat::test_that("mocked deposition reader forwards polity_validity and .ni_as_tibble keeps access", {
  pol <- .nbi_pol
  seen <- new.env(parent = emptyenv())
  seen$pv <- NULL

  testthat::local_mocked_bindings(
    build_n_deposition = function(
      polity_validity = "keep",
      data = list(),
      ...
    ) {
      seen$pv <- polity_validity
      tibble::tibble(
        lon = 0.25,
        lat = 50.25,
        polity_code = pol,
        year = 2010L,
        area_category = "territory",
        method_area_split = "none",
        method_deposition = "mock_corrected",
        deposition_kgn_ha = 20,
        deposition_n_t = 60
      )
    },
    .package = "whep"
  )

  out <- whep::build_n_inputs(
    polity_validity = "flag",
    data = list(
      cell_polity = .nbi_to_polity(nb_fixture_cell_polity()),
      ag_land_support = .nbi_ag_land_support()
    )
  )
  testthat::expect_identical(seen$pv, "flag")
  testthat::expect_true(all(out$method_deposition == "mock_corrected"))
  # 20 kg N/ha across 700 + 300 + 500 = 1500 ha -> 30 t N total.
  testthat::expect_equal(sum(out$n_input_t), 30, tolerance = 1e-12)

  # .ni_as_tibble preserves restricted-access mark on both tibble and data.table.
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  r_tbl <- whep::whep_carry_access(.nbi_primary_prod(), tag)
  r_dt <- whep::whep_carry_access(
    data.table::as.data.table(.nbi_primary_prod()),
    tag
  )
  attr(r_tbl, ".cb_extracts") <- list(x = 1L)
  out_rtbl <- whep:::.ni_as_tibble(r_tbl)
  out_rdt <- whep:::.ni_as_tibble(r_dt)
  testthat::expect_identical(whep::whep_data_access(out_rtbl), "restricted")
  testthat::expect_identical(whep::whep_data_access(out_rdt), "restricted")
  testthat::expect_null(attr(out_rtbl, ".cb_extracts", exact = TRUE))
  testthat::expect_null(attr(out_rdt, ".internal.selfref", exact = TRUE))
})

testthat::test_that("build_n_inputs() preserves restricted-access provenance across streams", {
  pol <- .nbi_pol
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  bnf <- .nbi_to_polity(nb_fixture_bnf_input(), pol)

  out_attr <- whep::build_n_inputs(
    data = list(bnf_input = whep::whep_carry_access(bnf, tag))
  )
  testthat::expect_identical(whep::whep_data_access(out_attr), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(out_attr),
    class = "whep_restricted_publish"
  )

  cb_col <- dplyr::mutate(.nbi_carbon_balance(), data_access = "restricted")
  out_col <- suppressMessages(whep::build_n_inputs(
    resolution = "polity",
    data = list(
      carbon_balance = cb_col,
      ag_land_support = .nbi_ag_land_support()
    )
  ))
  testthat::expect_identical(whep::whep_data_access(out_col), "restricted")

  fert_dt <- whep::whep_carry_access(
    data.table::data.table(
      year = 2010L,
      polity_code = pol,
      synthetic_n_t = 100
    ),
    tag
  )
  out_dt <- whep::build_n_inputs(
    resolution = "polity",
    synthetic_method = "area_share",
    data = list(primary_prod = .nbi_primary_prod(), fertilizer = fert_dt)
  )
  testthat::expect_identical(whep::whep_data_access(out_dt), "restricted")

  testthat::local_mocked_bindings(
    build_n_deposition = function(...) {
      whep::whep_carry_access(
        tibble::tibble(
          lon = 0.25,
          lat = 50.25,
          polity_code = pol,
          year = 2010L,
          area_category = "territory",
          method_area_split = "none",
          method_deposition = "hani",
          deposition_kgn_ha = 20,
          deposition_n_t = 60
        ),
        tag
      )
    },
    .package = "whep"
  )
  out_mock <- whep::build_n_inputs(
    data = list(
      cell_polity = .nbi_to_polity(nb_fixture_cell_polity(), pol),
      ag_land_support = .nbi_ag_land_support()
    )
  )
  testthat::expect_identical(whep::whep_data_access(out_mock), "restricted")

  out_pub <- whep::build_n_inputs(data = list(bnf_input = bnf))
  testthat::expect_identical(whep::whep_data_access(out_pub), "unknown")
  testthat::expect_no_error(whep::whep_assert_publishable(out_pub))
})

testthat::test_that(".ni_deposition_in_scope() and .ni_check_one_rate() reject non-finite rates", {
  mk_dep <- function(rate) {
    tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = .nbi_pol,
      year = 2010L,
      area_category = "territory",
      method_area_split = "none",
      method_deposition = "hani",
      deposition_kgn_ha = rate,
      deposition_n_t = 10
    )
  }
  for (bad_rate in c(NA_real_, NaN, Inf, -Inf)) {
    testthat::expect_error(
      whep:::.ni_deposition_in_scope(mk_dep(bad_rate), "territory"),
      class = "whep_n_deposition_rate_invalid"
    )
  }
  testthat::expect_error(
    whep:::.ni_check_one_rate(
      tibble::tibble(deposition_kgn_ha = NA_real_, rate_spread = NA_real_)
    ),
    class = "whep_n_deposition_rate_invalid"
  )
})

testthat::test_that("build_n_inputs(example = TRUE) matches real grid schema including method_crop_components", {
  ex <- whep::build_n_inputs(example = TRUE)
  real <- whep::build_n_inputs(
    data = list(bnf_input = .nbi_to_polity(nb_fixture_bnf_input()))
  )
  testthat::expect_true("method_crop_components" %in% names(ex))
  testthat::expect_identical(
    setdiff(whep:::.ni_schema(), names(ex)),
    character(0)
  )
  testthat::expect_identical(setdiff(names(real), names(ex)), character(0))
  is_syn <- ex$fert_type == "synthetic"
  testthat::expect_true(all(!is.na(ex$method_crop_components[is_syn])))
  testthat::expect_true(all(is.na(ex$method_crop_components[!is_syn])))
})

testthat::test_that(".n_inputs_som() rejects negative, missing, or non-finite area_ha and son_change_kgn_ha", {
  mk_cb <- function(area_ha, son_kgn_ha) {
    tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = .nbi_pol,
      land_use = "Cropland",
      year = 2010L,
      area_ha = area_ha,
      son_change_kgn_ha = son_kgn_ha
    )
  }
  testthat::expect_error(
    whep:::.n_inputs_som(list(carbon_balance = mk_cb(-50, 12))),
    class = "whep_n_inputs_som_invalid"
  )
  testthat::expect_error(
    whep:::.n_inputs_som(list(carbon_balance = mk_cb(NA_real_, 12))),
    class = "whep_n_inputs_som_invalid"
  )
  testthat::expect_error(
    whep:::.n_inputs_som(list(carbon_balance = mk_cb(Inf, 12))),
    class = "whep_n_inputs_som_invalid"
  )
  testthat::expect_error(
    whep:::.n_inputs_som(list(carbon_balance = mk_cb(50, Inf))),
    class = "whep_n_inputs_som_invalid"
  )
  testthat::expect_error(
    whep:::.n_inputs_som(list(
      carbon_balance = dplyr::select(mk_cb(50, 12), -"area_ha")
    )),
    class = "whep_n_inputs_som_invalid"
  )
})

testthat::test_that("synthetic totals and crop-area helpers reject Inf and missing year columns", {
  pol <- .nbi_pol
  testthat::expect_error(
    whep:::.ni_synthetic_totals_polity(
      tibble::tibble(year = 2010L, polity_code = pol, synthetic_n_t = Inf)
    ),
    class = "whep_n_inputs_nonfinite"
  )
  testthat::expect_error(
    whep:::.ni_synthetic_totals_polity(
      tibble::tibble(polity_code = pol, synthetic_n_t = 100)
    ),
    class = "whep_n_inputs_missing_year"
  )
  prod_inf <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2010L, pol,          2511L,          "ha",  Inf,
    2010L, pol,          2807L,          "ha",  300
  )
  testthat::expect_error(
    whep:::.ni_synthetic_shares_polity(prod_inf, method = "area_share"),
    class = "whep_n_inputs_nonfinite"
  )
  testthat::expect_error(
    whep:::.ni_crop_area_polity(
      tibble::tibble(polity_code = pol, item_cbs_code = 2511L, value = 100)
    ),
    class = "whep_n_inputs_missing_year"
  )

  # NaN crop areas must abort identically to Inf instead of silently shifting
  # 100% of synthetic N onto remaining crops.
  prod_nan <- tibble::tribble(
    ~year, ~polity_code, ~item_cbs_code, ~unit, ~value,
    2010L, pol,          2511L,          "ha",  NaN,
    2010L, pol,          2807L,          "ha",  1000
  )
  ft_pol <- tibble::tibble(
    year = 2010L,
    polity_code = pol,
    element = "Agricultural Use",
    item = "Nutrient nitrogen N (total)",
    Value = 500
  )
  testthat::expect_error(
    whep:::.ni_crop_area_polity(prod_nan),
    class = "whep_n_inputs_nonfinite"
  )
  testthat::expect_error(
    whep::build_n_inputs(
      years = 2010L,
      resolution = "polity",
      synthetic_method = "area_share",
      data = list(primary_prod = prod_nan, fertilizer = ft_pol)
    ),
    class = "whep_n_inputs_nonfinite"
  )

  # Genuine NA_real_ crop area still drops cleanly without aborting.
  prod_na <- dplyr::mutate(
    prod_nan,
    value = dplyr::if_else(is.nan(.data$value), NA_real_, .data$value)
  )
  area_na <- whep:::.ni_crop_area_polity(prod_na)
  testthat::expect_identical(area_na$item_cbs_code, 2807L)
  testthat::expect_equal(area_na$area_ha, 1000)
})

testthat::test_that(".ni_pool_stranded() preserves method_deposition during reallocation", {
  pol <- .nbi_pol
  str_dep <- dplyr::bind_rows(
    whep:::.ni_empty(),
    tibble::tibble(
      lon = 9.25,
      lat = 50.25,
      polity_code = pol,
      item_cbs_code = NA_integer_,
      year = 2010L,
      fert_type = "deposition",
      n_input_t = 10,
      method_deposition = "emep_corrected",
      method_deposition_scope = "territory"
    )
  )
  sup <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,  ~area_ha,
    0.25, 50.25, pol,          2511L,          2010L, "cropland", 100,
    0.25, 50.25, pol,          2807L,          2010L, "cropland", 300
  )
  out <- suppressMessages(whep:::.ni_allocate_unattributed(
    str_dep,
    list(ag_land_support = sup),
    "reallocate"
  ))
  testthat::expect_identical(
    out$method_deposition,
    c("emep_corrected", "emep_corrected")
  )
  testthat::expect_equal(out$n_input_t, c(2.5, 7.5), tolerance = 1e-12)
})

testthat::test_that(".ni_spread_over_support() handles overlapping area_ha on sourced rows", {
  pol <- .nbi_pol
  src <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = pol,
    year = 2010L,
    fert_type = "human",
    n_input_t = 10,
    .source_row = 1L,
    area_ha = 50
  )
  sup <- tibble::tribble(
    ~lon, ~lat,  ~polity_code, ~item_cbs_code, ~year, ~land_use,  ~area_ha,
    0.25, 50.25, pol,          2511L,          2010L, "cropland", 100,
    0.25, 50.25, pol,          2807L,          2010L, "cropland", 300
  )
  out <- whep:::.ni_spread_over_support(
    src,
    sup,
    c("lon", "lat", "polity_code", "year")
  )
  testthat::expect_equal(out$n_input_t, c(2.5, 7.5), tolerance = 1e-12)
  testthat::expect_false("..ni_sup_area" %in% names(out))
})

# Runs last: every fixture the tests above shared must still be exactly what
# a fresh build produces, so no test's edits leaked into another's input.
testthat::test_that("the shared input fixtures were never mutated", {
  expect_n_fixtures_untouched("nbi_")
})
