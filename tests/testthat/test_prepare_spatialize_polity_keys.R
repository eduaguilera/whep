# Offline tests for dual-key (`polity_code` + `area_code`) spatialize national
# tables (`spatialize-country-areas` and `spatialize-livestock-country-data`,
# epic #458, Policy 14).

.load_prep_spatialize_env <- function() {
  path <- .prepare_spatialize_path()
  if (!nzchar(path)) {
    .skip_no_prepare_spatialize()
  }
  testthat::skip_if_not_installed("ncdf4")
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)
  env
}

.dual_key_crop_grids <- function() {
  list(
    legacy = tibble::tribble(
      ~lon, ~lat, ~area_code, ~cell_area_frac,
      0.25, 0.25, 1L,         1,
      0.75, 0.25, 2L,         1
    ),
    polity = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~cell_area_frac, ~start_year, ~end_year,
      0.25, 0.25, "ARM-1991-2025", 1,               1991L,       2025L,
      0.75, 0.25, "AFG-1919-2025", 1,               1919L,       2025L
    ),
    patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 0.25, 15L,             1,
      0.75, 0.25, 15L,             1
    ),
    cropland = tibble::tribble(
      ~lon, ~lat, ~year, ~cropland_ha, ~irrigated_ha,
      0.25, 0.25, 2000L, 100,          20,
      0.75, 0.25, 2000L, 100,          40
    ),
    pasture = tibble::tribble(
      ~lon, ~lat, ~year, ~pasture_ha, ~rangeland_ha,
      0.25, 0.25, 2020L, 80,          20,
      0.75, 0.25, 2020L, 60,          40
    ),
    cropland_ls = tibble::tribble(
      ~lon, ~lat, ~year, ~cropland_ha,
      0.25, 0.25, 2020L, 100,
      0.75, 0.25, 2020L, 100
    )
  )
}

testthat::test_that("dual-key national crop and livestock tables run on both legacy and polity grids", {
  g <- .dual_key_crop_grids()

  crop_legacy_in <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha, ~irrigated_area_ha,
    2000L, 1L,         15L,             30,                 10,
    2000L, 2L,         15L,             70,                 25
  )
  crop_dual_in <- tibble::tibble(
    year = crop_legacy_in$year,
    area_code = crop_legacy_in$area_code,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    item_prod_code = crop_legacy_in$item_prod_code,
    harvested_area_ha = crop_legacy_in$harvested_area_ha,
    irrigated_area_ha = crop_legacy_in$irrigated_area_ha
  )

  crop_ref <- suppressMessages(whep::build_gridded_landuse(
    crop_legacy_in,
    g$patterns,
    g$cropland,
    g$legacy,
    config = list(years = 2000L)
  ))
  crop_on_legacy <- suppressMessages(whep::build_gridded_landuse(
    crop_dual_in,
    g$patterns,
    g$cropland,
    g$legacy,
    config = list(years = 2000L)
  ))
  crop_on_polity <- suppressMessages(whep::build_gridded_landuse(
    crop_dual_in,
    g$patterns,
    g$cropland,
    g$polity,
    config = list(years = 2000L)
  ))

  testthat::expect_equal(crop_on_legacy, crop_ref, tolerance = 1e-12)
  testthat::expect_true("area_code" %in% names(crop_on_legacy))
  testthat::expect_true("polity_code" %in% names(crop_on_polity))
  testthat::expect_false("area_code" %in% names(crop_on_polity))
  testthat::expect_equal(
    dplyr::arrange(crop_on_polity, lon, lat)$rainfed_ha,
    dplyr::arrange(crop_ref, lon, lat)$rainfed_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    dplyr::arrange(crop_on_polity, lon, lat)$irrigated_ha,
    dplyr::arrange(crop_ref, lon, lat)$irrigated_ha,
    tolerance = 1e-12
  )

  ls_legacy_in <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads, ~enteric_ch4_kt, ~manure_ch4_kt, ~manure_n2o_kt, ~manure_n_mg,
    2020L, 1L,         "cattle_dairy", 1000,   100,             10,             1,              50,
    2020L, 2L,         "cattle_dairy", 400,    40,              4,              0.5,            20
  )
  ls_dual_in <- tibble::add_column(
    ls_legacy_in,
    polity_code = c("ARM-1991-2025", "AFG-1919-2025"),
    .after = "area_code"
  )

  species_proxy <- tibble::tibble(
    species_group = "cattle_dairy",
    spatial_proxy = "pasture"
  )

  ls_ref <- suppressMessages(whep::build_gridded_livestock(
    ls_legacy_in,
    g$pasture,
    g$cropland_ls,
    g$legacy,
    species_proxy = species_proxy,
    years = 2020L
  ))
  ls_on_legacy <- suppressMessages(whep::build_gridded_livestock(
    ls_dual_in,
    g$pasture,
    g$cropland_ls,
    g$legacy,
    species_proxy = species_proxy,
    years = 2020L
  ))
  ls_on_polity <- suppressMessages(whep::build_gridded_livestock(
    ls_dual_in,
    g$pasture,
    g$cropland_ls,
    g$polity,
    species_proxy = species_proxy,
    years = 2020L
  ))

  testthat::expect_equal(ls_on_legacy, ls_ref, tolerance = 1e-12)
  testthat::expect_true("area_code" %in% names(ls_on_legacy))
  testthat::expect_true("polity_code" %in% names(ls_on_polity))
  testthat::expect_false("area_code" %in% names(ls_on_polity))
  for (col in c(
    "heads",
    "enteric_ch4_kt",
    "manure_ch4_kt",
    "manure_n2o_kt",
    "manure_n_mg"
  )) {
    testthat::expect_equal(
      dplyr::arrange(ls_on_polity, lon, lat)[[col]],
      dplyr::arrange(ls_ref, lon, lat)[[col]],
      tolerance = 1e-12
    )
  }
})

testthat::test_that(".attach_spatial_polity_code resolves year-aware codes and enforces invariants", {
  env <- .load_prep_spatialize_env()
  testthat::expect_true(exists(
    ".attach_spatial_polity_code",
    envir = env,
    mode = "function"
  ))

  tbl <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    1965L, 16L,        15L,             10,
    2000L, 16L,        15L,             20,
    2012L, 185L,       15L,             30,
    2020L, 185L,       15L,             40
  )
  out <- env$.attach_spatial_polity_code(
    tbl,
    key_cols = c("year", "polity_code", "item_prod_code"),
    label = "country_areas"
  )
  testthat::expect_identical(
    names(out),
    c("year", "area_code", "polity_code", "item_prod_code", "harvested_area_ha")
  )
  testthat::expect_identical(
    out$polity_code,
    c("BGD-1947-1971", "BGD-1971-2025", "RUS-1991-2014", "RUS-2014-2025")
  )

  # Empty input keeps exact dual-key schema.
  empty_out <- env$.attach_spatial_polity_code(
    tbl[0, ],
    key_cols = c("year", "polity_code", "item_prod_code"),
    label = "country_areas"
  )
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_identical(empty_out$polity_code, character(0L))

  # Unresolvable area_code aborts loudly.
  bad_area <- tibble::tibble(
    year = 2000L,
    area_code = 999999L,
    item_prod_code = 15L,
    harvested_area_ha = 10
  )
  testthat::expect_error(
    env$.attach_spatial_polity_code(
      bad_area,
      key_cols = c("year", "polity_code", "item_prod_code"),
      label = "country_areas"
    ),
    class = "whep_spatialize_polity_unresolved"
  )

  # Duplicate native key aborts loudly.
  dup_tbl <- dplyr::bind_rows(tbl[1, ], tbl[1, ])
  testthat::expect_error(
    env$.attach_spatial_polity_code(
      dup_tbl,
      key_cols = c("year", "polity_code", "item_prod_code"),
      label = "country_areas"
    ),
    class = "whep_spatialize_polity_duplicate"
  )
})

testthat::test_that("prepare_country_areas emits dual-key table compatible with legacy and polity grids", {
  env <- .load_prep_spatialize_env()
  g <- .dual_key_crop_grids()

  env$.luh2_country_totals <- function(...) {
    tibble::tribble(
      ~year, ~area_code, ~luh2_type, ~crop_ha, ~irrig_ha,
      2000L, 1L,         "c3ann",    100,      10,
      2000L, 2L,         "c3ann",    100,      25
    )
  }
  prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit, ~value,
    2000L, 1L,         "15",            "ha",  30,
    2000L, 2L,         "15",            "ha",  70
  )

  ca <- suppressMessages(env$prepare_country_areas(
    l_files_dir = withr::local_tempdir(),
    year_range = 2000L,
    country_grid = g$legacy,
    target_res = 0.5,
    prod = prod
  ))
  testthat::expect_identical(
    names(ca),
    c(
      "year",
      "area_code",
      "polity_code",
      "item_prod_code",
      "harvested_area_ha",
      "irrigated_area_ha"
    )
  )
  testthat::expect_identical(
    dplyr::arrange(ca, area_code)$polity_code,
    c("ARM-1991-2025", "AFG-1919-2025")
  )

  on_legacy <- suppressMessages(whep::build_gridded_landuse(
    ca,
    g$patterns,
    g$cropland,
    g$legacy,
    config = list(years = 2000L)
  ))
  on_polity <- suppressMessages(whep::build_gridded_landuse(
    ca,
    g$patterns,
    g$cropland,
    g$polity,
    config = list(years = 2000L)
  ))
  testthat::expect_true("area_code" %in% names(on_legacy))
  testthat::expect_true("polity_code" %in% names(on_polity))
  testthat::expect_false("area_code" %in% names(on_polity))
  testthat::expect_equal(
    dplyr::arrange(on_polity, lon, lat)$rainfed_ha,
    dplyr::arrange(on_legacy, lon, lat)$rainfed_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    dplyr::arrange(on_polity, lon, lat)$irrigated_ha,
    dplyr::arrange(on_legacy, lon, lat)$irrigated_ha,
    tolerance = 1e-12
  )
})

testthat::test_that(".build_livestock_country_data emits dual-key table compatible with legacy and polity grids", {
  testthat::skip_if_not_installed("nanoparquet")
  env <- .load_prep_spatialize_env()
  g <- .dual_key_crop_grids()

  mapping <- readr::read_csv(
    system.file("extdata", "livestock_mapping.csv", package = "whep"),
    show_col_types = FALSE
  )
  prod <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~unit,   ~value,
    2020L, 1L,         "960",           "heads", 1000,
    2020L, 2L,         "960",           "heads", 400
  )
  nex <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~nex_kg_n_head,
    2020L, 1L,         "cattle_dairy", 50,
    2020L, 2L,         "cattle_dairy", 50
  )
  emi_raw <- tibble::tribble(
    ~Source,      ~`Area Code`, ~Year, ~Item,           ~Element,                                ~Value,
    "FAO TIER 1", 1L,           2020L, "Cattle, dairy", "Enteric fermentation (Emissions CH4)",  100,
    "FAO TIER 1", 1L,           2020L, "Cattle, dairy", "Manure management (Emissions CH4)",     10,
    "FAO TIER 1", 1L,           2020L, "Cattle, dairy", "Manure management (Emissions N2O)",     1,
    "FAO TIER 1", 2L,           2020L, "Cattle, dairy", "Enteric fermentation (Emissions CH4)",  40,
    "FAO TIER 1", 2L,           2020L, "Cattle, dairy", "Manure management (Emissions CH4)",     4,
    "FAO TIER 1", 2L,           2020L, "Cattle, dairy", "Manure management (Emissions N2O)",     0.5
  )

  testthat::local_mocked_bindings(
    .read_input = function(alias, ...) {
      testthat::expect_identical(alias, "faostat-emissions-livestock")
      emi_raw
    },
    .package = "whep"
  )

  ls_out <- suppressMessages(env$.build_livestock_country_data(
    prod = prod,
    livestock_mapping = mapping,
    outputs_dir = withr::local_tempdir(),
    nex_source = nex
  ))
  testthat::expect_identical(
    names(ls_out),
    c(
      "year",
      "area_code",
      "polity_code",
      "species_group",
      "heads",
      "enteric_ch4_kt",
      "manure_ch4_kt",
      "manure_n2o_kt",
      "manure_n_mg"
    )
  )
  testthat::expect_identical(
    dplyr::arrange(ls_out, area_code)$polity_code,
    c("ARM-1991-2025", "AFG-1919-2025")
  )

  species_proxy <- dplyr::distinct(mapping, species_group, spatial_proxy)
  on_legacy <- suppressMessages(whep::build_gridded_livestock(
    ls_out,
    g$pasture,
    g$cropland_ls,
    g$legacy,
    species_proxy = species_proxy,
    years = 2020L
  ))
  on_polity <- suppressMessages(whep::build_gridded_livestock(
    ls_out,
    g$pasture,
    g$cropland_ls,
    g$polity,
    species_proxy = species_proxy,
    years = 2020L
  ))
  testthat::expect_true("area_code" %in% names(on_legacy))
  testthat::expect_true("polity_code" %in% names(on_polity))
  testthat::expect_false("area_code" %in% names(on_polity))
  testthat::expect_equal(
    dplyr::arrange(on_polity, lon, lat)$heads,
    dplyr::arrange(on_legacy, lon, lat)$heads,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    dplyr::arrange(on_polity, lon, lat)$manure_n_mg,
    dplyr::arrange(on_legacy, lon, lat)$manure_n_mg,
    tolerance = 1e-12
  )
})
