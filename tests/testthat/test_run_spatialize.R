testthat::test_that("lpjml preset disables type-aware allocation", {
  config <- getFromNamespace(".resolve_spatialize_config", "whep")(
    "lpjml",
    list()
  )
  testthat::expect_false(config$use_type_constraint)
  testthat::expect_true(config$aggregate_to_cft)
})

testthat::test_that("whep preset enables type-aware allocation", {
  config <- getFromNamespace(".resolve_spatialize_config", "whep")(
    "whep",
    list()
  )
  testthat::expect_true(config$use_type_constraint)
})

testthat::test_that("overrides take precedence over preset defaults", {
  config <- getFromNamespace(".resolve_spatialize_config", "whep")(
    "lpjml",
    list(use_type_constraint = TRUE, max_iterations = 50L)
  )
  testthat::expect_true(config$use_type_constraint)
  testthat::expect_equal(config$max_iterations, 50L)
})

testthat::test_that("unknown override keys are rejected", {
  testthat::expect_error(
    getFromNamespace(".validate_overrides", "whep")(
      list(not_a_real_flag = TRUE)
    ),
    "not_a_real_flag"
  )
})

testthat::test_that("unnamed overrides are rejected", {
  testthat::expect_error(
    getFromNamespace(".validate_overrides", "whep")(list(TRUE)),
    "named"
  )
})

testthat::test_that("lpjml default years intersect benchmark years with availability", {
  country_areas <- tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      1995L,         1L,             15L,               500,
      2000L,         1L,             15L,              1000,
      2005L,         1L,             15L,              1100,
      2010L,         1L,             15L,              1200
    )
  picked <- getFromNamespace(".resolve_years", "whep")(
    years = NULL,
    preset = "lpjml",
    country_areas = country_areas
  )
  testthat::expect_setequal(picked, c(2000L, 2010L))
})

testthat::test_that("lpjml falls back to all available years if none of the samples match", {
  country_areas <- tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2021L,         1L,             15L,               500,
      2022L,         1L,             15L,               510
    )
  picked <- getFromNamespace(".resolve_years", "whep")(
    years = NULL,
    preset = "lpjml",
    country_areas = country_areas
  )
  testthat::expect_setequal(picked, c(2021L, 2022L))
})

testthat::test_that("whep default years use all available years", {
  country_areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    1995L,         1L,             15L,               500,
    2000L,         1L,             15L,              1000,
    2005L,         1L,             15L,              1100
  )
  picked <- getFromNamespace(".resolve_years", "whep")(
    years = NULL,
    preset = "whep",
    country_areas = country_areas
  )
  testthat::expect_setequal(picked, c(1995L, 2000L, 2005L))
})

testthat::test_that("custom overrides produce a distinct default output directory", {
  fn <- getFromNamespace(".default_spatialize_out_dir", "whep")
  base <- fn("/tmp/l", "lpjml", list())
  custom <- fn("/tmp/l", "lpjml", list(use_type_constraint = TRUE))
  testthat::expect_false(base == custom)
  testthat::expect_match(custom, "_custom$")
})

testthat::test_that(".resolve_paths can run from pinned inputs without l_files_dir", {
  paths <- getFromNamespace(".resolve_paths", "whep")(
    list(),
    "whep",
    list()
  )
  testthat::expect_null(paths$l_files_dir)
  testthat::expect_null(paths$input_dir)
  testthat::expect_match(paths$out_dir, "whep_spatialize")
})

testthat::test_that("lpjml default years are the 10y benchmark sequence", {
  benchmarks <- getFromNamespace(".benchmark_years", "whep")()
  testthat::expect_setequal(
    benchmarks,
    seq(1850L, 2020L, by = 10L)
  )

  country_areas <- tibble::tibble(year = 1850L:2020L)
  picked <- getFromNamespace(".resolve_years", "whep")(
    years = NULL,
    preset = "lpjml",
    country_areas = country_areas
  )
  testthat::expect_setequal(picked, benchmarks)
})

testthat::test_that("unknown components are rejected", {
  testthat::expect_error(
    getFromNamespace(".validate_components", "whep")("soil"),
    "soil"
  )
})

testthat::test_that("empty components vector is rejected", {
  testthat::expect_error(
    getFromNamespace(".validate_components", "whep")(character()),
    "empty"
  )
})

testthat::test_that("components de-duplicate preserving known names", {
  fn <- getFromNamespace(".validate_components", "whep")
  testthat::expect_setequal(
    fn(c("landuse", "landuse", "livestock")),
    c("landuse", "livestock")
  )
})

testthat::test_that(".resolve_cft_target follows preset defaults", {
  fn <- getFromNamespace(".resolve_cft_target", "whep")
  testthat::expect_equal(fn(NULL, "whep"), "whep")
  testthat::expect_equal(fn(NULL, "lpjml"), "lpjml")
  testthat::expect_equal(fn("whep", "lpjml"), "whep")
  testthat::expect_equal(fn("lpjml", "whep"), "lpjml")
  testthat::expect_error(fn("bogus", "whep"))
})

testthat::test_that(".write_landuse_outputs aggregates by cft_target column", {
  result_crops <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
     0.25, 50.25, 2000L,              15L,         100,             0,
     0.25, 50.25, 2000L,              56L,          50,             0,
     0.25, 50.25, 2000L,             267L,          30,             0
  )
  cft_mapping <- tibble::tribble(
    ~item_prod_code, ~cft_name,             ~cft_lpjml,
                15L, "temperate_cereals",   "temperate_cereals",
                56L, "maize",               "maize",
               267L, "oil_crops_sunflower", "oil_crops_sunflower"
  )
  # Add a coffee-like row: granular 'coffee' rolls up to LPJmL 'others'
  result_crops2 <- dplyr::bind_rows(
    result_crops,
    tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2000L,
      item_prod_code = 656L,
      rainfed_ha = 10,
      irrigated_ha = 0
    )
  )
  cft_mapping2 <- dplyr::bind_rows(
    cft_mapping,
    tibble::tibble(
      item_prod_code = 656L,
      cft_name = "coffee",
      cft_lpjml = "others"
    )
  )

  fn <- getFromNamespace(".write_landuse_outputs", "whep")
  config <- list(aggregate_to_cft = TRUE)

  tmp_whep <- withr::local_tempdir()
  fn(result_crops2, cft_mapping2, tmp_whep, config, cft_target = "whep")
  whep_out <- nanoparquet::read_parquet(
    file.path(tmp_whep, "gridded_landuse.parquet")
  )
  testthat::expect_true("coffee" %in% whep_out$cft_name)

  tmp_lpjml <- withr::local_tempdir()
  fn(result_crops2, cft_mapping2, tmp_lpjml, config, cft_target = "lpjml")
  lpjml_out <- nanoparquet::read_parquet(
    file.path(tmp_lpjml, "gridded_landuse.parquet")
  )
  testthat::expect_false("coffee" %in% lpjml_out$cft_name)
  testthat::expect_true("others" %in% lpjml_out$cft_name)
})

testthat::test_that(".write_landuse_outputs aborts on a repeated cft_mapping code", {
  result_crops <- tibble::tribble(
      ~lon,  ~lat,  ~year, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
      0.25, 50.25, 2000L,              15L,         100,             0
    )
  dup_mapping <- tibble::tribble(
      ~item_prod_code, ~cft_name,             ~cft_lpjml,
                  15L, "temperate_cereals",   "temperate_cereals",
                  15L, "other_dup",           "other_dup"
    )
  fn <- getFromNamespace(".write_landuse_outputs", "whep")

  testthat::expect_error(
    fn(
      result_crops,
      dup_mapping,
      withr::local_tempdir(),
      list(aggregate_to_cft = TRUE),
      cft_target = "whep"
    ),
    class = "rlang_error"
  )
})

testthat::test_that(".write_run_metadata writes a round-trippable YAML", {
  tmp <- withr::local_tempdir()
  fn <- getFromNamespace(".write_run_metadata", "whep")
  fn(
    out_dir = tmp,
    preset = "lpjml",
    years = c(1990L, 2000L, 2010L),
    components = c("landuse", "livestock"),
    cft_target = "lpjml",
    config = list(use_type_constraint = FALSE, aggregate_to_cft = TRUE),
    overrides = list(),
    input_dir = "/irrelevant"
  )
  meta <- yaml::read_yaml(file.path(tmp, "run_metadata.yaml"))
  testthat::expect_equal(meta$preset, "lpjml")
  testthat::expect_equal(meta$cft_target, "lpjml")
  testthat::expect_setequal(meta$components, c("landuse", "livestock"))
  testthat::expect_equal(meta$years, c(1990L, 2000L, 2010L))
  testthat::expect_false(meta$config$use_type_constraint)
})

testthat::test_that(".load_landuse_inputs reads pinned inputs when input_dir is NULL", {
  pins <- list(
    "spatialize-country-areas" = tibble::tibble(
      year = 2000L,
      area_code = 1L,
      item_prod_code = 15L,
      harvested_area_ha = 100
    ),
    "spatialize-crop-patterns" = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      item_prod_code = 15L,
      harvest_fraction = 1
    ),
    "spatialize-gridded-cropland" = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2000L,
      cropland_ha = 100
    ),
    "spatialize-country-grid" = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      area_code = 1L
    ),
    "spatialize-type-cropland" = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      year = 2000L,
      cropland_type = "cropland",
      cropland_ha = 100
    ),
    "spatialize-multicropping" = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      mc_rainfed = 1,
      mc_irrigated = 1
    )
  )
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) pins[[file_alias]],
    .package = "whep"
  )
  # `country_grid` is named explicitly: the default is the polycell support,
  # which is a pin, and what this test exercises is the OTHER pins' wiring.
  inputs <- getFromNamespace(".load_landuse_inputs", "whep")(
    NULL,
    list(use_type_constraint = TRUE, country_grid = "centroid")
  )
  testthat::expect_equal(inputs$input_dir, NULL)
  testthat::expect_equal(inputs$country_grid$area_code, 1L)
  testthat::expect_equal(inputs$multicropping$mc_rainfed, 1)
  testthat::expect_s3_class(inputs$type_cropland, "tbl_df")
})

# --- Livestock-only end-to-end path ------------------------------------
.write_livestock_fixture <- function(dir) {
  livestock_data <- tibble::tribble(
    ~year, ~area_code, ~species_group, ~heads, ~enteric_ch4_kt,
    2000L, 1L, "cattle_dairy", 10000, 1.0,
    2000L, 1L, "pigs",    5000, 0.0
  )
  gridded_pasture <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~pasture_ha, ~rangeland_ha,
     0.25, 50.25, 2000L,         500,           100,
     0.75, 50.25, 2000L,         400,            80
  )
  gridded_cropland <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~cropland_ha,
     0.25, 50.25, 2000L,          300,
     0.75, 50.25, 2000L,          200
  )
  country_grid <- tibble::tribble(
    ~lon,  ~lat, ~area_code, ~cell_area_frac,
     0.25, 50.25,         1L,               1,
     0.75, 50.25,         1L,               1
  )
  nanoparquet::write_parquet(
    livestock_data,
    file.path(dir, "livestock_country_data.parquet")
  )
  nanoparquet::write_parquet(
    gridded_pasture,
    file.path(dir, "gridded_pasture.parquet")
  )
  nanoparquet::write_parquet(
    gridded_cropland,
    file.path(dir, "gridded_cropland.parquet")
  )
  nanoparquet::write_parquet(
    country_grid,
    file.path(dir, "country_grid.parquet")
  )
}

testthat::test_that(".warn_if_out_dir_occupied fires when parquet files exist", {
  tmp <- withr::local_tempdir()
  file.create(file.path(tmp, "gridded_landuse.parquet"))
  fn <- getFromNamespace(".warn_if_out_dir_occupied", "whep")
  testthat::expect_warning(fn(tmp), "already contains")
  tmp2 <- withr::local_tempdir()
  testthat::expect_silent(fn(tmp2))
})

testthat::test_that("run_spatialize(components = 'livestock') writes only livestock outputs", {
  tmp_in <- withr::local_tempdir()
  .write_livestock_fixture(tmp_in)
  tmp_out <- withr::local_tempdir()

  result <- whep::run_spatialize(
    preset = "whep",
    years = 2000L,
    components = "livestock",
    # The fixture is a centroid grid, and the default crosswalk is now the
    # polycell support pin. What this test asserts is which OUTPUTS a
    # components selection writes, so it pins the crosswalk rather than
    # depending on one being published.
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "centroid"
    ),
    paths = list(
      input_dir = tmp_in,
      out_dir = tmp_out,
      l_files_dir = tmp_in
    )
  )

  testthat::expect_equal(result$components, "livestock")
  testthat::expect_true(
    file.exists(file.path(tmp_out, "gridded_livestock_emissions.parquet"))
  )
  testthat::expect_false(
    file.exists(file.path(tmp_out, "gridded_landuse.parquet"))
  )
  testthat::expect_false(
    file.exists(file.path(tmp_out, "gridded_landuse_crops.parquet"))
  )

  meta <- yaml::read_yaml(file.path(tmp_out, "run_metadata.yaml"))
  testthat::expect_equal(meta$components, "livestock")
  testthat::expect_equal(meta$years, 2000L)
})

# --- The legacy inst/scripts runner -------------------------------------
#
# `inst/scripts/run_spatialize.R` is superseded by `run_spatialize()` but is
# still documented (docs/SPATIALIZATION.md names its outputs) and is neither
# linted (`.lintr` excludes `inst/scripts`) nor executed by any test, so the
# two hazards C8 removed from it can be reintroduced with nothing to notice.
# AM-5 risk 16 (re-attaching `country_grid` on (lon, lat), which under a
# polycell grid is many-to-many in front of a join that already declares
# "many-to-many") and risk 17 (a hand-copied compartment key drifting from
# `.compartment_id_cols()`) are therefore pinned statically. Each check carries
# a positive control, so a passing test means the pattern is absent and not
# that the pattern never matched anything.
.legacy_runner_source <- function() {
  path <- system.file("scripts", "run_spatialize.R", package = "whep")
  if (!nzchar(path)) {
    path <- testthat::test_path(
      "..",
      "..",
      "inst",
      "scripts",
      "run_spatialize.R"
    )
  }
  if (!file.exists(path)) {
    return(NULL)
  }
  paste(readLines(path, warn = FALSE), collapse = "\n")
}

testthat::test_that("the legacy runner keys on the compartment helper", {
  src <- .legacy_runner_source()
  testthat::skip_if(is.null(src), "inst/scripts/run_spatialize.R absent")

  drifted <- 'intersect(c("polycell_id", "cell_id"), names(x))'
  pattern <- 'intersect\\([[:space:]]*c\\("polycell_id"'
  testthat::expect_match(drifted, pattern)
  testthat::expect_no_match(src, pattern)
  testthat::expect_match(src, "whep:::[.]compartment_id_cols\\(")
})

testthat::test_that("the legacy runner never re-attaches the grid on lon/lat", {
  src <- .legacy_runner_source()
  testthat::skip_if(is.null(src), "inst/scripts/run_spatialize.R absent")

  reattach <- 'dplyr::inner_join(result_crops, country_grid, by = "lon")'
  pattern <- "inner_join\\(result_crops, country_grid"
  testthat::expect_match(reattach, pattern)
  testthat::expect_no_match(src, pattern)
  # The engine's own key is used directly, and the script asserts it rather
  # than silently rebuilding it from the grid.
  testthat::expect_match(
    src,
    'stopifnot\\("area_code" %in% names\\(result_crops\\)\\)'
  )
})

testthat::test_that("the legacy runner calls the engine with its real signature", {
  src <- .legacy_runner_source()
  testthat::skip_if(is.null(src), "inst/scripts/run_spatialize.R absent")

  # Until C8 the script passed `cft_mapping`/`type_cropland`/`type_mapping` as
  # bare arguments, which `build_gridded_landuse()` has not accepted since the
  # `config` list was introduced: an "unused arguments" error on the first call
  # of the run. Nothing caught it, because the script is untested.
  engine_args <- names(formals(whep::build_gridded_landuse))
  testthat::expect_true("config" %in% engine_args)
  testthat::expect_false("cft_mapping" %in% engine_args)
  stale <- "country_grid = country_grid,\n  cft_mapping = NULL"
  pattern <- "country_grid = country_grid,[[:space:]]*cft_mapping"
  testthat::expect_match(stale, pattern)
  testthat::expect_no_match(src, pattern)
  testthat::expect_match(src, "config = list\\(")
})

# --- Selecting the cell-to-polity crosswalk (whep#461) ------------------

.write_fraction_grid <- function(dir) {
  nanoparquet::write_parquet(
    tibble::tribble(
      ~lon,  ~lat, ~area_code, ~polity_frac,
      0.25, 50.25,         1L,          0.6,
      0.25, 50.25,         2L,          0.4,
      0.75, 50.25,         1L,          1.0
    ),
    file.path(dir, "cell_polity_fraction.parquet")
  )
}

testthat::test_that("the default crosswalk is the polycell support", {
  # The default moved off the centroid grid with the polycell epic: a grid
  # carrying no polity share is refused outright now, so defaulting to one
  # would make an unparameterised run abort. Asserted through the resolver
  # rather than by reading the support, which is a pin this test must not need.
  tmp <- withr::local_tempdir()
  .write_livestock_fixture(tmp)
  .write_fraction_grid(tmp)
  fn <- getFromNamespace(".load_country_grid", "whep")

  testthat::expect_equal(
    formals(fn)$source,
    NULL
  )
  # `NULL` must resolve to "polycell", which reads the SUPPORT rather than the
  # centroid parquet sitting in `tmp`. Asserted by standing a marker in front
  # of the support reader: an assertion that merely expected an error when the
  # pin was unpublished stopped testing anything the moment it was published.
  # Both support readers are marked, because the default vintage selects which
  # one runs: `year_aware` reads `read_polycell_support()` and never touches
  # `.carbon_cell_support()`. Marking only the snapshot reader let the default
  # fall through to the live pin, which is a network read the suite forbids.
  marker <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 999L,
    cell_area_ha = 1,
    land_area_ha = 1,
    cell_area_frac = 1
  )
  testthat::local_mocked_bindings(
    .carbon_cell_support = function(...) marker,
    read_polycell_support = function(...) {
      dplyr::mutate(
        marker,
        polity_code = "XXX-1800-2025",
        start_year = 1800L,
        end_year = 2025L
      )
    },
    .package = "whep"
  )

  grid <- fn(tmp, NULL)

  testthat::expect_setequal(grid$area_code, 999L)
  testthat::expect_true(rlang::has_name(grid, "cell_area_frac"))
})

testthat::test_that("country_grid = 'centroid' still loads the centroid grid", {
  tmp <- withr::local_tempdir()
  .write_livestock_fixture(tmp)
  .write_fraction_grid(tmp)
  fn <- getFromNamespace(".load_country_grid", "whep")

  grid <- fn(tmp, "centroid")

  testthat::expect_false(rlang::has_name(grid, "polity_frac"))
  testthat::expect_setequal(grid$area_code, 1L)
})

testthat::test_that("country_grid = 'fraction' loads the fractional crosswalk", {
  tmp <- withr::local_tempdir()
  .write_livestock_fixture(tmp)
  .write_fraction_grid(tmp)
  fn <- getFromNamespace(".load_country_grid", "whep")

  grid <- fn(tmp, "fraction")

  testthat::expect_true(rlang::has_name(grid, "polity_frac"))
  testthat::expect_setequal(grid$area_code, c(1L, 2L))
  testthat::expect_equal(sum(grid$polity_frac), 2)
})

testthat::test_that("an unknown country_grid source is rejected", {
  fn <- getFromNamespace(".load_country_grid", "whep")

  # `"polycell"` used to be the unknown value here; it is now one of the three
  # accepted sources and the default, so the check needs a name that is still
  # genuinely unknown or it passes vacuously.
  testthat::expect_error(fn(NULL, "not_a_crosswalk"), class = "rlang_error")
})

testthat::test_that("a fractional run does not silently read another dir", {
  # `input_dir` was asked for; falling back to WHEP_POLITY_FRACTION_PATH here
  # would mix one directory's inputs with another's.
  tmp <- withr::local_tempdir()
  .write_livestock_fixture(tmp)
  fn <- getFromNamespace(".load_country_grid", "whep")

  testthat::expect_error(
    fn(tmp, "fraction"),
    "cell_polity_fraction"
  )
})

testthat::test_that("country_grid is a recognised override and is recorded", {
  tmp_in <- withr::local_tempdir()
  .write_livestock_fixture(tmp_in)
  .write_fraction_grid(tmp_in)
  # Area 2 exists in the fractional crosswalk only, as a share of the cell
  # the centroid grid gives whole to area 1.
  nanoparquet::write_parquet(
    tibble::tribble(
      ~year, ~area_code, ~species_group, ~heads, ~enteric_ch4_kt,
      2000L,         1L,       "cattle_dairy",  10000,             1.0,
      2000L,         2L,       "cattle_dairy",   2000,             0.2
    ),
    file.path(tmp_in, "livestock_country_data.parquet")
  )
  tmp_out <- withr::local_tempdir()

  result <- whep::run_spatialize(
    preset = "whep",
    years = 2000L,
    components = "livestock",
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "fraction"
    ),
    paths = list(input_dir = tmp_in, out_dir = tmp_out)
  )

  testthat::expect_equal(result$config$country_grid, "fraction")
  meta <- yaml::read_yaml(file.path(tmp_out, "run_metadata.yaml"))
  testthat::expect_equal(meta$config$country_grid, "fraction")
  out <- nanoparquet::read_parquet(
    file.path(tmp_out, "gridded_livestock_emissions.parquet")
  )
  testthat::expect_true(2L %in% out$area_code)
  testthat::expect_equal(sum(out$heads), 12000)
})

testthat::test_that(".read_packaged_cft_mapping reuses the whep::cft_mapping package data", {
  read_packaged_cft_mapping <- getFromNamespace(
    ".read_packaged_cft_mapping",
    "whep"
  )
  testthat::expect_identical(read_packaged_cft_mapping(), whep::cft_mapping)
})

testthat::test_that("an expansion_threshold override warns, not aborts", {
  # whep#1001: the key was accepted for years without doing anything, so a
  # script passing it keeps running and is told it never had an effect.
  testthat::expect_false(
    "expansion_threshold" %in% whep:::.known_override_keys()
  )
  testthat::expect_false(
    "expansion_threshold" %in% names(whep:::.spatialize_presets()$whep)
  )
  kept <- NULL
  testthat::expect_warning(
    kept <- whep:::.drop_defunct_config_keys(
      list(expansion_threshold = 5L, max_iterations = 10L),
      "overrides"
    ),
    class = "whep_defunct_config_key"
  )
  testthat::expect_identical(kept, list(max_iterations = 10L))
  testthat::expect_silent(whep:::.validate_overrides(kept))
})


# --- grid_vintage (whep#1000 T39) -------------------------------------------

# Landuse counterpart of `.write_livestock_fixture()`: the four parquets the
# `"lpjml"` preset reads with `use_type_constraint = FALSE`. Item 15 is
# `cft_mapping`'s wheat, so the CFT aggregation has something to group on.
.write_landuse_fixture <- function(dir) {
  nanoparquet::write_parquet(
    tibble::tribble(
      ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
      2000L,         1L,             15L,                400
    ),
    file.path(dir, "country_areas.parquet")
  )
  nanoparquet::write_parquet(
    tibble::tribble(
      ~lon,  ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 50.25,             15L,               0.6,
      0.75, 50.25,             15L,               0.4
    ),
    file.path(dir, "crop_patterns.parquet")
  )
  nanoparquet::write_parquet(
    tibble::tribble(
      ~lon,  ~lat,  ~year, ~cropland_ha,
      0.25, 50.25, 2000L,           600,
      0.75, 50.25, 2000L,           500
    ),
    file.path(dir, "gridded_cropland.parquet")
  )
  nanoparquet::write_parquet(
    tibble::tribble(
      ~lon,  ~lat, ~area_code, ~cell_area_frac,
      0.25, 50.25,         1L,               1,
      0.75, 50.25,         1L,               1
    ),
    file.path(dir, "country_grid.parquet")
  )
}


testthat::test_that("the loader forwards grid_vintage to the reader", {
  # What the loader passes on is the difference between two geographies, so it
  # is captured rather than inferred. The default it resolves is the 2015
  # snapshot, held there by `.grid_vintages()`; T39's own measurement is what
  # keeps it there, and this is the assertion that would catch a silent flip.
  seen <- NULL
  testthat::local_mocked_bindings(
    read_level_country_grid = function(level = 0L, grid_vintage = NULL, ...) {
      seen <<- list(level = level, grid_vintage = grid_vintage)
      tibble::tibble(
        lon = 0.25,
        lat = 50.25,
        area_code = 1L,
        cell_area_frac = 1
      )
    },
    .package = "whep"
  )
  fn <- getFromNamespace(".load_country_grid", "whep")

  fn(NULL, "polycell")
  testthat::expect_identical(seen$grid_vintage, "year_aware")

  fn(NULL, "polycell", 0L, "snapshot_2015")
  testthat::expect_identical(seen$grid_vintage, "snapshot_2015")
})


testthat::test_that("the loader refuses an unknown grid_vintage", {
  fn <- getFromNamespace(".load_country_grid", "whep")
  testthat::expect_error(
    fn(NULL, "polycell", 0L, "2015"),
    class = "rlang_error"
  )
})


testthat::test_that("a static crosswalk says the vintage is not read", {
  tmp <- withr::local_tempdir()
  .write_livestock_fixture(tmp)
  .write_fraction_grid(tmp)
  fn <- getFromNamespace(".load_country_grid", "whep")

  testthat::expect_message(
    grid <- fn(tmp, "centroid", 0L, "year_aware"),
    "carries no validity interval"
  )
  testthat::expect_setequal(grid$area_code, 1L)
  testthat::expect_identical(
    whep:::.grid_vintage_method("centroid", "year_aware"),
    "static_crosswalk"
  )
  testthat::expect_identical(
    whep:::.grid_vintage_method("polycell", "snapshot_2015"),
    "snapshot_2015"
  )
  # A granted depth never reads the key, so what is RECORDED is what the grid
  # actually is, not what the config asked for.
  testthat::expect_identical(
    whep:::.grid_vintage_method("polycell", "snapshot_2015", 1L),
    "year_aware"
  )
})


testthat::test_that("grid_vintage is recorded in metadata and in the rows", {
  tmp_in <- withr::local_tempdir()
  .write_livestock_fixture(tmp_in)
  .write_fraction_grid(tmp_in)
  tmp_out <- withr::local_tempdir()

  result <- whep::run_spatialize(
    preset = "whep",
    years = 2000L,
    components = "livestock",
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "fraction",
      grid_vintage = "year_aware"
    ),
    paths = list(input_dir = tmp_in, out_dir = tmp_out)
  )

  testthat::expect_identical(result$config$grid_vintage, "year_aware")
  meta <- yaml::read_yaml(file.path(tmp_out, "run_metadata.yaml"))
  testthat::expect_identical(meta$config$grid_vintage, "year_aware")
  # The crosswalk carries no vintage, so the RESOLVED method is neither of
  # the two support vintages and the metadata says so beside the request.
  testthat::expect_identical(meta$method_grid_vintage, "static_crosswalk")
  out <- nanoparquet::read_parquet(
    file.path(tmp_out, "gridded_livestock_emissions.parquet")
  )
  testthat::expect_identical(
    unique(out$method_grid_vintage),
    "static_crosswalk"
  )
})


testthat::test_that("run_spatialize refuses an unknown grid_vintage", {
  tmp_in <- withr::local_tempdir()
  .write_livestock_fixture(tmp_in)
  testthat::expect_error(
    whep::run_spatialize(
      preset = "whep",
      years = 2000L,
      components = "livestock",
      overrides = list(
        geographic_key = "reporting_area",
        country_grid = "centroid",
        grid_vintage = "2015"
      ),
      paths = list(input_dir = tmp_in, out_dir = withr::local_tempdir())
    ),
    class = "rlang_error"
  )
})


testthat::test_that("both crop outputs carry method_grid_vintage", {
  # The CFT aggregation groups on a fixed column set, so a provenance column
  # added before it is dropped unless it is stamped on both writes.
  tmp_in <- withr::local_tempdir()
  .write_landuse_fixture(tmp_in)
  tmp_out <- withr::local_tempdir()

  whep::run_spatialize(
    preset = "lpjml",
    years = 2000L,
    components = "landuse",
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "centroid"
    ),
    paths = list(input_dir = tmp_in, out_dir = tmp_out)
  )

  crops <- nanoparquet::read_parquet(
    file.path(tmp_out, "gridded_landuse_crops.parquet")
  )
  cft <- nanoparquet::read_parquet(
    file.path(tmp_out, "gridded_landuse.parquet")
  )
  testthat::expect_identical(
    unique(crops$method_grid_vintage),
    "static_crosswalk"
  )
  testthat::expect_identical(
    unique(cft$method_grid_vintage),
    "static_crosswalk"
  )
})


# The hold-out this gate accepts is the hold-out `resolve_admin_shares()`
# reads. The gate once took any non-empty name, so `list(USA = 1961:1989)`
# -- the form the roxygen and this abort's own example used to show -- was
# recorded in `run_metadata.yaml` and then refused by the only consumer
# there is, with class `whep_error_admin_exclude`.

testthat::test_that("an ISO3-keyed constraint_exclude is refused", {
  check <- getFromNamespace(".check_constraint_exclude", "whep")

  err <- testthat::expect_error(
    check(list(USA = 1961:1989)),
    class = "whep_error_admin_exclude"
  )
  testthat::expect_match(conditionMessage(err), "area_code")
  testthat::expect_match(conditionMessage(err), "USA")
})


testthat::test_that("an area_code-keyed hold-out is what both ends take", {
  check <- getFromNamespace(".check_constraint_exclude", "whep")
  exclude <- check(list("840" = c(1989, 1961:1989)))

  testthat::expect_identical(exclude, list("840" = 1961:1989))
  # The same value, through the consumer the gate defers to.
  parse_exclude <- getFromNamespace(".parse_exclude_years", "whep")
  rows <- parse_exclude(exclude)
  testthat::expect_identical(unique(rows$area_code), 840L)
  testthat::expect_identical(sort(rows$year), 1961:1989)
})


# --- The granted-depth wiring (whep#1000 T40) -------------------------------
#
# Every test below fails on the code as it stood before T40, where
# `overrides$level` was validated, written into `run_metadata.yaml`, and then
# read by nothing: `build_allocation_layer()`, `resolve_admin_shares()`,
# `allocate_level_crops()`, `reconcile_admin_allocation()` and `seam_gate()`
# had no call site anywhere in `R/`, `inst/` or `validation/` outside their own
# tests, so a `level = 1L` run allocated FAOSTAT national totals on the level-0
# pattern and ignored every subnational row.

# Two Japanese prefectures, one cell each, in the shape
# `read_polycell_support()` returns. `area_code` is carried explicitly because
# `polity_area_crosswalk` has no row for a prefecture: without it the level-0
# half of the allocation layer would lose the container entirely.
# Already in the replacement shape (the prefectures stand instead of Japan),
# so the depth runs below mock the subnational pin as empty: nothing is
# swapped, and no test reads that pin from the board.
.rs_depth_support <- function() {
  tibble::tribble(
    ~polycell_id, ~cell_id, ~lon,   ~lat,  ~polity_code,
    "AICHI@1",          1L, 137.25, 35.25, "JPN-23-1871-2025",
    "GIFU@2",           2L, 137.75, 35.25, "JPN-21-1871-2025"
  ) |>
    dplyr::mutate(
      area_code = 110L,
      start_year = 1952L,
      end_year = 2025L,
      cell_area_ha = c(3000, 4000),
      land_area_ha = c(3000, 4000)
    )
}


# One item, one year, two prefectures reporting 300 and 700 ha. The pin ships
# `value` and no `share`, which is what every value-shipping family does.
.rs_depth_shares <- function() {
  tibble::tibble(
    area_code = 110L,
    level_polity_code = NA_character_,
    level = 1L,
    item_prod_code = 15L,
    indicator_used = "area_harvested",
    year = 2000L,
    value = c(300, 700),
    share = NA_real_,
    source = "admin-stats-japan",
    tier = 2L,
    grain = "admin1",
    concept_break = FALSE,
    nuts_version = NA_character_,
    source_native_id = c("JPN-AICHI", "JPN-GIFU"),
    source_native_name = c("Aichi", "Gifu"),
    source_id = "admin-stats-japan",
    source_version = NA_character_,
    recorded_at = "2026-01-01T00:00:00Z",
    treatment_year = "observed",
    value_flag = NA_character_
  )
}


# The alias route for the two prefectures the fixture carries. It used to be
# the identity `paste0(source_native_unit_id, "-1871-2025")`; whep-polities
# d45990a3 recoded the prefectures to their ISO 3166-2 numbers (`JPN-AICHI`
# is `JPN-23-1871-2025`), so it is a lookup now (#1306). Stubbed rather than
# read, so the suite does not depend on the published alias rows.
.rs_stub_resolve_units <- function(x, code_system, year_col = "year", ...) {
  prefectures <- c(
    "JPN-AICHI" = "JPN-23-1871-2025",
    "JPN-GIFU" = "JPN-21-1871-2025"
  )
  rows <- dplyr::mutate(
    x,
    alias_source = as.character(code_system),
    level_polity_code = unname(prefectures[x$source_native_unit_id])
  )
  list(
    rows = rows,
    diagnostics = tibble::tibble(
      source = unique(rows$source),
      alias_source = unique(rows$alias_source),
      n_rows = nrow(rows),
      n_unresolved = 0L,
      example_ids = NA_character_
    )
  )
}


.rs_write_depth_inputs <- function(dir) {
  nanoparquet::write_parquet(
    tibble::tibble(
      year = 2000L,
      area_code = 110L,
      item_prod_code = 15L,
      harvested_area_ha = 1000
    ),
    file.path(dir, "country_areas.parquet")
  )
  nanoparquet::write_parquet(
    tibble::tibble(
      lon = c(137.25, 137.75),
      lat = 35.25,
      item_prod_code = 15L,
      harvest_fraction = c(0.5, 0.5)
    ),
    file.path(dir, "crop_patterns.parquet")
  )
  nanoparquet::write_parquet(
    tibble::tibble(
      lon = c(137.25, 137.75),
      lat = 35.25,
      year = 2000L,
      cropland_ha = c(5000, 5000)
    ),
    file.path(dir, "gridded_cropland.parquet")
  )
}


.rs_local_depth_mocks <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) .rs_depth_support(),
    .read_subnational_support = function(...) .rs_depth_support()[0L, ],
    read_admin_shares = function(...) {
      list(
        shares = .rs_depth_shares(),
        excluded = tibble::tibble(
          source = character(),
          reason = character(),
          detail = character()
        ),
        not_shipped = character()
      )
    },
    resolve_admin_units = .rs_stub_resolve_units,
    .package = "whep",
    .env = env
  )
}


testthat::test_that("a depth run allocates on admin shares, not the pattern", {
  # THE TEST THE MISSING CALL SITE FAILED. Two prefectures reporting 300 and
  # 700 ha of a 1,000 ha national total, over two cells whose gridded pattern
  # is an even 50/50 split. A run that ignored the admin rows would put 500 ha
  # in each cell and still conserve the national total, which is why the
  # conservation check alone cannot see the defect.
  .rs_local_depth_mocks()
  tmp_in <- withr::local_tempdir()
  tmp_out <- withr::local_tempdir()
  .rs_write_depth_inputs(tmp_in)

  res <- suppressWarnings(suppressMessages(whep::run_spatialize(
    preset = "lpjml",
    years = 2000L,
    components = "landuse",
    overrides = list(
      geographic_key = "reporting_area",
      level = 1L,
      output_level = 1L,
      granted_containers = 110L
    ),
    paths = list(input_dir = tmp_in, out_dir = tmp_out)
  )))

  crops <- tibble::as_tibble(nanoparquet::read_parquet(
    file.path(tmp_out, "gridded_landuse_crops.parquet")
  ))
  testthat::expect_setequal(
    crops$level_polity_code,
    c("JPN-23-1871-2025", "JPN-21-1871-2025")
  )
  placed <- crops |>
    dplyr::summarise(
      ha = sum(rainfed_ha + irrigated_ha),
      .by = "level_polity_code"
    ) |>
    dplyr::arrange(level_polity_code)
  # Gifu (`JPN-21`) sorts before Aichi (`JPN-23`).
  testthat::expect_equal(placed$ha, c(700, 300))
  testthat::expect_equal(sum(placed$ha), 1000)
  testthat::expect_identical(unique(crops$method_grid_vintage), "year_aware")

  targets <- utils::read.csv(file.path(tmp_out, "admin_targets.csv"))
  testthat::expect_identical(
    unique(targets$method_crop_alloc),
    "admin_area_shares"
  )
  testthat::expect_equal(sort(targets$share), c(0.3, 0.7))
})


testthat::test_that("a depth run records what actually constrained it", {
  .rs_local_depth_mocks()
  tmp_in <- withr::local_tempdir()
  tmp_out <- withr::local_tempdir()
  .rs_write_depth_inputs(tmp_in)

  suppressWarnings(suppressMessages(whep::run_spatialize(
    preset = "lpjml",
    years = 2000L,
    components = "landuse",
    overrides = list(
      geographic_key = "reporting_area",
      level = 1L,
      granted_containers = 110L
    ),
    paths = list(input_dir = tmp_in, out_dir = tmp_out)
  )))

  meta <- yaml::read_yaml(file.path(tmp_out, "run_metadata.yaml"))
  testthat::expect_identical(meta$config$granted_containers, 110L)
  testthat::expect_identical(meta$config$double_claim, "co_presence")
  testthat::expect_identical(meta$admin_constraint$n_shares_resolved, 2L)
  testthat::expect_identical(meta$admin_constraint$n_units_constrained, 2L)
  # The family ships values and no share, so the gate's series was normalised
  # from them -- which makes tier A's share-against-value identity vacuous,
  # and the run says so rather than reporting a pass it did not earn.
  testthat::expect_identical(
    meta$admin_constraint$method_admin_share$value_normalised,
    2L
  )
  testthat::expect_identical(
    meta$admin_constraint$method_crop_alloc$admin_area_shares,
    2L
  )

  # Every diagnostic the run promised is on disk, with its header at least.
  for (nm in unlist(whep:::.admin_run_files())) {
    testthat::expect_true(file.exists(file.path(tmp_out, nm)), info = nm)
  }
  coverage <- utils::read.csv(file.path(tmp_out, "admin_coverage.csv"))
  testthat::expect_identical(
    names(coverage),
    names(whep::admin_coverage_prototype())
  )
  testthat::expect_equal(nrow(coverage), 1L)
})


testthat::test_that("a level-0 run says it had no admin constraint", {
  tmp_in <- withr::local_tempdir()
  tmp_out <- withr::local_tempdir()
  .rs_write_depth_inputs(tmp_in)
  nanoparquet::write_parquet(
    tibble::tibble(
      lon = c(137.25, 137.75),
      lat = 35.25,
      area_code = 110L,
      cell_area_frac = 1
    ),
    file.path(tmp_in, "country_grid.parquet")
  )
  suppressWarnings(suppressMessages(whep::run_spatialize(
    preset = "lpjml",
    years = 2000L,
    components = "landuse",
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "centroid"
    ),
    paths = list(input_dir = tmp_in, out_dir = tmp_out)
  )))
  meta <- yaml::read_yaml(file.path(tmp_out, "run_metadata.yaml"))
  testthat::expect_identical(meta$admin_constraint, "none")
  testthat::expect_false(
    file.exists(file.path(tmp_out, "admin_targets.csv"))
  )
})


testthat::test_that("a depth needs containers, and level 0 refuses them", {
  testthat::expect_error(
    whep::run_spatialize(
      preset = "lpjml",
      overrides = list(geographic_key = "reporting_area", level = 1L)
    ),
    "grants a depth to no container"
  )
  testthat::expect_error(
    whep::run_spatialize(
      preset = "lpjml",
      overrides = list(
        geographic_key = "reporting_area",
        granted_containers = 110L
      )
    ),
    "level = 0"
  )
})


testthat::test_that("an unregistered admin-shares pin aborts a depth run", {
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) .rs_depth_support(),
    .read_subnational_support = function(...) .rs_depth_support()[0L, ],
    read_admin_shares = function(...) {
      list(
        shares = whep::admin_shares_prototype(),
        excluded = tibble::tibble(),
        not_shipped = "admin-shares"
      )
    },
    .package = "whep"
  )
  tmp_in <- withr::local_tempdir()
  tmp_out <- withr::local_tempdir()
  .rs_write_depth_inputs(tmp_in)
  testthat::expect_error(
    suppressWarnings(suppressMessages(whep::run_spatialize(
      preset = "lpjml",
      years = 2000L,
      components = "landuse",
      overrides = list(
        geographic_key = "reporting_area",
        level = 1L,
        granted_containers = 110L
      ),
      paths = list(input_dir = tmp_in, out_dir = tmp_out)
    ))),
    class = "whep_run_no_admin_shares"
  )
})


testthat::test_that("a granted container with no admin row aborts", {
  fn <- getFromNamespace(".admin_scope_containers", "whep")
  testthat::expect_error(
    fn(.rs_depth_shares(), c(110L, 724L)),
    class = "whep_run_admin_container_absent"
  )
  kept <- suppressMessages(fn(.rs_depth_shares(), 110L))
  testthat::expect_equal(nrow(kept), 2L)
})


testthat::test_that("shares that resolve to no polity abort the constraint", {
  testthat::local_mocked_bindings(
    resolve_admin_units = function(x, code_system, ...) {
      list(
        rows = dplyr::mutate(
          x,
          alias_source = "whep-lab-japan",
          level_polity_code = NA_character_
        ),
        diagnostics = tibble::tibble()
      )
    },
    .package = "whep"
  )
  fn <- getFromNamespace(".admin_resolve_units", "whep")
  testthat::expect_error(
    fn(.rs_depth_shares()),
    class = "whep_run_admin_unresolved"
  )
})


testthat::test_that("the unit resolver is handed the readers' column name", {
  # The contract calls the identifier `source_native_id`;
  # `resolve_admin_units()` reads `source_native_unit_id`. Handing the rows
  # over unrenamed aborts on
  # the missing column, so the rename is pinned rather than assumed.
  seen <- NULL
  testthat::local_mocked_bindings(
    resolve_admin_units = function(x, code_system, ...) {
      seen <<- list(cols = names(x), system = code_system)
      .rs_stub_resolve_units(x, code_system, ...)
    },
    .package = "whep"
  )
  fn <- getFromNamespace(".admin_resolve_units", "whep")
  out <- fn(.rs_depth_shares())
  testthat::expect_true("source_native_unit_id" %in% seen$cols)
  testthat::expect_identical(unique(seen$system), "whep-lab-japan")
  testthat::expect_true("source_native_id" %in% names(out$shares))
  testthat::expect_false("alias_source" %in% names(out$shares))
})


testthat::test_that("every admin source names one code system", {
  fn <- getFromNamespace(".admin_code_systems_for", "whep")
  testthat::expect_identical(
    fn(c(
      "admin-stats-japan",
      "USDA_NASS",
      "IBGE_PAM",
      "JRC_subnational_crops"
    )),
    c("whep-lab-japan", "usda-nass-fips", "ibge-uf", "jrc-nuts")
  )
  # Read off the registry, so a family added there cannot go missing here.
  families <- getFromNamespace(".admin_family_aliases", "whep")()
  testthat::expect_identical(
    fn(families),
    paste0("whep-lab-", sub("^admin-stats-", "", families))
  )
  testthat::expect_error(
    fn("Eurostat_apro_cpshr_2099"),
    class = "whep_run_admin_code_system"
  )
})


testthat::test_that("a constraint meeting no layer unit aborts", {
  fn <- getFromNamespace(".admin_check_layer_units", "whep")
  shares <- tibble::tibble(level_polity_code = c("A-1", "A-2"))
  testthat::expect_error(
    fn(shares, tibble::tibble(level_polity_code = c("B-1", "B-2"))),
    class = "whep_run_admin_layer_mismatch"
  )
  testthat::expect_silent(suppressMessages(
    fn(shares, tibble::tibble(level_polity_code = "A-2"))
  ))
})


testthat::test_that("a value-shipping family's share is the group's own", {
  fn <- getFromNamespace(".admin_gate_shares", "whep")
  out <- fn(dplyr::mutate(.rs_depth_shares(), treatment = "observed"))
  testthat::expect_identical(unique(out$share_basis), "value_normalised")
  testthat::expect_equal(out$share, c(0.3, 0.7))
  testthat::expect_equal(sum(out$share), 1)

  # A family that ships its own share keeps it untouched.
  reported <- .rs_depth_shares() |>
    dplyr::mutate(share = c(0.25, 0.75), treatment = "observed")
  kept <- fn(reported)
  testthat::expect_identical(unique(kept$share_basis), "reported")
  testthat::expect_equal(kept$share, c(0.25, 0.75))

  # Neither a share nor a usable value is not silently a zero share.
  none <- .rs_depth_shares() |>
    dplyr::mutate(value = NA_real_, treatment = "observed")
  testthat::expect_identical(unique(fn(none)$share_basis), "unavailable")
})


testthat::test_that("a vacuous tier-A identity is said out loud", {
  fn <- getFromNamespace(".warn_gate_identity_vacuous", "whep")
  gate <- getFromNamespace(".admin_gate_shares", "whep")
  testthat::expect_warning(
    fn(gate(dplyr::mutate(.rs_depth_shares(), treatment = "observed"))),
    "holds by construction"
  )
  reported <- .rs_depth_shares() |>
    dplyr::mutate(share = c(0.25, 0.75), treatment = "observed")
  testthat::expect_silent(fn(gate(reported)))
})

testthat::test_that("admin gate share helpers work natively on pure polity_code", {
  gate <- getFromNamespace(".admin_gate_shares", "whep")
  check_key <- getFromNamespace(".admin_check_gate_key", "whep")
  legacy <- dplyr::mutate(.rs_depth_shares(), treatment = "observed")
  native <- legacy |>
    dplyr::mutate(
      polity_code = "JPN-1952-2025",
      level_polity_code = c("JPN-23-1871-2025", "JPN-21-1871-2025")
    ) |>
    dplyr::select(-"area_code")

  out_legacy <- gate(legacy)
  out_native <- gate(native)
  testthat::expect_false("area_code" %in% names(out_native))
  testthat::expect_equal(out_native$share, out_legacy$share)
  testthat::expect_identical(out_native$share_basis, out_legacy$share_basis)
  testthat::expect_silent(check_key(out_native))
  testthat::expect_error(
    check_key(dplyr::bind_rows(out_native, out_native[1, ])),
    "repeat"
  )
})

testthat::test_that(".read_polycell_country_grid succeeds on polity-only polycell_support (whep#1811)", {
  poly_support <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
    0.25, 40.25, "ESP-1800-2025", 1800L,       2025L,     3000,          2400
  )
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) poly_support,
    .package = "whep"
  )
  grid <- suppressMessages(whep:::.read_polycell_country_grid())
  testthat::expect_true("polity_code" %in% names(grid))
  testthat::expect_false("area_code" %in% names(grid))
  testthat::expect_identical(grid$polity_code, "ESP-1800-2025")
  testthat::expect_equal(grid$cell_area_frac, 1, tolerance = 1e-12)
})


testthat::test_that(".admin_gate_shares fast path covers all three bases, empty input, and restricted access", {
  shares <- whep::whep_carry_access(
    tibble::tribble(
      ~polity_code,    ~level, ~item_prod_code, ~level_polity_code, ~year, ~share,  ~value,  ~data_access,
      "JPN-1952-2025", 1L,     15L,             "JPN-01",           2000L, 0.4,     40,      "restricted",
      "JPN-1952-2025", 1L,     15L,             "JPN-02",           2000L, 0.6,     60,      "restricted",
      "JPN-1952-2025", 1L,     27L,             "JPN-01",           2000L, NA_real_, 30,     "restricted",
      "JPN-1952-2025", 1L,     27L,             "JPN-02",           2000L, NA_real_, 70,     "restricted",
      "JPN-1952-2025", 1L,     44L,             "JPN-01",           2000L, NA_real_, NA_real_, "restricted",
      "JPN-1952-2025", 1L,     44L,             "JPN-02",           2000L, NA_real_, 50,     "restricted"
    )
  )
  out <- whep:::.admin_gate_shares(shares)
  testthat::expect_identical(
    out$share_basis,
    c(
      "reported",
      "reported",
      "value_normalised",
      "value_normalised",
      "unavailable",
      "unavailable"
    )
  )
  testthat::expect_equal(
    out$share,
    c(0.4, 0.6, 0.3, 0.7, NA_real_, NA_real_),
    tolerance = 1e-12
  )
  testthat::expect_identical(whep::whep_data_access(out), "restricted")

  empty_out <- whep:::.admin_gate_shares(shares[0L, ])
  testthat::expect_identical(nrow(empty_out), 0L)
  testthat::expect_true("share_basis" %in% names(empty_out))
  testthat::expect_identical(whep::whep_data_access(empty_out), "restricted")

  # .admin_check_gate_key reports exact extra duplicate count (3 copies -> 2)
  tripled <- dplyr::bind_rows(shares[1L, ], shares[1L, ], shares[1L, ])
  testthat::expect_error(
    whep:::.admin_check_gate_key(tripled),
    "repeat 2 unit-year"
  )
})

# --- Expanded offline branch, invariant & error coverage ---------------------

testthat::test_that("path validation and resolution cover error and default branches", {
  val_paths <- whep:::.validate_paths
  res_paths <- whep:::.resolve_paths

  testthat::expect_silent(val_paths(list()))
  testthat::expect_silent(val_paths(list(out_dir = "/tmp")))
  testthat::expect_error(val_paths(list("/tmp")), "fully named")
  testthat::expect_error(
    val_paths(list(out_dir = "/tmp", "/extra")),
    "fully named"
  )
  testthat::expect_error(
    val_paths(list(bogus_path = "/tmp")),
    "bogus_path"
  )

  # Non-existent l_files_dir aborts
  missing_dir <- file.path(withr::local_tempdir(), "does_not_exist")
  testthat::expect_error(
    res_paths(list(l_files_dir = missing_dir), "whep", list()),
    "existing directory"
  )

  # Existing l_files_dir derives input_dir and preset out_dir (and _custom)
  root <- withr::local_tempdir()
  r_base <- res_paths(list(l_files_dir = root), "lpjml", list())
  testthat::expect_identical(
    r_base$input_dir,
    file.path(root, "whep", "inputs")
  )
  testthat::expect_identical(
    r_base$out_dir,
    file.path(root, "whep", "spatialize", "lpjml")
  )

  r_custom <- res_paths(
    list(l_files_dir = root),
    "lpjml",
    list(max_iterations = 10L)
  )
  testthat::expect_match(r_custom$out_dir, "lpjml_custom$")

  # Pin-backed out_dir appends _custom when overrides are supplied
  pin_base <- res_paths(list(), "whep", list())
  pin_custom <- res_paths(list(), "whep", list(max_iterations = 10L))
  testthat::expect_false(identical(pin_base$out_dir, pin_custom$out_dir))
  testthat::expect_match(pin_custom$out_dir, "whep_custom$")

  # Occupied directory warning truncates list beyond 4 parquet files
  occ <- withr::local_tempdir()
  for (i in seq_len(5L)) {
    file.create(file.path(occ, paste0("f", i, ".parquet")))
  }
  testthat::expect_warning(
    whep:::.warn_if_out_dir_occupied(occ),
    "\\(\\.\\.\\.\\)"
  )
})

testthat::test_that("level, constraint_exclude, and override config validation aborts cleanly", {
  val_cfg <- whep:::.validate_level_config
  base_cfg <- whep:::.resolve_spatialize_config(
    "lpjml",
    list(geographic_key = "reporting_area")
  )

  # output_level > level aborts
  bad_out <- utils::modifyList(
    base_cfg,
    list(level = 1L, output_level = 2L, granted_containers = 110L)
  )
  testthat::expect_error(val_cfg(bad_out, "landuse"), "finer than")

  # Non-integer level aborts
  bad_lvl <- utils::modifyList(base_cfg, list(level = 1.5))
  testthat::expect_error(val_cfg(bad_lvl, "landuse"), class = "rlang_error")

  # Unknown geographic_key, double_claim, livestock_proxy, glw variant, expansion_mode
  testthat::expect_error(
    val_cfg(
      utils::modifyList(base_cfg, list(geographic_key = "bad")),
      "landuse"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    val_cfg(
      utils::modifyList(base_cfg, list(double_claim = "allow_all")),
      "landuse"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    val_cfg(
      utils::modifyList(base_cfg, list(livestock_proxy = "census")),
      "livestock"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    val_cfg(
      utils::modifyList(base_cfg, list(livestock_glw_variant = "XX")),
      "livestock"
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    val_cfg(
      utils::modifyList(base_cfg, list(expansion_mode = "bogus")),
      "landuse"
    ),
    class = "rlang_error"
  )

  # Empty / NULL constraint_exclude stays a recorded NULL key in config
  ok_cfg <- val_cfg(
    utils::modifyList(base_cfg, list(constraint_exclude = list())),
    "landuse"
  )
  testthat::expect_true("constraint_exclude" %in% names(ok_cfg))
  testthat::expect_null(ok_cfg$constraint_exclude)
  testthat::expect_true("granted_containers" %in% names(ok_cfg))
  testthat::expect_null(ok_cfg$granted_containers)

  # Invalid constraint_exclude shapes abort
  check_ex <- whep:::.check_constraint_exclude
  testthat::expect_error(check_ex(list(1961:1965)), "fully named")
  testthat::expect_error(check_ex(list("840" = numeric())), "fully named")
  testthat::expect_error(check_ex(list("840" = "1961")), "fully named")
  testthat::expect_error(
    check_ex(list("840" = c(1961L, NA_integer_))),
    "fully named"
  )
  testthat::expect_error(check_ex(c("840" = 1961L)), "fully named")

  # Level > 0 with livestock warns that livestock stays at grid grain
  lv_cfg <- utils::modifyList(
    base_cfg,
    list(level = 1L, granted_containers = 110L)
  )
  testthat::expect_warning(
    val_cfg(lv_cfg, "livestock"),
    "Two-level livestock allocation"
  )

  # Static crosswalks refuse level > 0
  testthat::expect_error(
    suppressMessages(whep:::.load_country_grid(NULL, "centroid", level = 1L)),
    "carries no containment depth"
  )
  testthat::expect_error(
    suppressMessages(whep:::.load_country_grid(NULL, "fraction", level = 1L)),
    "carries no containment depth"
  )
})

testthat::test_that("spatial input readers, polity support loader, and livestock loader handle all arms", {
  tmp_in <- withr::local_tempdir()
  read_in <- whep:::.read_spatial_input

  # Missing file in input_dir: required aborts, optional returns NULL
  testthat::expect_error(
    read_in(tmp_in, "missing.parquet", "alias-x", required = TRUE),
    "missing\\.parquet"
  )
  testthat::expect_null(
    read_in(tmp_in, "missing.parquet", "alias-x", required = FALSE)
  )

  # Pin read failure: required aborts naming alias, optional returns NULL
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      cli::cli_abort("offline stub failure for {file_alias}")
    },
    .package = "whep"
  )
  testthat::expect_error(
    read_in(
      NULL,
      "missing.parquet",
      "spatialize-crop-patterns",
      required = TRUE
    ),
    "spatialize-crop-patterns"
  )
  testthat::expect_null(
    read_in(
      NULL,
      "missing.parquet",
      "spatialize-multicropping",
      required = FALSE
    )
  )

  # .load_polity_support reads support only for polycell + level 0 + year_aware
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  marker <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025"
  )
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) {
      calls$n <- calls$n + 1L
      marker
    },
    .package = "whep"
  )
  load_sup <- whep:::.load_polity_support
  testthat::expect_identical(
    load_sup(list(
      country_grid = "polycell",
      level = 0L,
      grid_vintage = "year_aware"
    )),
    marker
  )
  testthat::expect_identical(calls$n, 1L)
  testthat::expect_null(
    load_sup(list(
      country_grid = "polycell",
      level = 0L,
      grid_vintage = "snapshot_2015"
    ))
  )
  testthat::expect_null(
    load_sup(list(
      country_grid = "polycell",
      level = 1L,
      grid_vintage = "year_aware"
    ))
  )
  testthat::expect_null(
    load_sup(list(
      country_grid = "centroid",
      level = 0L,
      grid_vintage = "year_aware"
    ))
  )
  testthat::expect_identical(calls$n, 1L)

  # .load_country_grid(NULL, "fraction") delegates polity_fraction_path = NULL
  frac_seen <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    build_cell_polity = function(polity_fraction_path = NULL, ...) {
      frac_seen$path <- polity_fraction_path
      tibble::tribble(
        ~lon, ~lat,  ~area_code, ~polity_frac,
        0.25, 50.25, 1L,         1.0
      )
    },
    .package = "whep"
  )
  frac_grid <- suppressMessages(whep:::.load_country_grid(NULL, "fraction"))
  testthat::expect_null(frac_seen$path)
  testthat::expect_identical(frac_grid$area_code, 1L)

  # .load_livestock_inputs respects skip_country_grid, skip_polity_support, optional manure_pattern
  .write_livestock_fixture(tmp_in)
  ls_skip <- whep:::.load_livestock_inputs(
    tmp_in,
    list(skip_country_grid = TRUE, skip_polity_support = TRUE)
  )
  testthat::expect_null(ls_skip$country_grid)
  testthat::expect_null(ls_skip$polity_support)
  testthat::expect_null(ls_skip$manure_pattern)
  testthat::expect_null(ls_skip$glw_density)
  testthat::expect_s3_class(ls_skip$species_proxy, "tbl_df")

  nanoparquet::write_parquet(
    tibble::tibble(lon = 0.25, lat = 50.25, manure_intensity = 1.5),
    file.path(tmp_in, "manure_pattern.parquet")
  )
  ls_man <- whep:::.load_livestock_inputs(
    tmp_in,
    list(skip_country_grid = TRUE, skip_polity_support = TRUE)
  )
  testthat::expect_equal(ls_man$manure_pattern$manure_intensity, 1.5)
})

testthat::test_that("run_spatialize runs combined components, aggregate_to_cft = FALSE, type constraint, and expansion", {
  tmp_in <- withr::local_tempdir()
  .write_landuse_fixture(tmp_in)
  .write_livestock_fixture(tmp_in)
  # Add type_cropland and multicropping for preset = "whep" (use_type_constraint = TRUE)
  nanoparquet::write_parquet(
    tibble::tribble(
      ~lon, ~lat,  ~year, ~luh2_type, ~type_ha, ~type_irrig_ha,
      0.25, 50.25, 2000L, "c3ann",    600,      0,
      0.75, 50.25, 2000L, "c3ann",    500,      0
    ),
    file.path(tmp_in, "type_cropland.parquet")
  )
  nanoparquet::write_parquet(
    tibble::tribble(
      ~lon, ~lat,  ~mc_rainfed, ~mc_irrigated,
      0.25, 50.25, 1.0,         1.0,
      0.75, 50.25, 1.0,         1.0
    ),
    file.path(tmp_in, "multicropping.parquet")
  )

  # 1. Combined landuse + livestock with preset = "whep" and years = NULL
  out_both <- withr::local_tempdir()
  res_both <- suppressMessages(whep::run_spatialize(
    preset = "whep",
    years = NULL,
    components = c("landuse", "livestock"),
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "centroid"
    ),
    paths = list(input_dir = tmp_in, out_dir = out_both)
  ))
  testthat::expect_identical(res_both$years, 2000L)
  testthat::expect_true(file.exists(res_both$output_paths$landuse_crops))
  testthat::expect_true(file.exists(res_both$output_paths$landuse_cft))
  testthat::expect_true(file.exists(res_both$output_paths$livestock))

  crops_df <- nanoparquet::read_parquet(res_both$output_paths$landuse_crops)
  cft_df <- nanoparquet::read_parquet(res_both$output_paths$landuse_cft)
  ls_df <- nanoparquet::read_parquet(res_both$output_paths$livestock)
  testthat::expect_equal(sum(crops_df$rainfed_ha + crops_df$irrigated_ha), 400)
  testthat::expect_equal(sum(cft_df$rainfed_ha + cft_df$irrigated_ha), 400)
  testthat::expect_equal(sum(ls_df$heads), 15000)
  testthat::expect_identical(
    unique(crops_df$method_grid_vintage),
    "static_crosswalk"
  )
  testthat::expect_identical(
    unique(cft_df$method_grid_vintage),
    "static_crosswalk"
  )
  testthat::expect_identical(
    unique(ls_df$method_grid_vintage),
    "static_crosswalk"
  )

  # 2. aggregate_to_cft = FALSE skips gridded_landuse.parquet
  out_nocft <- withr::local_tempdir()
  res_nocft <- suppressMessages(whep::run_spatialize(
    preset = "lpjml",
    years = 2000L,
    components = "landuse",
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "centroid",
      aggregate_to_cft = FALSE
    ),
    paths = list(input_dir = tmp_in, out_dir = out_nocft)
  ))
  testthat::expect_true(file.exists(res_nocft$output_paths$landuse_crops))
  testthat::expect_null(res_nocft$output_paths$landuse_cft)
  testthat::expect_false(file.exists(file.path(
    out_nocft,
    "gridded_landuse.parquet"
  )))

  # 3. .write_landuse_outputs aborts when cft_mapping lacks selected agg_col
  testthat::expect_error(
    whep:::.write_landuse_outputs(
      crops_df,
      tibble::tibble(item_prod_code = 15L, cft_name = "temperate_cereals"),
      withr::local_tempdir(),
      list(aggregate_to_cft = TRUE),
      cft_target = "lpjml"
    ),
    "cft_lpjml"
  )

  # 4. expansion_mode = "expand_after_threshold" keeps expansion_threshold;
  #    expansion_mode = "none" warns and drops defunct expansion_threshold
  out_exp <- withr::local_tempdir()
  res_exp <- testthat::expect_no_warning(suppressMessages(whep::run_spatialize(
    preset = "lpjml",
    years = 2000L,
    components = "landuse",
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "centroid",
      expansion_mode = "expand_after_threshold",
      expansion_threshold = 50L
    ),
    paths = list(input_dir = tmp_in, out_dir = out_exp)
  )))
  testthat::expect_identical(
    res_exp$config$expansion_mode,
    "expand_after_threshold"
  )
  testthat::expect_identical(res_exp$config$expansion_threshold, 50L)

  out_def <- withr::local_tempdir()
  testthat::expect_warning(
    res_def <- suppressMessages(whep::run_spatialize(
      preset = "lpjml",
      years = 2000L,
      components = "landuse",
      overrides = list(
        geographic_key = "reporting_area",
        country_grid = "centroid",
        expansion_threshold = 50L
      ),
      paths = list(input_dir = tmp_in, out_dir = out_def)
    )),
    class = "whep_defunct_config_key"
  )
  testthat::expect_null(res_def$config$expansion_threshold)
})

testthat::test_that("run_spatialize forwards livestock_proxy = 'glw3' and variant to read_glw_density", {
  tmp_in <- withr::local_tempdir()
  .write_livestock_fixture(tmp_in)
  tmp_out <- withr::local_tempdir()

  seen <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    read_glw_density = function(variant = "DA", ...) {
      seen$variant <- variant
      tibble::tribble(
        ~lon, ~lat,  ~species_group, ~density, ~glw_variant,
        0.25, 50.25, "cattle_dairy", 80,       variant,
        0.75, 50.25, "cattle_dairy", 20,       variant,
        0.25, 50.25, "pigs",         30,       variant,
        0.75, 50.25, "pigs",         70,       variant
      )
    },
    .package = "whep"
  )

  res <- suppressMessages(whep::run_spatialize(
    preset = "lpjml",
    years = 2000L,
    components = "livestock",
    overrides = list(
      geographic_key = "reporting_area",
      country_grid = "centroid",
      livestock_proxy = "glw3",
      livestock_glw_variant = "AW"
    ),
    paths = list(input_dir = tmp_in, out_dir = tmp_out)
  ))

  testthat::expect_identical(seen$variant, "AW")
  testthat::expect_identical(res$config$livestock_proxy, "glw3")
  testthat::expect_identical(res$config$livestock_glw_variant, "AW")

  out <- nanoparquet::read_parquet(res$output_paths$livestock)
  testthat::expect_identical(unique(out$method_livestock_proxy), "glw3_aw")
  cattle <- out[out$species_group == "cattle_dairy", ]
  pigs <- out[out$species_group == "pigs", ]
  testthat::expect_equal(sum(cattle$heads), 10000)
  testthat::expect_equal(sum(pigs$heads), 5000)
  testthat::expect_equal(cattle$heads[cattle$lon == 0.25], 8000)
  testthat::expect_equal(pigs$heads[pigs$lon == 0.75], 3500)

  meta <- yaml::read_yaml(file.path(tmp_out, "run_metadata.yaml"))
  testthat::expect_identical(meta$config$livestock_glw_variant, "AW")
})

testthat::test_that("run_spatialize executes native polity mode and writes manifest and provenance", {
  prep <- .polity_preparation_data()
  tmp_in <- withr::local_tempdir()
  tmp_out <- withr::local_tempdir()
  whep::prepare_polity_crop_inputs(prep, method = "luh2", output_dir = tmp_in)

  res <- suppressMessages(whep::run_spatialize(
    preset = "whep",
    years = 1900L,
    components = "landuse",
    paths = list(input_dir = tmp_in, out_dir = tmp_out)
  ))

  testthat::expect_identical(res$config$geographic_key, "polity")
  testthat::expect_true(file.exists(res$output_paths$polity_input_manifest))

  crops <- nanoparquet::read_parquet(res$output_paths$landuse_crops)
  cft <- nanoparquet::read_parquet(res$output_paths$landuse_cft)
  testthat::expect_equal(sum(crops$rainfed_ha + crops$irrigated_ha), 100)
  testthat::expect_equal(sum(cft$rainfed_ha + cft$irrigated_ha), 100)
  testthat::expect_identical(unique(crops$geographic_key), "polity")
  testthat::expect_identical(unique(crops$territorial_basis), "source_reported")
  testthat::expect_identical(unique(crops$method_grid_vintage), "year_aware")
  testthat::expect_identical(unique(cft$geographic_key), "polity")
  testthat::expect_true("source_area_code" %in% names(crops))

  meta <- yaml::read_yaml(file.path(tmp_out, "run_metadata.yaml"))
  testthat::expect_identical(meta$polity_inputs$geographic_key, "polity")
  testthat::expect_identical(meta$admin_constraint, "none")
})

testthat::test_that("admin helper edge cases cover partial unit resolution, lost containers, zero sums, and empty counts", {
  # 1. Partial unit resolution warns and retains resolved rows only
  testthat::local_mocked_bindings(
    resolve_admin_units = function(x, code_system, ...) {
      rows <- dplyr::mutate(
        x,
        alias_source = as.character(code_system),
        level_polity_code = ifelse(
          x$source_native_unit_id == "JPN-AICHI",
          "JPN-23-1871-2025",
          NA_character_
        )
      )
      list(rows = rows, diagnostics = tibble::tibble(n_unresolved = 1L))
    },
    .package = "whep"
  )
  res_partial <- NULL
  testthat::expect_warning(
    res_partial <- whep:::.admin_resolve_units(.rs_depth_shares()),
    "resolved to no polity"
  )
  testthat::expect_identical(nrow(res_partial$shares), 1L)
  testthat::expect_identical(
    res_partial$shares$level_polity_code,
    "JPN-23-1871-2025"
  )

  # 2. .admin_check_resolved aborts when a granted container loses all rows
  testthat::expect_error(
    whep:::.admin_check_resolved(
      list(shares = tibble::tibble(area_code = 110L)),
      c(110L, 724L)
    ),
    class = "whep_run_admin_container_absent"
  )
  testthat::expect_silent(
    whep:::.admin_check_resolved(
      list(shares = tibble::tibble(area_code = c(110L, 724L))),
      c(110L, 724L)
    )
  )

  # 3. .admin_gate_shares handles partial share + full value, zero sum, and data.table non-mutation
  mixed <- tibble::tribble(
    ~polity_code,    ~level, ~item_prod_code, ~level_polity_code, ~year, ~share,  ~value,
    "JPN-1952-2025", 1L,     15L,             "JPN-01",           2000L, 0.4,     40,
    "JPN-1952-2025", 1L,     15L,             "JPN-02",           2000L, NA_real_, 60,
    "JPN-1952-2025", 1L,     27L,             "JPN-01",           2000L, NA_real_, 0,
    "JPN-1952-2025", 1L,     27L,             "JPN-02",           2000L, NA_real_, 0
  )
  gated <- whep:::.admin_gate_shares(mixed)
  testthat::expect_identical(
    gated$share_basis,
    c("value_normalised", "value_normalised", "unavailable", "unavailable")
  )
  testthat::expect_equal(gated$share[1:2], c(0.4, 0.6), tolerance = 1e-12)
  testthat::expect_true(all(is.na(gated$share[3:4])))
  testthat::expect_false(any(is.nan(gated$share)))

  dt_in <- data.table::as.data.table(mixed)
  snap <- serialize(dt_in, NULL)
  dt_out <- whep:::.admin_gate_shares(dt_in)
  testthat::expect_identical(serialize(dt_in, NULL), snap)
  testthat::expect_equal(dt_out$share[1:2], c(0.4, 0.6), tolerance = 1e-12)

  # 4. .admin_method_counts & .admin_share_basis_counts handle empty and populated inputs
  testthat::expect_identical(whep:::.admin_method_counts(NULL), list())
  testthat::expect_identical(
    whep:::.admin_method_counts(tibble::tibble(
      method_crop_alloc = character()
    )),
    list()
  )
  testthat::expect_identical(
    whep:::.admin_method_counts(
      tibble::tibble(
        method_crop_alloc = c("admin_area_shares", "admin_area_shares")
      )
    ),
    list(admin_area_shares = 2L)
  )
  testthat::expect_identical(
    whep:::.admin_share_basis_counts(tibble::tibble(share_basis = character())),
    list()
  )
  testthat::expect_identical(
    whep:::.admin_share_basis_counts(gated),
    list(unavailable = 2L, value_normalised = 2L)
  )
})

testthat::test_that(".admin_gate_shares strips data.table attributes on non-empty and 0-row inputs while preserving access", {
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  mixed <- tibble::tribble(
    ~polity_code,    ~level, ~item_prod_code, ~level_polity_code, ~year, ~share,  ~value,
    "JPN-1952-2025", 1L,     15L,             "JPN-01",           2000L, 0.4,     40,
    "JPN-1952-2025", 1L,     15L,             "JPN-02",           2000L, NA_real_, 60
  )

  # Non-empty keyed data.table input: clean tibble, no DT attributes, immutable.
  dt_in <- data.table::as.data.table(mixed)
  data.table::setkeyv(dt_in, "polity_code")
  snap_dt <- serialize(dt_in, NULL)
  out_dt <- whep:::.admin_gate_shares(dt_in)
  testthat::expect_identical(serialize(dt_in, NULL), snap_dt)
  testthat::expect_s3_class(out_dt, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out_dt))
  testthat::expect_null(attr(out_dt, ".internal.selfref"))
  testthat::expect_null(attr(out_dt, "sorted"))
  testthat::expect_equal(out_dt$share, c(0.4, 0.6), tolerance = 1e-12)
  testthat::expect_identical(whep::whep_data_access(out_dt), "unknown")

  # 0-row data.table input: clean 0-row tibble, no DT attributes, immutable.
  dt0_in <- dt_in[0L, ]
  snap_dt0 <- serialize(dt0_in, NULL)
  out_dt0 <- whep:::.admin_gate_shares(dt0_in)
  testthat::expect_identical(serialize(dt0_in, NULL), snap_dt0)
  testthat::expect_s3_class(out_dt0, "tbl_df")
  testthat::expect_false(data.table::is.data.table(out_dt0))
  testthat::expect_identical(nrow(out_dt0), 0L)
  testthat::expect_identical(out_dt0$share_basis, character())
  testthat::expect_null(attr(out_dt0, ".internal.selfref"))
  testthat::expect_null(attr(out_dt0, "sorted"))

  # Restricted data.table input preserves restricted provenance on both paths.
  dt_r <- whep::whep_carry_access(data.table::copy(dt_in), tag)
  out_r <- whep:::.admin_gate_shares(dt_r)
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  testthat::expect_null(attr(out_r, ".internal.selfref"))

  dt0_r <- whep::whep_carry_access(data.table::copy(dt0_in), tag)
  out0_r <- whep:::.admin_gate_shares(dt0_r)
  testthat::expect_identical(whep::whep_data_access(out0_r), "restricted")
  testthat::expect_null(attr(out0_r, ".internal.selfref"))

  # Legacy area_code data.table input (non-empty and 0-row) also strips DT attrs.
  dt_leg <- data.table::as.data.table(tibble::tribble(
    ~area_code, ~level, ~item_prod_code, ~level_polity_code, ~year, ~share, ~value,
    110L,       1L,     15L,             "JPN-01",           2000L, 0.5,    50
  ))
  out_leg <- whep:::.admin_gate_shares(dt_leg)
  testthat::expect_s3_class(out_leg, "tbl_df")
  testthat::expect_null(attr(out_leg, ".internal.selfref"))
  testthat::expect_true("area_code" %in% names(out_leg))

  out_leg0 <- whep:::.admin_gate_shares(dt_leg[0L, ])
  testthat::expect_s3_class(out_leg0, "tbl_df")
  testthat::expect_identical(nrow(out_leg0), 0L)
  testthat::expect_null(attr(out_leg0, ".internal.selfref"))
})

testthat::test_that("run_spatialize rejects empty or invalid years upfront with zero base warnings", {
  tmp_in <- withr::local_tempdir()
  .write_landuse_fixture(tmp_in)
  .write_livestock_fixture(tmp_in)

  bad_years <- list(
    empty_int = integer(0),
    empty_num = numeric(0),
    na_int = NA_integer_,
    inf_yr = Inf,
    frac_yr = 2000.5,
    char_yr = "2000"
  )
  for (comp in c("landuse", "livestock")) {
    for (nm in names(bad_years)) {
      out_dir <- file.path(withr::local_tempdir(), paste0(comp, "_", nm))
      testthat::expect_no_warning(
        testthat::expect_error(
          whep::run_spatialize(
            preset = "lpjml",
            years = bad_years[[nm]],
            components = comp,
            overrides = list(
              geographic_key = "reporting_area",
              country_grid = "centroid"
            ),
            paths = list(input_dir = tmp_in, out_dir = out_dir)
          ),
          class = "whep_spatialize_years",
          info = paste(comp, nm)
        )
      )
      testthat::expect_false(dir.exists(out_dir))
    }
  }

  # Empty country_areas under years = NULL also aborts cleanly with zero warnings.
  tmp_empty <- withr::local_tempdir()
  .write_landuse_fixture(tmp_empty)
  nanoparquet::write_parquet(
    tibble::tibble(
      year = integer(),
      area_code = integer(),
      item_prod_code = integer(),
      harvested_area_ha = double()
    ),
    file.path(tmp_empty, "country_areas.parquet")
  )
  testthat::expect_no_warning(
    testthat::expect_error(
      suppressMessages(whep::run_spatialize(
        preset = "lpjml",
        years = NULL,
        components = "landuse",
        overrides = list(
          geographic_key = "reporting_area",
          country_grid = "centroid"
        ),
        paths = list(input_dir = tmp_empty, out_dir = withr::local_tempdir())
      )),
      class = "whep_spatialize_years"
    )
  )
})
