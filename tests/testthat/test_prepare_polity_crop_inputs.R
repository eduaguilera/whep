testthat::test_that("native preparation exposes irrigation method explicitly", {
  data <- .polity_preparation_data()
  luh2 <- whep::prepare_polity_crop_inputs(data, method = "luh2")
  mirca <- whep::prepare_polity_crop_inputs(data, method = "mirca")
  testthat::expect_equal(luh2$country_areas$irrigated_area_ha, c(6, 14))
  testthat::expect_equal(
    mirca$country_areas$irrigated_area_ha,
    c(15, 7) * 20 / 22
  )
  testthat::expect_equal(mirca$country_areas$harvested_area_ha, c(30, 70))
  testthat::expect_equal(mirca$gridded_cropland$irrigated_ha, 20)
  testthat::expect_equal(mirca$manifest$input_revisions, data$input_revisions)
  testthat::expect_equal(mirca$manifest$geographic_key, "polity")
})

testthat::test_that("native preparation writes a distinct checked artifact", {
  testthat::skip_if_not_installed("nanoparquet")
  out_dir <- withr::local_tempdir()
  out <- whep::prepare_polity_crop_inputs(
    .polity_preparation_data(),
    method = "luh2",
    output_dir = out_dir
  )
  path <- file.path(out_dir, "polity_country_areas.parquet")
  testthat::expect_true(file.exists(path))
  testthat::expect_equal(
    tibble::as_tibble(nanoparquet::read_parquet(path)),
    out$country_areas
  )
  manifest <- jsonlite::read_json(
    file.path(out_dir, "polity_input_manifest.json"),
    simplifyVector = TRUE
  )
  testthat::expect_equal(
    unname(tools::md5sum(path)),
    unname(manifest$files[["polity_country_areas.parquet"]])
  )
})

testthat::test_that("legacy numeric metadata cannot become native keys", {
  data <- .polity_preparation_data()
  data$production$area_code <- 999L
  data$production$polity_area_code <- 999L
  out <- whep::prepare_polity_crop_inputs(data, method = "luh2")
  testthat::expect_false("area_code" %in% names(out$country_areas))
  testthat::expect_false("polity_area_code" %in% names(out$country_areas))
  testthat::expect_equal(out$country_areas$input_area_code, c(999L, 999L))
  testthat::expect_equal(
    out$country_areas$input_polity_area_code,
    c(999L, 999L)
  )
})

testthat::test_that("native preparation cannot silently change methods", {
  data <- .polity_preparation_data()
  data$mirca <- NULL
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(data),
    class = "whep_polity_preparation"
  )
  data <- .polity_preparation_data()
  data$input_revisions$support <- NULL
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(data),
    class = "whep_polity_preparation"
  )
  data <- .polity_preparation_data()
  data$mirca <- data$mirca[1, ]
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(data),
    class = "whep_polity_preparation"
  )
})

testthat::test_that("raw FAOSTAT is mapped before bucket aggregation", {
  data <- .polity_preparation_data()
  data$production <- tibble::tribble(
    ~`Area Code`, ~Year, ~`Item Code`, ~Element, ~Unit, ~Value, ~Flag,
    999L, 1900L, 15L, "Area harvested", "ha", 30, "A",
    999L, 1900L, 56L, "Area harvested", "ha", 70, "E",
    999L, 1900L, 15L, "Production", "t", 200, "A"
  )
  data$mapping <- tibble::tribble(
    ~area_code, ~year_start, ~year_end, ~polity_code,
    999L, 1900L, 1900L, "AAA-1800-1950"
  )
  out <- whep::prepare_polity_crop_inputs(
    data,
    method = "luh2",
    source_format = "faostat"
  )
  testthat::expect_equal(out$country_areas$harvested_area_ha, c(30, 70))
  testthat::expect_equal(out$country_areas$fao_flag, c("A", "E"))
  testthat::expect_equal(out$country_areas$source_area_code, c("999", "999"))
  testthat::expect_equal(out$country_areas$end_year, c(1901, 1901))
  testthat::expect_equal(out$manifest$source_format, "faostat")
  data$mapping$year_end <- 1899L
  testthat::expect_error(whep::prepare_polity_crop_inputs(
    data,
    method = "luh2",
    source_format = "faostat"
  ))
})

testthat::test_that("native preparation rejects a target with only foreign patterns", {
  data <- .polity_preparation_data()
  data$crop_patterns$lon[data$crop_patterns$item_prod_code == 56L] <- 10.25
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(data, method = "luh2"),
    class = "whep_polity_preparation"
  )
})

testthat::test_that("native pattern coverage respects the reporting year", {
  data <- .polity_preparation_data()
  data$support <- dplyr::bind_rows(
    dplyr::mutate(data$support, end_year = 1900L),
    dplyr::mutate(data$support, start_year = 1900L, lon = 10.25)
  )
  data$luh2$lon <- 10.25
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(data, method = "luh2"),
    class = "whep_polity_preparation"
  )
  data$crop_patterns$lon <- 10.25
  testthat::expect_no_error(
    whep::prepare_polity_crop_inputs(data, method = "luh2")
  )
})

testthat::test_that("zero targets do not require fabricated pattern rows", {
  data <- .polity_preparation_data()
  data$production$harvested_area_ha[2] <- 0
  data$crop_patterns <- data$crop_patterns[1, ]
  out <- whep::prepare_polity_crop_inputs(data, method = "luh2")
  testthat::expect_equal(out$country_areas$harvested_area_ha, c(30, 0))
})

testthat::test_that("prepared input validation catches foreign-only patterns", {
  inputs <- whep::prepare_polity_crop_inputs(
    .polity_preparation_data(),
    method = "luh2"
  )
  inputs$crop_patterns$lon[2] <- 10.25
  testthat::expect_error(
    whep:::.check_native_prepared_tables(inputs, inputs$manifest),
    class = "whep_polity_preparation"
  )
})

testthat::test_that("missing MIRCA basis is not a rainfed zero", {
  x <- .polity_preparation_data()
  x$mirca$irrig_ha[1] <- 0
  x$mirca$rainfed_ha[1] <- 0
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(x),
    class = "whep_polity_preparation"
  )
})
testthat::test_that("zero MIRCA weights distinguish supplied zero irrigation", {
  x <- .polity_preparation_data()
  x$mirca$irrig_ha[] <- 0
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(x),
    class = "whep_polity_preparation"
  )
  x$luh2$irrig_ha[] <- 0
  out <- whep::prepare_polity_crop_inputs(x)
  testthat::expect_equal(out$country_areas$irrigated_area_ha, c(0, 0))
  testthat::expect_true(all(is.finite(out$country_areas$irrigated_area_ha)))
})
testthat::test_that("harvested-area cap exposes unallocated physical water", {
  x <- .polity_preparation_data()
  x$luh2$irrig_ha[] <- 100
  out <- whep::prepare_polity_crop_inputs(x)
  testthat::expect_equal(
    out$country_areas$irrigated_area_ha,
    c(30, 7 * 100 / 22)
  )
  testthat::expect_lt(sum(out$country_areas$irrigated_area_ha), 100)
})
testthat::test_that("absent physical year cannot borrow another year", {
  x <- .polity_preparation_data()
  x$luh2$year[] <- 1901L
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(x),
    class = "whep_polity_preparation"
  )
})

testthat::test_that("native allocation records weighting separately by water regime", {
  data <- .polity_preparation_data()
  data$support <- dplyr::bind_rows(
    data$support,
    dplyr::mutate(data$support, lon = 0.75)
  )
  data$luh2 <- tibble::tribble(
    ~year, ~lon, ~lat, ~luh2_type, ~crop_ha, ~irrig_ha,
    1900L, 0.25, 0.25, "c3ann", 100, 0,
    1900L, 0.75, 0.25, "c3ann", 20, 20
  )
  data$crop_patterns <- dplyr::bind_rows(
    dplyr::mutate(data$crop_patterns, harvest_fraction = 1),
    dplyr::mutate(data$crop_patterns, lon = 0.75, harvest_fraction = 0)
  )
  inputs <- whep::prepare_polity_crop_inputs(data, method = "luh2")
  out <- whep::build_gridded_landuse(
    inputs$country_areas,
    inputs$crop_patterns,
    inputs$gridded_cropland,
    inputs$country_grid,
    config = list(years = 1900L)
  )
  testthat::expect_equal(out$method_weight_rainfed, rep("crop_pattern", 4))
  testthat::expect_equal(
    out$method_weight_irrigated,
    rep("cropland_proportional", 4)
  )
  testthat::expect_equal(out$method_irrigation, rep("luh2_proportional", 4))
  testthat::expect_equal(sum(out$rainfed_ha), 80)
  testthat::expect_equal(sum(out$irrigated_ha), 20)
})

testthat::test_that("native CFT totals retain mixed methods and supplied zero irrigation", {
  data <- .polity_preparation_data()
  data$luh2$irrig_ha <- 0
  data$crop_patterns$harvest_fraction[1] <- 0
  inputs <- whep::prepare_polity_crop_inputs(data, method = "luh2")
  mapping <- tibble::tribble(
    ~item_prod_code, ~cft_name,
    15L, "cereal",
    56L, "cereal"
  )
  out <- whep::build_gridded_landuse(
    inputs$country_areas,
    inputs$crop_patterns,
    inputs$gridded_cropland,
    inputs$country_grid,
    config = list(years = 1900L, cft_mapping = mapping)
  )
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$rainfed_ha, 100)
  testthat::expect_equal(out$irrigated_ha, 0)
  testthat::expect_equal(
    out$method_weight_rainfed,
    "crop_pattern;cropland_proportional"
  )
  testthat::expect_equal(out$method_weight_irrigated, "no_land")
  testthat::expect_equal(out$method_irrigation, "luh2_proportional")
})

testthat::test_that("native method labels survive capacity redistribution", {
  data <- .polity_preparation_data()
  data$luh2$crop_ha <- 50
  data$luh2$irrig_ha <- 0
  inputs <- whep::prepare_polity_crop_inputs(data, method = "luh2")
  testthat::expect_warning(
    out <- whep::build_gridded_landuse(
      inputs$country_areas,
      inputs$crop_patterns,
      inputs$gridded_cropland,
      inputs$country_grid,
      config = list(years = 1900L)
    ),
    "50 ha over"
  )
  testthat::expect_equal(out$method_weight_rainfed, rep("crop_pattern", 2))
  testthat::expect_equal(out$method_weight_irrigated, rep("no_land", 2))
  testthat::expect_equal(out$method_irrigation, rep("luh2_proportional", 2))
  testthat::expect_equal(sum(out$rainfed_ha), 100)
})

testthat::test_that("native preparation retains independent reporting domain", {
  data <- .polity_preparation_data()
  data$support$land_area_ha <- 50
  data$support$domain_land_area_ha <- 100
  data$support$partition_method <- "explicit_reporting_inventory"
  out <- whep::prepare_polity_crop_inputs(data, method = "luh2")
  testthat::expect_equal(out$country_grid$cell_area_frac, 0.5)
  testthat::expect_equal(out$country_areas$irrigated_area_ha, c(3, 7))
  testthat::expect_equal(out$country_areas$harvested_area_ha, c(30, 70))
})

testthat::test_that("pure polity_code preparation matches Boundary-1 faostat numerically", {
  native_data <- .polity_preparation_data()
  faostat_data <- native_data
  faostat_data$production <- tibble::tribble(
    ~`Area Code`, ~Year, ~`Item Code`, ~Element,         ~Unit, ~Value, ~Flag,
    203L,         1900L, 15L,          "Area harvested", "ha",  30,     "A",
    203L,         1900L, 56L,          "Area harvested", "ha",  70,     "A"
  )
  faostat_data$mapping <- tibble::tribble(
    ~area_code, ~year_start, ~year_end, ~polity_code,
    203L,       1800L,       1949L,     "AAA-1800-1950"
  )

  for (m in c("luh2", "mirca")) {
    out_native <- whep::prepare_polity_crop_inputs(
      native_data,
      method = m,
      source_format = "source_records"
    )
    out_fao <- whep::prepare_polity_crop_inputs(
      faostat_data,
      method = m,
      source_format = "faostat"
    )
    tables <- c(
      "country_areas",
      "country_grid",
      "crop_patterns",
      "gridded_cropland",
      "type_cropland"
    )
    for (nm in tables) {
      testthat::expect_false(
        any(c("area_code", "polity_area_code") %in% names(out_native[[nm]]))
      )
      testthat::expect_false(
        any(c("area_code", "polity_area_code") %in% names(out_fao[[nm]]))
      )
    }
    testthat::expect_equal(
      out_native$country_areas$harvested_area_ha,
      out_fao$country_areas$harvested_area_ha
    )
    testthat::expect_equal(
      out_native$country_areas$irrigated_area_ha,
      out_fao$country_areas$irrigated_area_ha
    )
    testthat::expect_equal(out_native$country_grid, out_fao$country_grid)
    testthat::expect_equal(
      out_native$gridded_cropland,
      out_fao$gridded_cropland
    )
  }
})

testthat::test_that("prepare_polity_crop_inputs preserves join class, dt immutability, and access", {
  base_data <- .polity_preparation_data()
  targets <- tibble::tibble(
    year = 1900L,
    polity_code = "AAA-1800-1950",
    item_prod_code = 15L,
    harvested_area_ha = 30
  )
  dup_land <- tibble::tibble(
    year = c(1900L, 1900L),
    polity_code = c("AAA-1800-1950", "AAA-1800-1950"),
    total_irrig_ha = c(10, 20)
  )
  mirca_ok <- tibble::tibble(
    year = 1900L,
    polity_code = "AAA-1800-1950",
    item_prod_code = 15L,
    irrig_frac = 0.5
  )
  testthat::expect_error(
    whep:::.allocate_polity_mirca(targets, dup_land, mirca_ok),
    class = "dplyr_error_join_relationship_many_to_one"
  )

  # Caller data.table immutability & output isolation
  dt_data <- base_data
  dt_data$luh2 <- data.table::as.data.table(base_data$luh2)
  snap_luh2 <- serialize(dt_data$luh2, NULL)
  out_dt <- whep::prepare_polity_crop_inputs(dt_data, method = "mirca")
  testthat::expect_identical(serialize(dt_data$luh2, NULL), snap_luh2)
  testthat::expect_null(attr(out_dt$gridded_cropland, ".internal.selfref"))
  testthat::expect_null(attr(out_dt$type_cropland, ".internal.selfref"))
  snap_tc <- serialize(out_dt$type_cropland, NULL)
  data.table::setorderv(dt_data$luh2, "luh2_type", order = -1L)
  testthat::expect_identical(serialize(out_dt$type_cropland, NULL), snap_tc)

  dt_tgt <- data.table::as.data.table(targets)
  dt_land <- data.table::data.table(
    year = 1900L,
    polity_code = "AAA-1800-1950",
    total_irrig_ha = 10
  )
  dt_mirca <- data.table::as.data.table(mirca_ok)
  snap_tgt <- serialize(dt_tgt, NULL)
  out_alloc <- whep:::.allocate_polity_mirca(dt_tgt, dt_land, dt_mirca)
  testthat::expect_identical(serialize(dt_tgt, NULL), snap_tgt)
  testthat::expect_null(attr(out_alloc, ".internal.selfref"))
  snap_alloc <- serialize(out_alloc, NULL)
  data.table::setorderv(dt_tgt, "year")
  testthat::expect_identical(serialize(out_alloc, NULL), snap_alloc)

  # Restricted provenance propagation
  r_data <- base_data
  r_data$luh2 <- whep::whep_carry_access(
    base_data$luh2,
    tibble::tibble(data_access = "restricted")
  )
  out_r <- whep::prepare_polity_crop_inputs(r_data, method = "luh2")
  testthat::expect_s3_class(out_r$gridded_cropland, "whep_restricted_tbl")
  testthat::expect_identical(
    whep::whep_data_access(out_r$gridded_cropland),
    "restricted"
  )
  testthat::expect_s3_class(out_r$type_cropland, "whep_restricted_tbl")
  testthat::expect_identical(
    whep::whep_data_access(out_r$type_cropland),
    "restricted"
  )
})
