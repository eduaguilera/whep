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

# Multi-polity/cell/year/type invariants, helper coverage, and aborts ----------

.ppci_multi_data <- function() {
  list(
    production = tibble::tribble(
      ~source,   ~source_area_code, ~year, ~item_prod_code, ~harvested_area_ha, ~territorial_basis,
      "fixture", "reg_a",           1900L, 15L,             30,                 "source_reported",
      "fixture", "reg_a",           1900L, 56L,             70,                 "source_reported",
      "fixture", "reg_a",           1900L, 27L,             40,                 "source_reported",
      "fixture", "reg_b",           1900L, 15L,             50,                 "source_reported",
      "fixture", "reg_b",           1900L, 27L,             50,                 "source_reported",
      "fixture", "reg_a",           1901L, 15L,             60,                 "source_reported",
      "fixture", "reg_a",           1901L, 27L,             40,                 "source_reported",
      "fixture", "reg_b",           1901L, 15L,             40,                 "source_reported",
      "fixture", "reg_b",           1901L, 27L,             60,                 "source_reported"
    ),
    mapping = tibble::tribble(
      ~source,   ~source_area_code, ~start_year, ~end_year, ~polity_code,
      "fixture", "reg_a",           1800L,       1950L,     "AAA-1800-1950",
      "fixture", "reg_b",           1800L,       1950L,     "BBB-1800-1950"
    ),
    support = tibble::tribble(
      ~lon, ~lat, ~polity_code,    ~start_year, ~end_year, ~cell_area_ha, ~land_area_ha,
      0.25, 0.25, "AAA-1800-1950", 1800L,       1950L,     100,           40,
      0.25, 0.25, "BBB-1800-1950", 1800L,       1950L,     100,           60,
      0.75, 0.25, "AAA-1800-1950", 1800L,       1950L,     100,           100
    ),
    luh2 = tibble::tribble(
      ~year, ~lon, ~lat, ~luh2_type, ~crop_ha, ~irrig_ha,
      1900L, 0.25, 0.25, "c3ann",    50,       10,
      1900L, 0.25, 0.25, "c4ann",    50,       20,
      1900L, 0.75, 0.25, "c3ann",    60,       12,
      1900L, 0.75, 0.25, "c4ann",    40,       8,
      1901L, 0.25, 0.25, "c3ann",    50,       15,
      1901L, 0.25, 0.25, "c4ann",    50,       25,
      1901L, 0.75, 0.25, "c3ann",    60,       18,
      1901L, 0.75, 0.25, "c4ann",    40,       10
    ),
    type_mapping = tibble::tribble(
      ~item_prod_code, ~luh2_type,
      15L,             "c3ann",
      56L,             "c3ann",
      27L,             "c4ann"
    ),
    crop_patterns = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
      0.25, 0.25, 15L,             0.4,
      0.25, 0.25, 56L,             0.3,
      0.25, 0.25, 27L,             0.3,
      0.75, 0.25, 15L,             0.5,
      0.75, 0.25, 56L,             0.2,
      0.75, 0.25, 27L,             0.3
    ),
    mirca = tibble::tribble(
      ~lon, ~lat, ~item_prod_code, ~irrig_ha, ~rainfed_ha,
      0.25, 0.25, 15L,             30,        70,
      0.25, 0.25, 56L,             10,        90,
      0.25, 0.25, 27L,             40,        60,
      0.75, 0.25, 15L,             20,        80,
      0.75, 0.25, 56L,             20,        80,
      0.75, 0.25, 27L,             50,        50
    ),
    input_revisions = list(
      production = "multi-prod",
      mapping = "multi-map",
      support = "multi-sup",
      luh2 = "multi-luh2",
      crop_patterns = "multi-pat",
      mirca = "multi-mirca"
    )
  )
}

testthat::test_that("multi-polity/cell/year/type preparation satisfies irrigation conservation, bounds, monotonicity, and order invariance", {
  d <- .ppci_multi_data()
  out_l <- whep::prepare_polity_crop_inputs(d, method = "luh2")
  out_m <- whep::prepare_polity_crop_inputs(d, method = "mirca")

  # Support shares partition every cell cleanly to 1.0
  cell_sum <- dplyr::summarise(
    out_l$country_grid,
    total_frac = sum(.data$cell_area_frac),
    .by = c("lon", "lat")
  )
  testthat::expect_equal(
    cell_sum$total_frac,
    rep(1, nrow(cell_sum)),
    tolerance = 1e-12
  )

  # Gridded cropland conserves type_cropland sums and satisfies irrig <= crop
  type_agg <- dplyr::summarise(
    out_l$type_cropland,
    cropland_ha = sum(.data$type_ha),
    irrigated_ha = sum(.data$type_irrig_ha),
    .by = c("year", "lon", "lat")
  ) |>
    dplyr::arrange(.data$year, .data$lon, .data$lat)
  grid_ord <- dplyr::arrange(
    out_l$gridded_cropland,
    .data$year,
    .data$lon,
    .data$lat
  )
  testthat::expect_equal(grid_ord$cropland_ha, type_agg$cropland_ha)
  testthat::expect_equal(grid_ord$irrigated_ha, type_agg$irrigated_ha)
  testthat::expect_true(all(grid_ord$irrigated_ha <= grid_ord$cropland_ha))

  # Physical bounds 0 <= irrigated_area_ha <= harvested_area_ha and method stamp
  testthat::expect_true(all(out_l$country_areas$irrigated_area_ha >= 0))
  testthat::expect_true(all(
    out_l$country_areas$irrigated_area_ha <=
      out_l$country_areas$harvested_area_ha + 1e-12
  ))
  testthat::expect_true(all(
    out_l$country_areas$method_irrigation == "luh2_proportional"
  ))
  testthat::expect_true(all(out_m$country_areas$irrigated_area_ha >= 0))
  testthat::expect_true(all(
    out_m$country_areas$irrigated_area_ha <=
      out_m$country_areas$harvested_area_ha + 1e-12
  ))
  testthat::expect_true(all(
    out_m$country_areas$method_irrigation == "mirca_scaled_luh2"
  ))

  # Exact uncapped LUH2 irrigation conservation per (year, polity, luh2_type)
  # Cell (0.25, 0.25) splits 0.4 AAA / 0.6 BBB; cell (0.75, 0.25) is 1.0 AAA.
  luh2_wt <- dplyr::inner_join(
    d$luh2,
    out_l$country_grid[, c("lon", "lat", "polity_code", "cell_area_frac")],
    by = c("lon", "lat"),
    relationship = "many-to-many"
  ) |>
    dplyr::summarise(
      expected_irrig = sum(.data$irrig_ha * .data$cell_area_frac),
      .by = c("year", "polity_code", "luh2_type")
    )
  luh2_got <- dplyr::summarise(
    out_l$country_areas,
    got_irrig = sum(.data$irrigated_area_ha),
    .by = c("year", "polity_code", "luh2_type")
  ) |>
    dplyr::inner_join(luh2_wt, by = c("year", "polity_code", "luh2_type"))
  testthat::expect_equal(
    luh2_got$got_irrig,
    luh2_got$expected_irrig,
    tolerance = 1e-12
  )

  # Exact uncapped MIRCA irrigation conservation per (year, polity)
  mirca_wt <- dplyr::summarise(
    luh2_wt,
    expected_irrig = sum(.data$expected_irrig),
    .by = c("year", "polity_code")
  )
  mirca_got <- dplyr::summarise(
    out_m$country_areas,
    got_irrig = sum(.data$irrigated_area_ha),
    .by = c("year", "polity_code")
  ) |>
    dplyr::inner_join(mirca_wt, by = c("year", "polity_code"))
  testthat::expect_equal(
    mirca_got$got_irrig,
    mirca_got$expected_irrig,
    tolerance = 1e-12
  )

  # Monotonicity: raising LUH2 irrig_ha never reduces any crop's irrigated area
  d_hi <- d
  d_hi$luh2$irrig_ha <- pmin(d_hi$luh2$crop_ha, d_hi$luh2$irrig_ha * 1.25)
  out_l_hi <- whep::prepare_polity_crop_inputs(d_hi, method = "luh2")
  out_m_hi <- whep::prepare_polity_crop_inputs(d_hi, method = "mirca")
  testthat::expect_true(all(
    out_l_hi$country_areas$irrigated_area_ha >=
      out_l$country_areas$irrigated_area_ha - 1e-12
  ))
  testthat::expect_true(all(
    out_m_hi$country_areas$irrigated_area_ha >=
      out_m$country_areas$irrigated_area_ha - 1e-12
  ))

  # Permutation invariance across shuffled inputs
  d_perm <- d
  d_perm$production <- d$production[rev(seq_len(nrow(d$production))), ]
  d_perm$support <- d$support[rev(seq_len(nrow(d$support))), ]
  d_perm$luh2 <- d$luh2[rev(seq_len(nrow(d$luh2))), ]
  d_perm$crop_patterns <- d$crop_patterns[rev(seq_len(nrow(d$crop_patterns))), ]
  d_perm$mirca <- d$mirca[rev(seq_len(nrow(d$mirca))), ]
  for (meth in c("luh2", "mirca")) {
    ref <- if (meth == "luh2") out_l else out_m
    got <- whep::prepare_polity_crop_inputs(d_perm, method = meth)
    ref_ca <- dplyr::arrange(
      ref$country_areas,
      .data$year,
      .data$polity_code,
      .data$item_prod_code
    )
    got_ca <- dplyr::arrange(
      got$country_areas,
      .data$year,
      .data$polity_code,
      .data$item_prod_code
    )
    testthat::expect_equal(
      got_ca$irrigated_area_ha,
      ref_ca$irrigated_area_ha,
      tolerance = 1e-12
    )
  }
})

testthat::test_that(".allocate_polity_mirca handles 0-row, zero-area NA basis, interleaved groups, dup mirca, and provenance", {
  # 0-row targets preserve schema and carry restricted provenance
  t0 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    harvested_area_ha = numeric()
  )
  l0 <- whep::whep_carry_access(
    tibble::tibble(
      year = integer(),
      polity_code = character(),
      total_irrig_ha = numeric()
    ),
    tibble::tibble(data_access = "restricted")
  )
  m0 <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    irrig_frac = numeric()
  )
  out0 <- whep:::.allocate_polity_mirca(t0, l0, m0)
  testthat::expect_identical(nrow(out0), 0L)
  testthat::expect_true(all(
    c("irrigated_area_ha", "method_irrigation") %in% names(out0)
  ))
  testthat::expect_identical(whep::whep_data_access(out0), "restricted")

  # Interleaved unsorted multi-polity/year targets + zero-ha row with NA irrig_frac
  tgts <- tibble::tribble(
    ~year, ~polity_code, ~item_prod_code, ~harvested_area_ha,
    1901L, "BBB",        15L,             50,
    1900L, "AAA",        15L,             0,
    1900L, "AAA",        56L,             40,
    1901L, "BBB",        56L,             50
  )
  land <- tibble::tribble(
    ~year, ~polity_code, ~total_irrig_ha,
    1900L, "AAA",        20,
    1901L, "BBB",        30
  )
  mirca <- tibble::tribble(
    ~year, ~polity_code, ~item_prod_code, ~irrig_frac,
    1900L, "AAA",        15L,             NA_real_,
    1900L, "AAA",        56L,             0.5,
    1901L, "BBB",        15L,             0.2,
    1901L, "BBB",        56L,             0.6
  )
  alloc <- whep:::.allocate_polity_mirca(tgts, land, mirca)
  # BBB 1901: raw = (10, 30), sum = 40 -> scaled to 30: (7.5, 22.5)
  # AAA 1900: raw = (0, 20), sum = 20 -> scaled to 20: (0, 20)
  testthat::expect_equal(alloc$irrigated_area_ha, c(7.5, 0, 20, 22.5))

  # Duplicate mirca keys abort with many_to_one join error class
  dup_mirca <- dplyr::bind_rows(mirca, mirca[1L, , drop = FALSE])
  testthat::expect_error(
    whep:::.allocate_polity_mirca(tgts, land, dup_mirca),
    class = "dplyr_error_join_relationship_many_to_one"
  )

  # Missing land match aborts with whep_polity_preparation
  testthat::expect_error(
    whep:::.allocate_polity_mirca(tgts, land[1L, , drop = FALSE], mirca),
    class = "whep_polity_preparation"
  )

  # Restricted provenance propagates independently from targets, land, or mirca
  r_tag <- tibble::tibble(data_access = "restricted")
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.allocate_polity_mirca(
        whep::whep_carry_access(tgts, r_tag),
        land,
        mirca
      )
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.allocate_polity_mirca(
        tgts,
        whep::whep_carry_access(land, r_tag),
        mirca
      )
    ),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.allocate_polity_mirca(
        tgts,
        land,
        whep::whep_carry_access(mirca, r_tag)
      )
    ),
    "restricted"
  )
})

testthat::test_that(".check_polity_pattern_coverage covers yearly, interval, static, open-ended, and zero-frac branches", {
  tgts <- tibble::tribble(
    ~year, ~polity_code, ~item_prod_code, ~harvested_area_ha,
    1900L, "AAA",        15L,             10,
    1901L, "AAA",        15L,             20
  )
  pats <- tibble::tribble(
    ~lon, ~lat, ~item_prod_code, ~harvest_fraction,
    0.25, 0.25, 15L,             1
  )

  # Yearly grid branch (.count_missing_yearly_cov)
  grid_yr <- tibble::tribble(
    ~year, ~lon, ~lat, ~polity_code, ~cell_area_frac,
    1900L, 0.25, 0.25, "AAA",        1,
    1901L, 0.25, 0.25, "AAA",        1
  )
  testthat::expect_no_error(
    whep:::.check_polity_pattern_coverage(tgts, grid_yr, pats)
  )
  # Missing year 1901 in yearly grid aborts
  testthat::expect_error(
    whep:::.check_polity_pattern_coverage(
      tgts,
      grid_yr[1L, , drop = FALSE],
      pats
    ),
    class = "whep_polity_preparation"
  )
  # Non-overlapping coordinates in yearly grid abort
  testthat::expect_error(
    whep:::.check_polity_pattern_coverage(
      tgts,
      dplyr::mutate(grid_yr, lon = 9.25),
      pats
    ),
    class = "whep_polity_preparation"
  )

  # Interval grid branch (.count_missing_interval_cov): valid_from/valid_to, NA, static
  grid_vf <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    polity_code = "AAA",
    valid_from = NA_integer_,
    valid_to = NA_integer_,
    cell_area_frac = 1
  )
  testthat::expect_no_error(
    whep:::.check_polity_pattern_coverage(tgts, grid_vf, pats)
  )
  grid_static <- dplyr::select(grid_vf, -"valid_from", -"valid_to")
  testthat::expect_no_error(
    whep:::.check_polity_pattern_coverage(tgts, grid_static, pats)
  )
  # Half-open end_year == 1901 leaves 1901 uncovered
  grid_half <- dplyr::mutate(grid_static, from_year = 1800L, to_year = 1901L)
  testthat::expect_error(
    whep:::.check_polity_pattern_coverage(tgts, grid_half, pats),
    class = "whep_polity_preparation"
  )
  # Zero cell_area_frac is treated as uncovered
  grid_zero <- dplyr::mutate(grid_static, cell_area_frac = 0)
  testthat::expect_error(
    whep:::.check_polity_pattern_coverage(tgts, grid_zero, pats),
    class = "whep_polity_preparation"
  )
  # All-zero harvested_area_ha skips pattern coverage even with empty patterns
  zero_tgts <- dplyr::mutate(tgts, harvested_area_ha = 0)
  testthat::expect_no_error(
    whep:::.check_polity_pattern_coverage(zero_tgts, grid_zero, pats[0L, ])
  )
})

testthat::test_that("validation aborts, metadata conflicts, faostat filtering, data.table parity, and full parquet write", {
  base <- .polity_preparation_data()

  # Invalid method and source_format abort via rlang::arg_match
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(base, method = "other"),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(
      base,
      method = "luh2",
      source_format = "other"
    ),
    class = "rlang_error"
  )

  # .check_polity_preparation rejects non-list data and invalid input_revisions
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(NULL, method = "luh2"),
    class = "whep_polity_preparation"
  )
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(123, method = "luh2"),
    class = "whep_polity_preparation"
  )
  for (bad_rev in list("", "   ", NA_character_, 1L, c("a", "b"))) {
    d_rev <- base
    d_rev$input_revisions$luh2 <- bad_rev
    testthat::expect_error(
      whep::prepare_polity_crop_inputs(d_rev, method = "luh2"),
      class = "whep_polity_preparation"
    )
  }
  d_nolist <- base
  d_nolist$input_revisions <- "rev-string"
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(d_nolist, method = "luh2"),
    class = "whep_polity_preparation"
  )

  # Physical measure & duplicate guards
  d_irrig_over <- base
  d_irrig_over$luh2$irrig_ha <- 150
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(d_irrig_over, method = "luh2"),
    class = "whep_polity_input_measure"
  )
  d_dup_pat <- base
  d_dup_pat$crop_patterns <- dplyr::bind_rows(
    base$crop_patterns,
    base$crop_patterns[1L, , drop = FALSE]
  )
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(d_dup_pat, method = "luh2"),
    class = "whep_polity_input_duplicate"
  )
  for (bad_hf in list(-0.1, NA_real_, Inf)) {
    d_hf <- base
    d_hf$crop_patterns$harvest_fraction[1L] <- bad_hf
    testthat::expect_error(
      whep::prepare_polity_crop_inputs(d_hf, method = "luh2"),
      class = "whep_polity_input_measure"
    )
  }

  # .native_target_metadata rejects conflicting input_* columns
  d_conf1 <- base
  d_conf1$production$area_code <- 10L
  d_conf1$production$input_area_code <- 20L
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(d_conf1, method = "luh2"),
    class = "whep_polity_preparation"
  )
  d_conf2 <- base
  d_conf2$production$polity_area_code <- 10L
  d_conf2$production$input_polity_area_code <- 20L
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(d_conf2, method = "luh2"),
    class = "whep_polity_preparation"
  )

  # .polity_faostat_inputs filters NA Element/Unit, unmapped items, checks cols,
  # and handles data.table + restricted provenance cleanly
  fao_raw <- base
  fao_raw$production <- data.table::data.table(
    `Area Code` = c(203L, 203L, 203L, 203L, 203L),
    Year = c(1900L, 1900L, 1900L, 1900L, 1900L),
    `Item Code` = c(15L, 56L, 999L, 15L, 15L),
    Element = c(
      "Area harvested",
      "Area harvested",
      "Area harvested",
      NA,
      "Area harvested"
    ),
    Unit = c("ha", "ha", "ha", "ha", "t"),
    Value = c(30, 70, 50, 10, 20),
    Flag = c("A", "E", "A", "A", "A")
  )
  fao_raw$mapping <- data.table::data.table(
    area_code = 203L,
    year_start = 1800L,
    year_end = 1949L,
    polity_code = "AAA-1800-1950"
  )
  snap_p <- serialize(fao_raw$production, NULL)
  snap_m <- serialize(fao_raw$mapping, NULL)
  fao_out <- whep::prepare_polity_crop_inputs(
    fao_raw,
    method = "mirca",
    source_format = "faostat"
  )
  testthat::expect_identical(serialize(fao_raw$production, NULL), snap_p)
  testthat::expect_identical(serialize(fao_raw$mapping, NULL), snap_m)
  testthat::expect_equal(fao_out$country_areas$harvested_area_ha, c(30, 70))

  # Missing required faostat columns abort
  fao_bad <- fao_raw
  fao_bad$production <- dplyr::select(
    tibble::as_tibble(fao_raw$production),
    -"Flag"
  )
  testthat::expect_error(
    whep::prepare_polity_crop_inputs(
      fao_bad,
      method = "luh2",
      source_format = "faostat"
    )
  )

  # data.table parity for support, luh2, and mirca inputs
  dt_phys <- base
  dt_phys$support <- data.table::as.data.table(base$support)
  dt_phys$luh2 <- data.table::as.data.table(base$luh2)
  dt_phys$mirca <- data.table::as.data.table(base$mirca)
  ref_m <- whep::prepare_polity_crop_inputs(base, method = "mirca")
  got_m <- whep::prepare_polity_crop_inputs(dt_phys, method = "mirca")
  testthat::expect_equal(got_m$country_areas, ref_m$country_areas)
  testthat::expect_equal(got_m$country_grid, ref_m$country_grid)
  testthat::expect_equal(got_m$gridded_cropland, ref_m$gridded_cropland)
  testthat::expect_equal(got_m$type_cropland, ref_m$type_cropland)

  # Restricted provenance across supported inputs (production, support, luh2,
  # crop_patterns, mirca)
  r_tag <- tibble::tibble(data_access = "restricted")
  r_prod <- base
  r_prod$production <- whep::whep_carry_access(base$production, r_tag)
  testthat::expect_identical(
    whep::whep_data_access(
      whep::prepare_polity_crop_inputs(r_prod, method = "luh2")$country_areas
    ),
    "restricted"
  )
  r_mirca <- base
  r_mirca$mirca <- whep::whep_carry_access(base$mirca, r_tag)
  testthat::expect_identical(
    whep::whep_data_access(
      whep::prepare_polity_crop_inputs(r_mirca, method = "mirca")$country_areas
    ),
    "restricted"
  )
  r_luh2 <- base
  r_luh2$luh2 <- whep::whep_carry_access(base$luh2, r_tag)
  testthat::expect_identical(
    whep::whep_data_access(
      whep::prepare_polity_crop_inputs(r_luh2, method = "mirca")$country_areas
    ),
    "restricted"
  )
  r_sup <- base
  r_sup$support <- whep::whep_carry_access(base$support, r_tag)
  testthat::expect_identical(
    whep::whep_data_access(
      whep::prepare_polity_crop_inputs(r_sup, method = "luh2")$country_grid
    ),
    "restricted"
  )
  r_pat <- base
  r_pat$crop_patterns <- whep::whep_carry_access(base$crop_patterns, r_tag)
  testthat::expect_identical(
    whep::whep_data_access(
      whep::prepare_polity_crop_inputs(r_pat, method = "luh2")$crop_patterns
    ),
    "restricted"
  )

  # Full artifact round-trip: all 5 parquet files + manifest MD5 checksums
  testthat::skip_if_not_installed("nanoparquet")
  out_dir <- withr::local_tempdir()
  written <- whep::prepare_polity_crop_inputs(
    base,
    method = "mirca",
    output_dir = out_dir
  )
  manifest <- jsonlite::read_json(
    file.path(out_dir, "polity_input_manifest.json"),
    simplifyVector = TRUE
  )
  file_map <- c(
    country_areas = "polity_country_areas.parquet",
    country_grid = "polity_country_grid.parquet",
    crop_patterns = "crop_patterns.parquet",
    gridded_cropland = "gridded_cropland.parquet",
    type_cropland = "type_cropland.parquet"
  )
  for (tbl_nm in names(file_map)) {
    fpath <- file.path(out_dir, file_map[[tbl_nm]])
    testthat::expect_true(file.exists(fpath))
    testthat::expect_identical(
      unname(tools::md5sum(fpath)),
      unname(manifest$files[[file_map[[tbl_nm]]]])
    )
    testthat::expect_equal(
      tibble::as_tibble(nanoparquet::read_parquet(fpath)),
      written[[tbl_nm]],
      tolerance = 1e-12
    )
  }
})

# Regression guards: RHS-join restricted provenance and data.table inputs ------

testthat::test_that("prepare_polity_crop_inputs propagates restricted provenance from all RHS-joined inputs", {
  base <- .polity_preparation_data()
  r_tag <- tibble::tibble(data_access = "restricted")

  # Under method = "luh2", all contributing inputs mark country_areas restricted
  for (nm in c("production", "mapping", "type_mapping", "support", "luh2")) {
    d <- base
    d[[nm]] <- whep::whep_carry_access(d[[nm]], r_tag)
    out <- whep::prepare_polity_crop_inputs(d, method = "luh2")
    testthat::expect_s3_class(out$country_areas, "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(out$country_areas),
      "restricted"
    )
  }

  # Under method = "mirca", all contributing inputs mark country_areas restricted
  for (nm in c(
    "production",
    "mapping",
    "type_mapping",
    "support",
    "luh2",
    "mirca"
  )) {
    d <- base
    d[[nm]] <- whep::whep_carry_access(d[[nm]], r_tag)
    out <- whep::prepare_polity_crop_inputs(d, method = "mirca")
    testthat::expect_s3_class(out$country_areas, "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(out$country_areas),
      "restricted"
    )
  }

  # Direct helper checks: RHS-only restricted inputs propagate provenance
  st <- whep:::.polity_source_targets(
    base$production,
    whep::whep_carry_access(base$mapping, r_tag)
  )
  testthat::expect_identical(whep::whep_data_access(st), "restricted")

  ct <- whep:::.attach_polity_crop_type(
    whep:::.polity_source_targets(base$production, base$mapping),
    whep::whep_carry_access(base$type_mapping, r_tag)
  )
  testthat::expect_identical(whep::whep_data_access(ct), "restricted")

  grid_r <- whep:::.polity_grid_year_aware(
    whep::whep_carry_access(base$support, r_tag)
  )
  wt <- whep:::.polity_weight_cells(base$luh2, grid_r, 1900L)
  testthat::expect_identical(whep::whep_data_access(wt), "restricted")

  tot_r <- whep:::.polity_luh2_totals(
    base$luh2,
    whep::whep_carry_access(base$support, r_tag),
    unique(base$type_mapping$luh2_type)
  )
  testthat::expect_identical(whep::whep_data_access(tot_r), "restricted")

  targets_pub <- whep:::.polity_source_targets(base$production, base$mapping) |>
    whep:::.attach_polity_crop_type(base$type_mapping)
  alloc <- whep:::.allocate_polity_irrigation(targets_pub, tot_r)
  testthat::expect_identical(whep::whep_data_access(alloc), "restricted")
})

testthat::test_that("prepare_polity_crop_inputs handles data.table inputs across all tables with exact parity", {
  base <- .polity_preparation_data()
  r_tag <- tibble::tibble(data_access = "restricted")
  ref_l <- whep::prepare_polity_crop_inputs(base, method = "luh2")
  ref_m <- whep::prepare_polity_crop_inputs(base, method = "mirca")

  # Each table individually as data.table
  for (nm in c(
    "crop_patterns",
    "production",
    "mapping",
    "type_mapping",
    "support",
    "luh2",
    "mirca"
  )) {
    d <- base
    d[[nm]] <- data.table::as.data.table(base[[nm]])
    snap <- serialize(d[[nm]], NULL)
    got_l <- whep::prepare_polity_crop_inputs(d, method = "luh2")
    got_m <- whep::prepare_polity_crop_inputs(d, method = "mirca")
    testthat::expect_identical(serialize(d[[nm]], NULL), snap)
    for (tbl_nm in c(
      "country_areas",
      "country_grid",
      "crop_patterns",
      "gridded_cropland",
      "type_cropland"
    )) {
      testthat::expect_s3_class(got_l[[tbl_nm]], "tbl_df")
      testthat::expect_null(attr(got_l[[tbl_nm]], ".internal.selfref"))
      testthat::expect_equal(got_l[[tbl_nm]], ref_l[[tbl_nm]])
      testthat::expect_s3_class(got_m[[tbl_nm]], "tbl_df")
      testthat::expect_null(attr(got_m[[tbl_nm]], ".internal.selfref"))
      testthat::expect_equal(got_m[[tbl_nm]], ref_m[[tbl_nm]])
    }
  }

  # All tables simultaneously as data.table, with restricted provenance preserved
  d_all <- base
  for (nm in c(
    "production",
    "mapping",
    "support",
    "luh2",
    "type_mapping",
    "crop_patterns",
    "mirca"
  )) {
    d_all[[nm]] <- data.table::as.data.table(base[[nm]])
  }
  d_all$type_mapping <- whep::whep_carry_access(d_all$type_mapping, r_tag)
  d_all$crop_patterns <- whep::whep_carry_access(d_all$crop_patterns, r_tag)

  got_all <- whep::prepare_polity_crop_inputs(d_all, method = "luh2")
  testthat::expect_identical(
    whep::whep_data_access(got_all$country_areas),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(got_all$crop_patterns),
    "restricted"
  )
  testthat::expect_null(attr(got_all$country_areas, ".internal.selfref"))
  testthat::expect_null(attr(got_all$crop_patterns, ".internal.selfref"))
  testthat::expect_equal(
    got_all$country_areas,
    whep::whep_carry_access(ref_l$country_areas, r_tag)
  )
  testthat::expect_equal(
    got_all$crop_patterns,
    whep::whep_carry_access(ref_l$crop_patterns, r_tag)
  )

  # Direct helper checks on data.table
  testthat::expect_no_error(
    whep:::.check_polity_cells(
      data.table::as.data.table(base$crop_patterns),
      c("lon", "lat", "item_prod_code"),
      "harvest_fraction"
    )
  )
  testthat::expect_no_error(
    whep:::.check_source_target_strings(
      data.table::as.data.table(base$mapping),
      c("source", "source_area_code", "polity_code")
    )
  )
})
