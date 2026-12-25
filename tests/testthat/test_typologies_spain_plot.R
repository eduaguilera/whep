.tsp_write_shapefile <- function(dir) {
  testthat::skip_if_not_installed("sf")

  make_sq <- function(x0, y0) {
    coords <- matrix(
      c(x0, y0, x0 + 1, y0, x0 + 1, y0 + 1, x0, y0 + 1, x0, y0),
      ncol = 2L,
      byrow = TRUE
    )
    sf::st_polygon(list(coords))
  }

  provs <- sf::st_sf(
    name = c("Lugo", "Soria", "La Rioja", "Álava", "Las Palmas", "Paris"),
    iso_a2 = c("ES", "ES", "ES", "ES", "ES", "FR"),
    geometry = sf::st_sfc(
      make_sq(0, 0),
      make_sq(1, 0),
      make_sq(2, 0),
      make_sq(3, 0),
      make_sq(4, 0),
      make_sq(5, 0),
      crs = 4326L
    )
  )
  shp <- file.path(dir, "spain_test.shp")
  sf::st_write(provs, shp, quiet = TRUE)
  shp
}

.tsp_fixture_inputs <- function(years = c(1900, 2000)) {
  # Four provinces spanning distinct typology branches across requested years:
  # - Lugo: Specialized cropping systems (intensive)
  # - Rioja: Semi-natural agroecosystems (renamed from "La Rioja" in shapefile)
  # - Araba: Specialized livestock systems (intensive) (renamed from "Álava")
  # - Soria: Urban systems override (pop_consumption > production_total)
  yr_flows <- function(yr) {
    tibble::tribble(
      ~year, ~province_name, ~origin,                       ~destiny,                   ~box,       ~mg_n,
      yr,    "Lugo",         "Cropland",                    "population_food",          "Cropland", 60,
      yr,    "Lugo",         "Cropland",                    "population_food_inedible", "Cropland", 20,
      yr,    "Lugo",         "Cropland",                    "livestock_rum",            "Cropland", 20,
      yr,    "Lugo",         "Outside",                     "livestock_rum",            "Cropland", 10,
      yr,    "Lugo",         "Synthetic",                   "Cropland",                 "Cropland", 60,
      yr,    "Lugo",         "Livestock",                   "Cropland",                 "Cropland", 20,
      yr,    "Lugo",         "Fixation",                    "Cropland",                 "Cropland", 20,
      yr,    "Rioja",        "semi_natural_agroecosystems", "livestock_rum",            "Pasture",  90,
      yr,    "Rioja",        "Cropland",                    "population_food",          "Cropland", 10,
      yr,    "Araba",        "Outside",                     "livestock_mono",           "Livestock", 80,
      yr,    "Araba",        "Cropland",                    "livestock_mono",           "Cropland", 10,
      yr,    "Araba",        "semi_natural_agroecosystems", "livestock_rum",            "Pasture",  10,
      yr,    "Araba",        "Livestock",                   "export",                   "Livestock", 50,
      yr,    "Araba",        "Livestock",                   "Cropland",                 "Cropland", 10,
      yr,    "Soria",        "Outside",                     "population_food",          "Cropland", 120,
      yr,    "Soria",        "Cropland",                    "population_food",          "Cropland", 30,
      yr,    "Soria",        "Cropland",                    "population_food_inedible", "Cropland", 50
    )
  }

  yr_stock <- function(yr) {
    # Repeated per-product rows for Lugo Pigs verify deduplication in LU calc.
    tibble::tribble(
      ~Year, ~Province_name, ~Livestock_cat, ~item_prod, ~Stock_Number,
      yr,    "Lugo",         "Pigs",         "Pigmeat",  200,
      yr,    "Lugo",         "Pigs",         "Lard",     200,
      yr,    "Rioja",        "Sheep",        "Mutton",   100,
      yr,    "Araba",        "Cattle_milk",  "Milk",     500,
      yr,    "Soria",        "Sheep",        "Mutton",   50
    )
  }

  yr_npp <- function(yr) {
    # Non-cropland rows enter Area_ha (Livestock_density), not crop_productivity.
    tibble::tribble(
      ~Year, ~Province_name, ~LandUse,   ~Prod_MgN, ~Area_ygpit_ha,
      yr,    "Lugo",         "Cropland", 100,       1000,
      yr,    "Lugo",         "Forest",   50,        1000,
      yr,    "Rioja",        "Cropland", 5,         1000,
      yr,    "Araba",        "Cropland", 10,        500,
      yr,    "Araba",        "Pasture",  20,        500,
      yr,    "Soria",        "Cropland", 0,         0
    )
  }

  list(
    flows = dplyr::bind_rows(lapply(years, yr_flows)),
    stock = dplyr::bind_rows(lapply(years, yr_stock)),
    npp = dplyr::bind_rows(lapply(years, yr_npp))
  )
}

testthat::test_that("create_typo_ts_plot aborts cleanly when shapefile_path is missing", {
  missing_path <- file.path(withr::local_tempdir(), "does_not_exist.shp")
  testthat::expect_error(
    whep:::create_typo_ts_plot(
      n_prov_destiny = tibble::tibble(),
      shapefile_path = missing_path,
      benchmark_years = 2000
    ),
    "Provinces shapefile not found"
  )
})

testthat::test_that("create_typo_ts_plot computes exact indicators, shares, and typologies offline", {
  testthat::skip_if_not_installed("ggplot2")
  testthat::skip_if_not_installed("ggpattern")
  testthat::skip_if_not_installed("patchwork")
  testthat::skip_if_not_installed("sf")

  tmp <- withr::local_tempdir()
  shp <- .tsp_write_shapefile(tmp)
  fx <- .tsp_fixture_inputs()

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) {
        fx$stock
      } else if (identical(alias, "npp_ygpit")) {
        fx$npp
      } else {
        cli::cli_abort("Unexpected pin read: {alias}")
      }
    },
    .package = "whep"
  )

  res <- whep:::create_typo_ts_plot(
    n_prov_destiny = fx$flows,
    shapefile_path = shp,
    benchmark_years = c(1900, 2000),
    out_dir = NULL
  )

  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_identical(nrow(res), 8L)
  testthat::expect_false(anyNA(res))

  y2000 <- dplyr::filter(res, .data$year == 2000)

  # Lugo: deduplicated LU = 200 * 0.3 = 60, total area = 2000 -> density 0.03;
  # crop productivity uses Cropland only = 100 / 1000 * 1000 = 100.
  lugo <- dplyr::filter(y2000, .data$province_name == "Lugo")
  testthat::expect_equal(lugo$LU_total, 60)
  testthat::expect_equal(lugo$Area_ha, 2000)
  testthat::expect_equal(lugo$Livestock_density, 0.03)
  testthat::expect_equal(lugo$crop_productivity, 100)
  testthat::expect_equal(lugo$pop_consumption, 60)
  testthat::expect_equal(lugo$production_total, 100)
  testthat::expect_equal(lugo$synthetic_share, 0.6)
  testthat::expect_equal(lugo$Manure_share, 0.2)
  testthat::expect_equal(lugo$imported_feed_share, 10 / 30)
  testthat::expect_equal(lugo$local_feed_share, 20 / 30)
  testthat::expect_equal(
    lugo$imported_feed_share + lugo$local_feed_share,
    1
  )
  testthat::expect_identical(
    lugo$Typology_base,
    "Specialized cropping systems (intensive)"
  )
  testthat::expect_identical(lugo$Typology, lugo$Typology_base)

  # Rioja: semi-natural production exceeds cropland production.
  rioja <- dplyr::filter(y2000, .data$province_name == "Rioja")
  testthat::expect_identical(
    rioja$Typology_base,
    "Semi-natural agroecosystems"
  )
  testthat::expect_identical(rioja$Typology, "Semi-natural agroecosystems")

  # Araba: high LU density (500 / 1000 = 0.5 > 0.3), high imported feed (0.8),
  # low semi-natural feed (0.1) -> specialized livestock intensive.
  araba <- dplyr::filter(y2000, .data$province_name == "Araba")
  testthat::expect_equal(araba$Livestock_density, 0.5)
  testthat::expect_equal(araba$imported_feed_share, 0.8)
  testthat::expect_equal(araba$local_feed_share, 0.2)
  testthat::expect_equal(araba$feed_from_seminatural_share, 0.1)
  testthat::expect_equal(
    araba$imported_feed_share + araba$local_feed_share,
    1
  )
  testthat::expect_lte(
    araba$feed_from_seminatural_share,
    araba$local_feed_share
  )
  testthat::expect_identical(
    araba$Typology_base,
    "Specialized livestock systems (intensive)"
  )
  testthat::expect_identical(araba$Typology, araba$Typology_base)

  # Soria: zero Area_ha yields finite 0 density and 0 shares (not Inf/NaN);
  # pop_consumption (150) > production_total (80) overrides Typology to Urban
  # while keeping Typology_base intact.
  soria <- dplyr::filter(y2000, .data$province_name == "Soria")
  testthat::expect_equal(soria$Livestock_density, 0)
  testthat::expect_equal(soria$crop_productivity, 0)
  testthat::expect_equal(soria$imported_feed_share, 0)
  testthat::expect_equal(soria$pop_consumption, 150)
  testthat::expect_equal(soria$production_total, 80)
  testthat::expect_identical(soria$Typology, "Urban systems")
  testthat::expect_false(identical(soria$Typology_base, "Urban systems"))
})

testthat::test_that("create_typo_ts_plot builds expected patchwork panels, legend, and dimensions", {
  testthat::skip_if_not_installed("ggplot2")
  testthat::skip_if_not_installed("ggpattern")
  testthat::skip_if_not_installed("patchwork")
  testthat::skip_if_not_installed("sf")

  tmp <- withr::local_tempdir()
  shp <- .tsp_write_shapefile(tmp)
  fx <- .tsp_fixture_inputs()
  cap <- rlang::env()

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) fx$stock else fx$npp
    },
    .package = "whep"
  )
  testthat::local_mocked_bindings(
    ggsave = function(filename, plot, width, height, dpi, ...) {
      cap$filename <- filename
      cap$plot <- plot
      cap$width <- width
      cap$height <- height
      cap$dpi <- dpi
      invisible(filename)
    },
    .package = "ggplot2"
  )

  # Default ncols = ceiling(sqrt(2)) = 2 -> n_rows = 1, width = 9, height = 7.5.
  whep:::create_typo_ts_plot(
    n_prov_destiny = fx$flows,
    shapefile_path = shp,
    benchmark_years = c(1900, 2000),
    ncols = NULL,
    out_dir = tmp
  )

  testthat::expect_s3_class(cap$plot, "patchwork")
  testthat::expect_identical(
    cap$filename,
    file.path(tmp, "typologies_spain.png")
  )
  testthat::expect_equal(cap$width, 9)
  testthat::expect_equal(cap$height, 7.5)
  testthat::expect_equal(cap$dpi, 300)
  testthat::expect_identical(
    cap$plot$patches$annotation$title,
    "Typologies in Spain (1900-2000)"
  )

  # Each year panel carries cleaned ES provinces only (Paris and Las Palmas
  # filtered out) and marks Urban systems with stripe pattern.
  combined <- cap$plot[[1L]]
  testthat::expect_identical(combined[[1L]]$labels$title, "Year 1900")
  testthat::expect_identical(combined[[2L]]$labels$title, "Year 2000")

  panel_data <- combined[[1L]]$data
  testthat::expect_setequal(
    panel_data$name_clean,
    c("Lugo", "Rioja", "Araba", "Soria")
  )
  testthat::expect_false("Las_Palmas" %in% panel_data$name_clean)
  testthat::expect_false("Paris" %in% panel_data$name_clean)
  testthat::expect_identical(
    panel_data$pattern_type[panel_data$name_clean == "Soria"],
    "stripe"
  )
  testthat::expect_true(all(
    panel_data$pattern_type[panel_data$name_clean != "Soria"] == "none"
  ))

  # Legend carries all 10 typology levels, rect + stripe + text layers, and 8
  # stripe segments for the Urban systems swatch.
  legend <- cap$plot[[2L]]
  testthat::expect_identical(nrow(legend$data), 10L)
  testthat::expect_true("Urban systems" %in% legend$data$Typology)
  testthat::expect_identical(length(legend$layers), 3L)
  testthat::expect_identical(nrow(legend$layers[[2L]]$data), 8L)
  testthat::expect_true(all(
    grepl("^#[0-9A-Fa-f]{6}$", legend$data$Color)
  ))

  # Explicit single-year run updates title and dimensions cleanly.
  whep:::create_typo_ts_plot(
    n_prov_destiny = fx$flows,
    shapefile_path = shp,
    benchmark_years = 2000,
    ncols = NULL,
    out_dir = tmp
  )
  testthat::expect_identical(
    cap$plot$patches$annotation$title,
    "Typologies in Spain (2000-2000)"
  )
  testthat::expect_equal(cap$width, 4.5)
  testthat::expect_equal(cap$height, 7.5)
})

testthat::test_that("create_typo_ts_plot invokes create_n_prov_destiny when NULL and writes PNG", {
  testthat::skip_if_not_installed("ggplot2")
  testthat::skip_if_not_installed("ggpattern")
  testthat::skip_if_not_installed("patchwork")
  testthat::skip_if_not_installed("sf")

  tmp <- withr::local_tempdir()
  shp <- .tsp_write_shapefile(tmp)
  fx <- .tsp_fixture_inputs()
  called <- rlang::env(n = 0L)

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())

  testthat::local_mocked_bindings(
    create_n_prov_destiny = function() {
      called$n <- called$n + 1L
      fx$flows
    },
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) fx$stock else fx$npp
    },
    .package = "whep"
  )

  out_dir <- file.path(tmp, "nested", "maps")
  res <- whep:::create_typo_ts_plot(
    n_prov_destiny = NULL,
    shapefile_path = shp,
    benchmark_years = 2000,
    out_dir = out_dir
  )

  testthat::expect_identical(called$n, 1L)
  testthat::expect_identical(nrow(res), 8L)
  png_path <- file.path(out_dir, "typologies_spain.png")
  testthat::expect_true(file.exists(png_path))
  testthat::expect_gt(file.info(png_path)$size, 0)
})

testthat::test_that("create_typo_ts_plot renders multi-year single-column and multi-column layouts", {
  testthat::skip_if_not_installed("ggplot2")
  testthat::skip_if_not_installed("ggpattern")
  testthat::skip_if_not_installed("patchwork")
  testthat::skip_if_not_installed("sf")

  tmp <- withr::local_tempdir()
  shp <- .tsp_write_shapefile(tmp)
  fx <- .tsp_fixture_inputs(years = c(1900, 2000, 2020))

  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())

  testthat::local_mocked_bindings(
    whep_read_file = function(alias, ...) {
      if (identical(alias, "stock_prod_ygps")) fx$stock else fx$npp
    },
    .package = "whep"
  )

  out_nc1 <- file.path(tmp, "ncols1_2yr")
  res_nc1 <- whep:::create_typo_ts_plot(
    n_prov_destiny = fx$flows,
    shapefile_path = shp,
    benchmark_years = c(1900, 2000),
    ncols = 1,
    out_dir = out_nc1
  )
  testthat::expect_s3_class(res_nc1, "tbl_df")
  png_nc1 <- file.path(out_nc1, "typologies_spain.png")
  testthat::expect_true(file.exists(png_nc1))
  testthat::expect_gt(file.info(png_nc1)$size, 0)

  cap <- rlang::env()
  testthat::local_mocked_bindings(
    ggsave = function(filename, plot, width, height, dpi, ...) {
      cap$plot <- plot
      cap$width <- width
      cap$height <- height
      invisible(filename)
    },
    .package = "ggplot2"
  )

  cases <- list(
    list(years = 2000, ncols = 1, n_rows = 1),
    list(years = c(1900, 2000), ncols = 1, n_rows = 2),
    list(years = c(1900, 2000, 2020), ncols = 1, n_rows = 3),
    list(years = c(1900, 2000, 2020), ncols = 2, n_rows = 2),
    list(years = c(1900, 2000, 2020), ncols = 3, n_rows = 1)
  )

  purrr::walk(cases, function(cs) {
    whep:::create_typo_ts_plot(
      n_prov_destiny = fx$flows,
      shapefile_path = shp,
      benchmark_years = cs$years,
      ncols = cs$ncols,
      out_dir = tmp
    )

    grob <- patchwork::patchworkGrob(cap$plot)
    testthat::expect_s3_class(grob, "gtable")
    testthat::expect_equal(cap$width, cs$ncols * 4.5)
    testthat::expect_equal(cap$height, cs$n_rows * 3.5 + 4)

    combined <- cap$plot[[1L]]
    panel_titles <- vapply(
      seq_along(cs$years),
      function(i) combined[[i]]$labels$title,
      character(1)
    )
    testthat::expect_identical(panel_titles, paste("Year", cs$years))
    testthat::expect_identical(nrow(cap$plot[[2L]]$data), 10L)
  })
})
