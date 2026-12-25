.reporting_test_rect <- function(xmin, xmax) {
  sf::st_polygon(list(cbind(
    c(xmin, xmax, xmax, xmin, xmin),
    c(45.1, 45.1, 45.2, 45.2, 45.1)
  )))
}

.reporting_test_geoms <- function(overlap = FALSE) {
  sf::st_sf(
    polity_code = c("AAA-2000-2020", "BBB-2000-2020"),
    start_year = 2000L,
    end_year = 2020L,
    polity_type = c("national", "subnational"),
    area_code = c(1L, NA_integer_),
    geometry = sf::st_sfc(
      .reporting_test_rect(10.1, 10.2),
      .reporting_test_rect(if (overlap) 10.1 else 10.2, 10.3),
      crs = 4326
    )
  )
}

.reporting_test_inventory <- function() {
  tibble::tribble(
    ~source, ~year, ~reporting_polity_code,
    "fixture", 2010L, "AAA-2000-2020"
  )
}

.reporting_test_domain <- function(x) {
  sf::st_sf(
    domain_source = "fixture-complete-domain",
    year = 2010L,
    geometry = sf::st_union(x)
  )
}

testthat::test_that("reporting subset preserves the complete border domain", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  b <- suppressWarnings(whep::build_reporting_support(
    .reporting_test_inventory(),
    .reporting_test_domain(x),
    x,
    layers = list(
      water = tibble::tibble(lon = 10.25, lat = 45.25, water_frac = 0),
      ice = sf::st_sf(
        geometry = sf::st_sfc(
          .reporting_test_rect(10.8, 10.9),
          crs = 4326
        )
      )
    )
  ))
  s <- whep::read_reporting_support(b)
  testthat::expect_equal(nrow(b$canonical_geometries), 2L)
  testthat::expect_gt(s$domain_land_area_ha, s$land_area_ha)
  grid <- whep::read_level_country_grid(support = b)
  testthat::expect_equal(
    grid$cell_area_frac,
    s$land_area_ha / s$domain_land_area_ha
  )
  testthat::expect_lt(grid$cell_area_frac, 1)
  testthat::expect_gt(b$audit$unrepresented_land_ha, 0)
})

testthat::test_that("native support ignores source-code annotations", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  domain <- .reporting_test_domain(x)
  a <- suppressWarnings(whep::build_reporting_support(
    .reporting_test_inventory(),
    domain,
    x
  ))
  x$area_code <- c(NA_integer_, 999L)
  b <- suppressWarnings(whep::build_reporting_support(
    .reporting_test_inventory(),
    domain,
    x
  ))
  cols <- c("polity_code", "polity_area_ha", "domain_land_area_ha")
  testthat::expect_equal(a$support[cols], b$support[cols])
})

testthat::test_that("small coastal overlap cannot masquerade as partition", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms(TRUE)
  inventory <- dplyr::bind_rows(
    .reporting_test_inventory(),
    dplyr::mutate(
      .reporting_test_inventory(),
      reporting_polity_code = "BBB-2000-2020"
    )
  )
  testthat::expect_error(
    whep::build_reporting_support(inventory, .reporting_test_domain(x), x),
    class = "whep_reporting_overlap"
  )
})

testthat::test_that("declared alternatives remain recoverable", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms(TRUE)
  inventory <- tibble::tribble(
    ~source, ~year, ~reporting_polity_code, ~use, ~basis,
    "fixture", 2010L, "AAA-2000-2020", "reporting", "source territory",
    "fixture", 2010L, "BBB-2000-2020", "alternative", "separate total"
  )
  b <- suppressWarnings(whep::build_reporting_support(
    inventory,
    .reporting_test_domain(x),
    x
  ))
  testthat::expect_equal(nrow(b$inventory), 2L)
  testthat::expect_equal(nrow(b$canonical_geometries), 2L)
  testthat::expect_identical(unique(b$support$polity_code), "AAA-2000-2020")
})

testthat::test_that("inventory failures are explicit before geographic filtering", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  domain <- .reporting_test_domain(x)
  inventory <- .reporting_test_inventory()
  purrr::walk(list(2010.5, NA_real_, Inf, "2010"), function(year) {
    bad <- inventory
    bad$year <- year
    testthat::expect_error(
      whep::build_reporting_support(bad, domain, x),
      class = "whep_reporting_inventory"
    )
  })
  bad <- inventory
  bad$reporting_polity_code <- "UNKNOWN"
  testthat::expect_error(
    whep::build_reporting_support(bad, domain, x),
    class = "whep_reporting_geometry"
  )
  bad <- inventory
  bad$year <- 1999L
  testthat::expect_error(
    whep::build_reporting_support(bad, domain, x),
    class = "whep_reporting_geometry"
  )
  bad <- inventory
  bad$use <- "alternative"
  testthat::expect_error(
    whep::build_reporting_support(bad, domain, x),
    class = "whep_reporting_policy"
  )
  testthat::expect_error(
    whep::read_reporting_support(tibble::tibble()),
    class = "whep_reporting_bundle"
  )
})

testthat::test_that("missing domain and geometries never become zero coverage", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  inventory <- .reporting_test_inventory()
  domain <- .reporting_test_domain(x)
  bad_domain <- domain
  bad_domain$domain_source <- NA_character_
  testthat::expect_error(
    whep::build_reporting_support(inventory, bad_domain, x),
    class = "whep_reporting_domain"
  )
  narrow <- .reporting_test_domain(x[2, ])
  testthat::expect_error(
    whep::build_reporting_support(inventory, narrow, x),
    class = "whep_reporting_outside"
  )
  sf::st_geometry(x)[1] <- sf::st_sfc(sf::st_polygon(), crs = 4326)
  testthat::expect_error(
    whep::build_reporting_support(inventory, domain, x),
    class = "whep_reporting_geometry"
  )
})

testthat::test_that("source alternatives preserve historical subnational units", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  x$area_code <- NA_integer_
  inventory <- .reporting_test_inventory()
  inventory$reporting_polity_code <- "BBB-2000-2020"
  b <- suppressWarnings(whep::build_reporting_support(
    inventory,
    .reporting_test_domain(x),
    x
  ))
  testthat::expect_equal(unique(b$support$polity_code), "BBB-2000-2020")
  testthat::expect_equal(unique(b$support$layers_supplied), "none")
  testthat::expect_equal(
    sf::st_as_binary(sf::st_geometry(x)),
    sf::st_as_binary(sf::st_geometry(b$canonical_geometries))
  )
})

testthat::test_that("physical denominator cannot be forged below supplied land", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  b <- suppressWarnings(whep::build_reporting_support(
    .reporting_test_inventory(),
    .reporting_test_domain(x),
    x
  ))
  b$support$domain_land_area_ha <- b$support$land_area_ha / 2
  testthat::expect_error(
    whep:::.polity_grid_year_aware(b$support),
    class = "whep_reporting_denominator"
  )
})

testthat::test_that("default native reader does not certify an old unlabeled pin", {
  testthat::local_mocked_bindings(
    read_polycell_support = function(...) {
      tibble::tibble(
        lon = 10.25,
        lat = 45.25,
        polity_code = "AAA-2000-2020",
        start_year = 2000L,
        end_year = 2020L,
        cell_area_ha = 100,
        land_area_ha = 50
      )
    }
  )
  testthat::expect_error(
    whep::read_level_country_grid(geographic_key = "polity"),
    class = "whep_reporting_uncertified"
  )
})

testthat::test_that("overlap diagnostics identify identities and affected area", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms(TRUE)
  inventory <- tibble::tibble(
    source = "fixture",
    year = 2010L,
    reporting_polity_code = x$polity_code
  )
  err <- tryCatch(
    whep::build_reporting_support(inventory, .reporting_test_domain(x), x),
    whep_reporting_overlap = identity
  )
  testthat::expect_equal(err$overlap$left, x$polity_code[1])
  testthat::expect_equal(err$overlap$right, x$polity_code[2])
  testthat::expect_gt(err$overlap$overlap_ha, 0)
})


testthat::test_that("physical domain is bound to its declared source year", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  domain <- .reporting_test_domain(x)
  domain$year <- 2009L
  testthat::expect_error(
    whep::build_reporting_support(.reporting_test_inventory(), domain, x),
    class = "whep_reporting_domain"
  )
})

testthat::test_that("serialized bundles preserve canonical footprints", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  b <- suppressWarnings(whep::build_reporting_support(
    .reporting_test_inventory(),
    .reporting_test_domain(x),
    x
  ))
  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(b, path)
  testthat::expect_equal(
    whep::read_reporting_support(path, require_layers = FALSE),
    b$support
  )
  broken <- b
  broken$domain <- NULL
  testthat::expect_error(
    whep::read_reporting_support(broken),
    class = "whep_reporting_bundle"
  )
})

testthat::test_that("supplied water and ice use the independent domain", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  layers <- list(
    water = tibble::tibble(lon = 10.25, lat = 45.25, water_frac = 0.01),
    ice = sf::st_sf(
      geometry = sf::st_sfc(
        .reporting_test_rect(10.11, 10.12),
        crs = 4326
      )
    )
  )
  b <- whep::build_reporting_support(
    .reporting_test_inventory(),
    .reporting_test_domain(x),
    x,
    layers
  )
  s <- b$support
  testthat::expect_gt(s$inland_water_ha, 0)
  testthat::expect_gt(s$ice_area_ha, 0)
  testthat::expect_equal(
    s$land_area_ha + s$inland_water_ha + s$ice_area_ha,
    s$polity_area_ha
  )
  testthat::expect_lt(s$land_area_ha, s$domain_land_area_ha)
  testthat::expect_silent(whep:::.check_polycell_layers(s, TRUE, "fixture"))
  testthat::expect_equal(
    b$audit$unrepresented_land_ha,
    s$domain_land_area_ha - s$land_area_ha
  )
})

testthat::test_that("recoverable footprint layer cannot become a partition", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms(TRUE)
  inventory <- tibble::tribble(
    ~source, ~year, ~reporting_polity_code, ~use, ~basis,
    "fixture", 2010L, "AAA-2000-2020", "reporting", "source territory",
    "fixture", 2010L, "BBB-2000-2020", "alternative", "separate total"
  )
  b <- suppressWarnings(whep::build_reporting_support(
    inventory,
    .reporting_test_domain(x),
    x
  ))
  footprints <- whep::read_reporting_support(
    b,
    role = "footprints",
    require_layers = FALSE
  )
  testthat::expect_setequal(footprints$polity_code, x$polity_code)
  testthat::expect_true(all(footprints$support_role == "overlap"))
  testthat::expect_error(
    whep::read_level_country_grid(
      support = footprints,
      geographic_key = "polity"
    ),
    class = "whep_polity_grid_role"
  )
})

testthat::test_that("native geometry intervals validate before integer coercion", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  domain <- .reporting_test_domain(x)
  x$start_year[1] <- 2000.5
  testthat::expect_error(
    whep::build_reporting_support(
      .reporting_test_inventory(),
      domain,
      x
    ),
    class = "whep_reporting_geometry"
  )
  x$start_year <- c(2000, 2000.5)
  testthat::expect_s3_class(
    suppressWarnings(whep::build_reporting_support(
      .reporting_test_inventory(),
      domain,
      x
    )),
    "whep_reporting_support"
  )
})

testthat::test_that("claim diagnostics are invariant to swapped source codes", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms(TRUE)
  inventory <- tibble::tibble(
    source = "fixture",
    year = 2010L,
    reporting_polity_code = x$polity_code
  )
  domain <- .reporting_test_domain(x)
  before <- tryCatch(
    whep::build_reporting_support(inventory, domain, x),
    whep_reporting_overlap = identity
  )
  x$area_code <- c(NA_integer_, 1L)
  after <- tryCatch(
    whep::build_reporting_support(inventory, domain, x),
    whep_reporting_overlap = identity
  )
  testthat::expect_equal(before$overlap, after$overlap)
  inventory$use <- c("reporting", "alternative")
  inventory$basis <- "explicit source alternative"
  b <- suppressWarnings(whep::build_reporting_support(inventory, domain, x))
  testthat::expect_lt(
    sum(b$footprints$polity_area_ha),
    unique(b$footprints$cell_area_ha)
  )
})

testthat::test_that("concentrated ice cannot strand supplied domain water", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  inventory <- tibble::tibble(
    source = "fixture",
    year = 2010L,
    reporting_polity_code = x$polity_code
  )
  domain <- .reporting_test_domain(x)
  dry <- suppressWarnings(whep::build_reporting_support(inventory, domain, x))
  area <- unique(dry$support$domain_area_ha)
  cell <- unique(dry$support$cell_area_ha)
  layers <- list(
    water = tibble::tibble(
      lon = 10.25,
      lat = 45.25,
      water_frac = 0.5 * area / cell
    ),
    ice = sf::st_sf(
      geometry = sf::st_sfc(
        .reporting_test_rect(10.1, 10.18),
        crs = 4326
      )
    )
  )
  b <- whep::build_reporting_support(inventory, domain, x, layers)
  testthat::expect_equal(sum(b$support$inland_water_ha), 0.5 * area)
  testthat::expect_equal(
    sum(b$support$land_area_ha),
    unique(b$support$domain_land_area_ha)
  )
  testthat::expect_silent(whep::read_level_country_grid(
    support = b,
    geographic_key = "polity"
  ))
})

testthat::test_that("persisted footprint membership and years are validated", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  b <- suppressWarnings(whep::build_reporting_support(
    .reporting_test_inventory(),
    .reporting_test_domain(x),
    x
  ))
  broken <- b
  broken$footprints <- NULL
  testthat::expect_error(
    whep::read_reporting_support(broken, "footprints"),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$support$polity_code <- "UNKNOWN"
  testthat::expect_error(
    whep::read_reporting_support(broken),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$footprints$start_year <- 2010.5
  testthat::expect_error(
    whep::read_reporting_support(broken, "footprints"),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$inventory$year <- 2009L
  testthat::expect_error(
    whep::read_reporting_support(broken),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$support$source <- "other-source"
  testthat::expect_error(
    whep::read_reporting_support(broken),
    class = "whep_reporting_bundle"
  )
})

testthat::test_that("canonical whole Germany survives derived domain union", {
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_not_installed("terra")
  x <- whep::get_polity_geometries(c(
    "DEU-1949-1990",
    "F77-1949-1990",
    "F78-1949-1990"
  ))
  domain <- x
  domain$domain_source <- "packaged whole and divided Germany"
  domain$year <- 1960L
  inventory <- tibble::tibble(
    source = "fixture",
    year = 1960L,
    reporting_polity_code = "DEU-1949-1990"
  )
  b <- suppressWarnings(whep::build_reporting_support(inventory, domain, x))
  testthat::expect_identical(unique(b$support$polity_code), "DEU-1949-1990")
  testthat::expect_equal(
    sf::st_as_binary(sf::st_geometry(b$canonical_geometries)),
    sf::st_as_binary(sf::st_geometry(x))
  )
  # Derived union containment must stay on s2 without invalid-WKB terra
  # fallback or sliver inflation (#1823).
  testthat::expect_identical(nrow(b$geometry_checks$containment), 0L)

  # Direct containment check against pre-unioned physical domain also stays
  # on s2 without terra fallback, while genuine outside area still aborts.
  canonical_deu <- whep:::.rs_canonical(x, whep:::.rs_inventory(inventory))
  direct_check <- whep:::.rs_check_domain(canonical_deu, b$physical_domain)
  testthat::expect_true(all(direct_check$area_engine == "s2"))
  testthat::expect_true(all(
    direct_check$polity_area_ha <= whep:::.pcs_area_floor_ha()
  ))

  divided_domain <- x[x$polity_code != "DEU-1949-1990", ]
  divided_domain$domain_source <- "divided Germany only"
  divided_domain$year <- 1960L
  testthat::expect_error(
    whep::build_reporting_support(inventory, divided_domain, x),
    class = "whep_reporting_outside"
  )
})

testthat::test_that("supplied water demand retains excess outside physical capacity", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  inventory <- tibble::tibble(
    source = "fixture",
    year = 2010L,
    reporting_polity_code = x$polity_code
  )
  b <- suppressWarnings(whep::build_reporting_support(
    inventory,
    .reporting_test_domain(x),
    x,
    list(water = tibble::tibble(lon = 10.25, lat = 45.25, water_frac = 1))
  ))
  physical <- b$domain_support
  testthat::expect_equal(
    physical$inland_water_ha + physical$water_excess_ha,
    physical$cell_area_ha
  )
  testthat::expect_gt(physical$water_excess_ha, 0)
  testthat::expect_equal(
    b$audit$domain_water_excess_ha,
    physical$water_excess_ha
  )
  testthat::expect_equal(
    sum(b$support$inland_water_ha),
    physical$inland_water_ha
  )
  testthat::expect_true(all(
    b$support$water_spatial_method == "uniform_ice_free_area"
  ))
})

testthat::test_that("geometry-only bundles require an explicit layer opt-out", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  b <- suppressWarnings(whep::build_reporting_support(
    .reporting_test_inventory(),
    .reporting_test_domain(x),
    x
  ))
  testthat::expect_error(
    whep::read_reporting_support(b),
    class = "whep_polycell_absent_layers"
  )
  testthat::expect_error(
    whep::read_level_country_grid(
      support = b,
      geographic_key = "polity"
    ),
    class = "whep_polycell_absent_layers"
  )
  testthat::expect_equal(
    whep::read_reporting_support(b, require_layers = FALSE),
    b$support
  )
})

testthat::test_that("domain provenance and physical component totals survive reads", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  b <- suppressWarnings(whep::build_reporting_support(
    .reporting_test_inventory(),
    .reporting_test_domain(x),
    x
  ))
  broken <- b
  broken$domain$domain_source <- NULL
  testthat::expect_error(
    whep::read_reporting_support(broken, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$domain_support$start_year <- 2010.5
  testthat::expect_error(
    whep::read_reporting_support(broken, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$domain_support$inland_water_ha <- 42
  testthat::expect_error(
    whep::read_reporting_support(broken, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
})

testthat::test_that("numerical closure retains domain and genuinely unrepresented land", {
  x <- tibble::tribble(
    ~cell_id, ~polity_code, ~land_area_ha, ~domain_land_area_ha,
    1L, "AAA", 30, 100,
    1L, "BBB", 70 + 5e-9, 100,
    2L, "AAA", 30, 100,
    2L, "BBB", 50, 100
  )
  out <- whep:::.rs_close_support(x)
  testthat::expect_identical(out$domain_land_area_ha, x$domain_land_area_ha)
  testthat::expect_identical(out$measured_land_area_ha, x$land_area_ha)
  testthat::expect_lte(sum(out$land_area_ha[out$cell_id == 1]), 100)
  testthat::expect_equal(out$land_area_ha[out$cell_id == 2], c(30, 50))
  testthat::expect_equal(sum(out$area_adjustment_ha[out$cell_id == 2]), 0)
  testthat::expect_lte(sum(out$area_adjustment_ha), whep:::.pcs_area_floor_ha())
  testthat::expect_gt(sum(out$area_adjustment_ha), 0)
  testthat::expect_setequal(out$polity_code, x$polity_code)
})

testthat::test_that("closure refuses discrepancies above existing support resolution", {
  x <- tibble::tibble(
    cell_id = 1L,
    polity_code = "AAA",
    land_area_ha = 100 + whep:::.pcs_area_floor_ha() + 1e-9,
    domain_land_area_ha = 100
  )
  testthat::expect_error(
    whep:::.rs_close_support(x),
    class = "whep_reporting_capacity"
  )
})

testthat::test_that("native geometry support requires no FAOSTAT lookup", {
  testthat::skip_if_not_installed("sf")
  testthat::local_mocked_bindings(
    .polity_reporting_area_code = function(...) {
      cli::cli_abort("FAOSTAT lookup forbidden")
    }
  )
  x <- .reporting_test_geoms()
  x$area_code <- NULL
  testthat::expect_s3_class(
    suppressWarnings(whep::build_reporting_support(
      .reporting_test_inventory(),
      .reporting_test_domain(x),
      x
    )),
    "whep_reporting_support"
  )
})

testthat::test_that("persisted row denominators and layer provenance match domain cells", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  b <- suppressWarnings(whep::build_reporting_support(
    .reporting_test_inventory(),
    .reporting_test_domain(x),
    x
  ))
  broken <- b
  broken$domain_support$polity_area_ha <- 2 * b$domain_support$polity_area_ha
  broken$domain_support$land_area_ha <- 2 * b$domain_support$land_area_ha
  broken$audit <- whep:::.rs_audit(broken$support, broken$domain_support)
  testthat::expect_error(
    whep::read_reporting_support(broken, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$domain_support$cell_id <- broken$domain_support$cell_id + 1L
  broken$audit <- whep:::.rs_audit(broken$support, broken$domain_support)
  testthat::expect_error(
    whep::read_reporting_support(broken, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$domain_support$layers_supplied <- "water+ice"
  testthat::expect_error(
    whep::read_reporting_support(broken, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$domain_support$water_excess_ha <- 1
  broken$audit <- whep:::.rs_audit(broken$support, broken$domain_support)
  testthat::expect_error(
    whep::read_reporting_support(broken, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  broken <- b
  broken$footprints$inland_water_ha <- 1
  broken$support <- whep:::.rs_close_support(broken$footprints)
  broken$support$support_role <- "partition"
  broken$audit <- whep:::.rs_audit(broken$support, broken$domain_support)
  testthat::expect_error(
    whep::read_reporting_support(broken, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  testthat::expect_identical(
    whep::read_reporting_support(b, require_layers = FALSE),
    b$support
  )
})

testthat::test_that(".rs_close_support and .rs_audit handle vectorized edge cases and access", {
  # Mix of below-capacity cell (1) and within-floor over-capacity cell (2)
  x <- tibble::tribble(
    ~cell_id, ~polity_code, ~land_area_ha, ~domain_land_area_ha, ~data_access,
    1L,       "AAA",        40,            100,                  "restricted",
    2L,       "AAA",        60 + 2e-7,     100,                  "restricted",
    2L,       "BBB",        40 + 2e-7,     100,                  "restricted"
  ) |>
    whep::whep_carry_access()
  closed <- whep:::.rs_close_support(x)
  testthat::expect_identical(whep::whep_data_access(closed), "restricted")
  testthat::expect_s3_class(closed, "whep_restricted_tbl")
  testthat::expect_null(attr(closed, ".internal.selfref"))
  testthat::expect_equal(closed$area_adjustment_ha[[1L]], 0)
  testthat::expect_identical(closed$area_adjustment_method[[1L]], "none")
  testthat::expect_lte(sum(closed$land_area_ha[2:3]), 100)
  testthat::expect_true(all(
    closed$area_adjustment_method[2:3] == "proportional_resolution_closure"
  ))

  # Non-constant domain_land_area_ha inside one cell must still abort
  bad_dom <- x
  bad_dom$domain_land_area_ha[[3L]] <- 99
  testthat::expect_error(
    whep:::.rs_close_support(bad_dom),
    class = "whep_reporting_capacity"
  )

  # .rs_audit propagates restricted provenance and drops selfref
  denom <- tibble::tribble(
    ~cell_id, ~land_area_ha, ~water_excess_ha,
    1L,       100,           0,
    2L,       100,           0,
    3L,       50,            0
  )
  aud <- whep:::.rs_audit(closed, denom)
  testthat::expect_identical(whep::whep_data_access(aud), "restricted")
  testthat::expect_null(attr(aud, ".internal.selfref"))
  testthat::expect_equal(aud$unrepresented_land_ha[[3L]], 50)
})

testthat::test_that(".rs_geom_in_wkb hash path matches empty, equal, and disjoint geometries", {
  testthat::skip_if_not_installed("sf")
  g <- sf::st_sfc(
    .reporting_test_rect(10.1, 10.2),
    .reporting_test_rect(10.2, 10.3),
    .reporting_test_rect(10.3, 10.4),
    crs = 4326
  )
  ref <- sf::st_sfc(
    .reporting_test_rect(10.2, 10.3),
    .reporting_test_rect(10.5, 10.6),
    crs = 4326
  )
  testthat::expect_identical(
    whep:::.rs_geom_in_wkb(g, ref),
    c(FALSE, TRUE, FALSE)
  )
  testthat::expect_identical(whep:::.rs_geom_in_wkb(g[0L], ref), logical(0L))
  testthat::expect_identical(
    whep:::.rs_geom_in_wkb(g, ref[0L]),
    c(FALSE, FALSE, FALSE)
  )
})

testthat::test_that("multi-cell support conserves land, water, ice, and audit totals", {
  testthat::skip_if_not_installed("sf")
  # Three disjoint rectangles across two 0.5-deg cells: [10.0,10.5] and [10.5,11.0]
  g_multi <- sf::st_sf(
    polity_code = c("P1-2000-2020", "P2-2000-2020", "P3-2000-2020"),
    start_year = 2000L,
    end_year = 2020L,
    geometry = sf::st_sfc(
      .reporting_test_rect(10.1, 10.4),
      .reporting_test_rect(10.4, 10.6),
      .reporting_test_rect(10.6, 10.9),
      crs = 4326
    )
  )
  dom_multi <- sf::st_sf(
    domain_source = "two-cell-domain",
    year = 2010L,
    geometry = sf::st_union(g_multi)
  )
  layers <- list(
    water = tibble::tribble(
      ~lon,  ~lat,  ~water_frac,
      10.25, 45.25, 0.02,
      10.75, 45.25, 0.03
    ),
    ice = sf::st_sf(
      geometry = sf::st_sfc(
        .reporting_test_rect(10.15, 10.25),
        crs = 4326
      )
    )
  )

  # Full partition: all 3 polities selected -> unrepresented land ~ 0, exact sums
  inv_full <- tibble::tibble(
    source = "fixture",
    year = 2010L,
    reporting_polity_code = g_multi$polity_code
  )
  b_full <- whep::build_reporting_support(inv_full, dom_multi, g_multi, layers)
  sup_f <- whep::read_reporting_support(b_full)
  dom_f <- b_full$domain_support
  aud_f <- b_full$audit

  testthat::expect_equal(nrow(dom_f), 2L)
  testthat::expect_equal(nrow(aud_f), 2L)
  testthat::expect_equal(
    sum(sup_f$polity_area_ha),
    sum(dom_f$polity_area_ha),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(sup_f$inland_water_ha),
    sum(dom_f$inland_water_ha),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(sup_f$ice_area_ha),
    sum(dom_f$ice_area_ha),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(sup_f$land_area_ha),
    sum(dom_f$land_area_ha),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    aud_f$reporting_land_ha + aud_f$unrepresented_land_ha,
    aud_f$domain_land_area_ha,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    aud_f$measured_reporting_land_ha - aud_f$reporting_land_ha,
    aud_f$area_adjustment_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(aud_f$reporting_land_ha),
    sum(sup_f$land_area_ha),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sup_f$measured_land_area_ha,
    pmax(sup_f$polity_area_ha - sup_f$inland_water_ha - sup_f$ice_area_ha, 0)
  )

  # Partial selection: P1 only -> cell 2 (10.75) has 0 reporting, full unrepresented
  inv_p1 <- tibble::tibble(
    source = "fixture",
    year = 2010L,
    reporting_polity_code = "P1-2000-2020"
  )
  b_p1 <- whep::build_reporting_support(inv_p1, dom_multi, g_multi, layers)
  aud_p1 <- b_p1$audit
  unrep_cell <- aud_p1[aud_p1$reporting_land_ha == 0, ]
  testthat::expect_equal(nrow(unrep_cell), 1L)
  testthat::expect_equal(
    unrep_cell$unrepresented_land_ha,
    unrep_cell$domain_land_area_ha
  )
  testthat::expect_gt(unrep_cell$unrepresented_land_ha, 0)
  testthat::expect_true(all(aud_p1$unrepresented_land_ha >= 0))

  # Full ice coverage + positive water -> zero land, positive domain excess, no NaN
  ice_all <- sf::st_sf(
    geometry = sf::st_sfc(
      sf::st_polygon(list(cbind(
        c(10.05, 10.35, 10.35, 10.05, 10.05),
        c(45.05, 45.05, 45.25, 45.25, 45.05)
      ))),
      crs = 4326
    )
  )
  x2 <- .reporting_test_geoms()
  b_ice <- whep::build_reporting_support(
    .reporting_test_inventory(),
    .reporting_test_domain(x2),
    x2,
    layers = list(
      water = tibble::tibble(lon = 10.25, lat = 45.25, water_frac = 0.2),
      ice = ice_all
    )
  )
  testthat::expect_equal(b_ice$support$land_area_ha, 0)
  testthat::expect_gt(b_ice$support$domain_water_excess_ha, 0)
  testthat::expect_true(all(is.finite(b_ice$support$water_fraction_ice_free)))
  testthat::expect_true(all(is.finite(b_ice$support$inland_water_ha)))

  if (requireNamespace("pointblank", quietly = TRUE)) {
    pointblank::expect_col_exists(
      sup_f,
      c(
        "cell_id",
        "polity_code",
        "land_area_ha",
        "domain_land_area_ha",
        "measured_land_area_ha",
        "area_adjustment_ha",
        "area_adjustment_method",
        "support_role",
        "partition_method"
      )
    )
    pointblank::expect_col_vals_gte(sup_f, "land_area_ha", 0)
    pointblank::expect_col_vals_equal(sup_f, "support_role", "partition")
    pointblank::expect_col_vals_gte(aud_f, "domain_land_area_ha", 0)
  }
})

testthat::test_that("domain union, CRS transform, determinism, mocked reader, and s2 restore hold", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  inv <- .reporting_test_inventory()
  dom_one <- .reporting_test_domain(x)

  # Overlapping domain polygons are unioned, never summed; sources concatenate
  dom_g1 <- sf::st_geometry(dom_one)[[1L]]
  dom_ov <- sf::st_sf(
    domain_source = c("dom-a", "dom-b", "dom-a"),
    year = c(2010L, 2010L, 2010L),
    geometry = sf::st_sfc(dom_g1, dom_g1, dom_g1, crs = 4326)
  )
  b_one <- suppressWarnings(whep::build_reporting_support(inv, dom_one, x))
  b_ov <- suppressWarnings(whep::build_reporting_support(inv, dom_ov, x))
  testthat::expect_equal(
    b_ov$support$domain_area_ha,
    b_one$support$domain_area_ha,
    tolerance = 1e-6
  )
  testthat::expect_identical(b_ov$support$domain_source, "dom-a;dom-b")
  testthat::expect_identical(
    attr(b_ov$physical_domain, "geometry_source"),
    "dom-a;dom-b"
  )

  # Determinism across repeated builds
  b_rep <- suppressWarnings(whep::build_reporting_support(inv, dom_one, x))
  testthat::expect_identical(b_one$support, b_rep$support)
  testthat::expect_identical(b_one$footprints, b_rep$footprints)
  testthat::expect_identical(b_one$audit, b_rep$audit)

  # Projected CRS inputs (EPSG:3857) match WGS84 areas
  b_crs <- suppressWarnings(whep::build_reporting_support(
    inv,
    sf::st_transform(dom_one, 3857),
    sf::st_transform(x, 3857)
  ))
  testthat::expect_equal(
    b_crs$support$land_area_ha,
    b_one$support$land_area_ha,
    tolerance = 1e-4
  )
  testthat::expect_equal(
    b_crs$support$domain_land_area_ha,
    b_one$support$domain_land_area_ha,
    tolerance = 1e-4
  )

  # Double whole-number year builds and round-trips through read_reporting_support
  inv_dbl <- tibble::tibble(
    source = "fixture",
    year = 2010,
    reporting_polity_code = "AAA-2000-2020"
  )
  dom_dbl <- sf::st_sf(
    domain_source = "dom-dbl",
    year = 2010,
    geometry = sf::st_union(x)
  )
  b_dbl <- suppressWarnings(whep::build_reporting_support(inv_dbl, dom_dbl, x))
  testthat::expect_identical(
    whep::read_reporting_support(b_dbl, require_layers = FALSE),
    b_dbl$support
  )

  # Half-open boundary: start_year included, end_year excluded
  inv_lo <- tibble::tibble(
    source = "fixture",
    year = 2000L,
    reporting_polity_code = "AAA-2000-2020"
  )
  dom_lo <- sf::st_sf(
    domain_source = "dom-lo",
    year = 2000L,
    geometry = sf::st_union(x)
  )
  b_lo <- suppressWarnings(whep::build_reporting_support(inv_lo, dom_lo, x))
  testthat::expect_identical(b_lo$support$start_year, 2000L)
  testthat::expect_identical(b_lo$support$end_year, 2001L)

  inv_hi <- inv_lo
  inv_hi$year <- 2020L
  dom_hi <- dom_lo
  dom_hi$year <- 2020L
  testthat::expect_error(
    whep::build_reporting_support(inv_hi, dom_hi, x),
    class = "whep_reporting_geometry"
  )

  # geometries = NULL uses mocked get_polity_geometries() offline
  testthat::local_mocked_bindings(
    get_polity_geometries = function(...) x,
    .package = "whep"
  )
  b_mock <- suppressWarnings(whep::build_reporting_support(inv, dom_one))
  testthat::expect_equal(
    b_mock$support$land_area_ha,
    b_one$support$land_area_ha
  )

  # sf::sf_use_s2() state restored after both success and error
  old_s2 <- sf::sf_use_s2()
  withr::defer(suppressMessages(sf::sf_use_s2(old_s2)))
  suppressMessages(sf::sf_use_s2(FALSE))
  suppressWarnings(whep::build_reporting_support(inv, dom_one, x))
  testthat::expect_false(sf::sf_use_s2())
  testthat::expect_error(
    whep::build_reporting_support(inv[0L, ], dom_one, x),
    class = "whep_reporting_inventory"
  )
  testthat::expect_false(sf::sf_use_s2())

  # Non-s2 fallback path in .rs_check_domain() via projected CRS (no lwgeom)
  suppressMessages(sf::sf_use_s2(old_s2))
  x_3857 <- sf::st_transform(x[1L, ], 3857)
  dom_3857_ok <- sf::st_transform(dom_one, 3857)
  dom_3857_bad <- sf::st_transform(x[2L, ], 3857)
  chk_ok <- whep:::.rs_check_domain(x_3857, dom_3857_ok)
  testthat::expect_true(all(
    chk_ok$polity_area_ha <= whep:::.pcs_area_floor_ha()
  ))
  testthat::expect_error(
    whep:::.rs_check_domain(x_3857, dom_3857_bad),
    class = "whep_reporting_outside"
  )
})

testthat::test_that("inventory, geometry, domain, and bundle validation cover all error paths", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  inv <- .reporting_test_inventory()
  dom <- .reporting_test_domain(x)

  # Inventory validation errors
  testthat::expect_error(
    whep::build_reporting_support(inv[0L, ], dom, x),
    class = "whep_reporting_inventory"
  )
  inv_2yr <- tibble::tribble(
    ~source,   ~year, ~reporting_polity_code,
    "fixture", 2010L, "AAA-2000-2020",
    "fixture", 2011L, "BBB-2000-2020"
  )
  testthat::expect_error(
    whep::build_reporting_support(inv_2yr, dom, x),
    class = "whep_reporting_inventory"
  )
  inv_2src <- inv_2yr
  inv_2src$year <- 2010L
  inv_2src$source <- c("s1", "s2")
  testthat::expect_error(
    whep::build_reporting_support(inv_2src, dom, x),
    class = "whep_reporting_inventory"
  )
  inv_dup <- dplyr::bind_rows(inv, inv)
  testthat::expect_error(
    whep::build_reporting_support(inv_dup, dom, x),
    class = "whep_reporting_inventory"
  )
  for (bad_src in list(NA_character_, "   ")) {
    b_inv <- inv
    b_inv$source <- bad_src
    testthat::expect_error(
      whep::build_reporting_support(b_inv, dom, x),
      class = "whep_reporting_inventory"
    )
  }
  for (bad_code in list(NA_character_, "  ", 123L)) {
    b_inv <- inv
    b_inv$reporting_polity_code <- bad_code
    testthat::expect_error(
      whep::build_reporting_support(b_inv, dom, x),
      class = "whep_reporting_inventory"
    )
  }
  inv_maxyr <- inv
  inv_maxyr$year <- .Machine$integer.max
  testthat::expect_error(
    whep::build_reporting_support(inv_maxyr, dom, x),
    class = "whep_reporting_inventory"
  )
  inv_bad_use <- dplyr::mutate(inv, use = "other")
  testthat::expect_error(
    whep::build_reporting_support(inv_bad_use, dom, x),
    class = "whep_reporting_policy"
  )
  inv_blank_basis <- tibble::tribble(
    ~source,   ~year, ~reporting_polity_code, ~use,          ~basis,
    "fixture", 2010L, "AAA-2000-2020",        "reporting",   NA_character_,
    "fixture", 2010L, "BBB-2000-2020",        "alternative", "   "
  )
  testthat::expect_error(
    whep::build_reporting_support(inv_blank_basis, dom, x),
    class = "whep_reporting_policy"
  )

  # Geometry validation errors: non-sf and duplicate active footprint
  testthat::expect_error(
    whep::build_reporting_support(inv, dom, sf::st_drop_geometry(x)),
    class = "whep_reporting_geometry"
  )
  x_dup <- dplyr::bind_rows(x, x[1L, ])
  testthat::expect_error(
    whep::build_reporting_support(inv, dom, x_dup),
    class = "whep_reporting_geometry"
  )

  # Domain validation errors: non-sf, 0-row, blank source, empty geom, bad year
  testthat::expect_error(
    whep::build_reporting_support(inv, sf::st_drop_geometry(dom), x),
    class = "whep_reporting_domain"
  )
  testthat::expect_error(
    whep::build_reporting_support(inv, dom[0L, ], x),
    class = "whep_reporting_domain"
  )
  dom_blank <- dom
  dom_blank$domain_source <- "   "
  testthat::expect_error(
    whep::build_reporting_support(inv, dom_blank, x),
    class = "whep_reporting_domain"
  )
  dom_empty_g <- dom
  sf::st_geometry(dom_empty_g)[1L] <- sf::st_sfc(sf::st_polygon(), crs = 4326)
  testthat::expect_error(
    whep::build_reporting_support(inv, dom_empty_g, x),
    class = "whep_reporting_domain"
  )
  dom_frac_yr <- dom
  dom_frac_yr$year <- 2010.5
  testthat::expect_error(
    whep::build_reporting_support(inv, dom_frac_yr, x),
    class = "whep_reporting_domain"
  )

  # Bundle read validation errors
  b <- suppressWarnings(whep::build_reporting_support(inv, dom, x))
  missing_path <- file.path(tempdir(), "does_not_exist_rs_bundle.rds")
  testthat::expect_error(
    whep::read_reporting_support(missing_path),
    class = "whep_reporting_bundle"
  )
  testthat::expect_error(whep::read_reporting_support(b, role = "invalid"))
  testthat::expect_error(
    whep::read_reporting_support(NA_character_),
    class = "whep_reporting_bundle"
  )
  testthat::expect_error(
    whep::read_reporting_support(c("a.rds", "b.rds")),
    class = "whep_reporting_bundle"
  )
  bad_ver <- b
  bad_ver$schema_version <- 2L
  testthat::expect_error(
    whep::read_reporting_support(bad_ver, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  bad_aud <- b
  bad_aud$audit$unrepresented_land_ha <- -1
  testthat::expect_error(
    whep::read_reporting_support(bad_aud, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  bad_role <- b
  bad_role$support$support_role <- "overlap"
  testthat::expect_error(
    whep::read_reporting_support(bad_role, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  bad_pm <- b
  bad_pm$support$partition_method <- "legacy"
  testthat::expect_error(
    whep::read_reporting_support(bad_pm, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  bad_dup <- b
  bad_dup$support <- dplyr::bind_rows(b$support, b$support)
  testthat::expect_error(
    whep::read_reporting_support(bad_dup, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  bad_neg <- b
  bad_neg$support$land_area_ha <- -1
  testthat::expect_error(
    whep::read_reporting_support(bad_neg, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  bad_dls <- b
  bad_dls$domain_support$layers_supplied <- ""
  testthat::expect_error(
    whep::read_reporting_support(bad_dls, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  bad_d0 <- b
  bad_d0$domain_support <- b$domain_support[0L, ]
  testthat::expect_error(
    whep::read_reporting_support(bad_d0, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
  bad_cg <- b
  bad_cg$canonical_geometries <- sf::st_drop_geometry(b$canonical_geometries)
  testthat::expect_error(
    whep::read_reporting_support(bad_cg, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
})

testthat::test_that("closure, audit, data.table inventory, and restricted water layers behave cleanly", {
  # 0-row .rs_close_support preserves schema and restricted provenance
  empty_x <- tibble::tibble(
    cell_id = integer(),
    polity_code = character(),
    land_area_ha = double(),
    domain_land_area_ha = double()
  ) |>
    whep::whep_carry_access(tibble::tibble(data_access = "restricted"))
  empty_cl <- whep:::.rs_close_support(empty_x)
  testthat::expect_identical(nrow(empty_cl), 0L)
  testthat::expect_true(all(
    c(
      "measured_land_area_ha",
      "area_adjustment_ha",
      "area_adjustment_method"
    ) %in%
      names(empty_cl)
  ))
  testthat::expect_s3_class(empty_cl, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(empty_cl), "restricted")

  # Zero-capacity cell within floor closes cleanly to 0; zero stays "none"
  zcap <- tibble::tribble(
    ~cell_id, ~polity_code, ~land_area_ha, ~domain_land_area_ha,
    1L,       "AAA",        5e-7,          0,
    2L,       "BBB",        0,             0
  )
  z_out <- whep:::.rs_close_support(zcap)
  testthat::expect_equal(z_out$land_area_ha, c(0, 0))
  testthat::expect_identical(
    z_out$area_adjustment_method,
    c("proportional_resolution_closure", "none")
  )

  # .rs_close_support rejects negative, NA, NaN, and Inf areas/domains
  for (bad_val in c(-1, NA_real_, NaN, Inf)) {
    bx <- tibble::tibble(
      cell_id = 1L,
      polity_code = "AAA",
      land_area_ha = bad_val,
      domain_land_area_ha = 100
    )
    testthat::expect_error(
      whep:::.rs_close_support(bx),
      class = "whep_reporting_capacity"
    )
    bd <- tibble::tibble(
      cell_id = 1L,
      polity_code = "AAA",
      land_area_ha = 50,
      domain_land_area_ha = bad_val
    )
    testthat::expect_error(
      whep:::.rs_close_support(bd),
      class = "whep_reporting_capacity"
    )
  }

  # .rs_close_cell preserves exact relative shares and aborts on bad capacity
  raw_a <- c(25, 75) + c(2e-7, 2e-7)
  cl_a <- whep:::.rs_close_cell(raw_a, c(100, 100))
  testthat::expect_lte(sum(cl_a), 100)
  testthat::expect_equal(cl_a[[1L]] / cl_a[[2L]], raw_a[[1L]] / raw_a[[2L]])
  testthat::expect_equal(
    whep:::.rs_close_cell(c(30, 50), c(100, 100)),
    c(30, 50)
  )
  testthat::expect_error(
    whep:::.rs_close_cell(c(30, 50), c(100, 99)),
    class = "whep_reporting_capacity"
  )

  # .rs_audit with 0-row support and 0-row denominator
  denom <- tibble::tibble(
    cell_id = c(1L, 2L),
    land_area_ha = c(80, 120),
    water_excess_ha = c(0, 5)
  )
  empty_sup <- tibble::tibble(
    cell_id = integer(),
    land_area_ha = double(),
    measured_land_area_ha = double(),
    area_adjustment_ha = double()
  )
  aud_e <- whep:::.rs_audit(empty_sup, denom)
  testthat::expect_equal(aud_e$reporting_land_ha, c(0, 0))
  testthat::expect_equal(aud_e$unrepresented_land_ha, c(80, 120))
  aud_d0 <- whep:::.rs_audit(empty_sup, denom[0L, ])
  testthat::expect_identical(nrow(aud_d0), 0L)

  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  dom <- .reporting_test_domain(x)
  inv_dt <- data.table::as.data.table(.reporting_test_inventory())
  snap_inv <- serialize(inv_dt, NULL)
  b_dt <- suppressWarnings(whep::build_reporting_support(inv_dt, dom, x))
  testthat::expect_identical(serialize(inv_dt, NULL), snap_inv)
  testthat::expect_null(attr(b_dt$support, ".internal.selfref"))
  testthat::expect_null(attr(b_dt$audit, ".internal.selfref"))

  # Restricted water layer propagates provenance across built bundle tables
  water_r <- whep::whep_carry_access(
    tibble::tibble(lon = 10.25, lat = 45.25, water_frac = 0.01),
    tibble::tibble(data_access = "restricted")
  )
  ice_ok <- sf::st_sf(
    geometry = sf::st_sfc(.reporting_test_rect(10.8, 10.9), crs = 4326)
  )
  b_rw <- whep::build_reporting_support(
    .reporting_test_inventory(),
    dom,
    x,
    layers = list(water = water_r, ice = ice_ok)
  )
  for (slot in c("support", "footprints", "domain_support", "audit")) {
    testthat::expect_s3_class(b_rw[[slot]], "whep_restricted_tbl")
    testthat::expect_identical(
      whep::whep_data_access(b_rw[[slot]]),
      "restricted"
    )
  }
})

testthat::test_that("RS-1: read_reporting_support round-trips restricted bundles", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  inv <- .reporting_test_inventory()
  dom <- .reporting_test_domain(x)
  water_r <- whep::whep_carry_access(
    tibble::tibble(lon = 10.25, lat = 45.25, water_frac = 0.01),
    tibble::tibble(data_access = "restricted")
  )
  ice_ok <- sf::st_sf(
    geometry = sf::st_sfc(.reporting_test_rect(10.8, 10.9), crs = 4326)
  )
  b <- whep::build_reporting_support(
    inv,
    dom,
    x,
    layers = list(water = water_r, ice = ice_ok)
  )

  part <- whep::read_reporting_support(b, role = "partition")
  fp <- whep::read_reporting_support(b, role = "footprints")
  testthat::expect_identical(part, b$support)
  testthat::expect_identical(fp, b$footprints)
  testthat::expect_s3_class(part, "whep_restricted_tbl")
  testthat::expect_s3_class(fp, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(part), "restricted")
  testthat::expect_identical(whep::whep_data_access(fp), "restricted")

  rds_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(b, rds_path)
  part_rds <- whep::read_reporting_support(rds_path, role = "partition")
  testthat::expect_identical(part_rds, b$support)
  testthat::expect_s3_class(part_rds, "whep_restricted_tbl")
})

testthat::test_that("RS-2: read_reporting_support validates dated multi-epoch geometries", {
  testthat::skip_if_not_installed("sf")
  g <- sf::st_sf(
    polity_code = c("AAA", "AAA", "BBB"),
    start_year = c(1990L, 2000L, 2000L),
    end_year = c(2000L, 2020L, 2020L),
    geometry = sf::st_sfc(
      .reporting_test_rect(10.1, 10.15),
      .reporting_test_rect(10.1, 10.2),
      .reporting_test_rect(10.2, 10.3),
      crs = 4326
    )
  )
  inv <- tibble::tibble(
    source = "fixture",
    year = 2010L,
    reporting_polity_code = "AAA"
  )
  dom <- sf::st_sf(
    domain_source = "fixture-dom",
    year = 2010L,
    geometry = sf::st_union(g[c(2L, 3L), ])
  )
  b <- suppressWarnings(whep::build_reporting_support(inv, dom, g))
  out <- whep::read_reporting_support(b, require_layers = FALSE)
  testthat::expect_identical(out, b$support)
  testthat::expect_identical(unique(out$polity_code), "AAA")

  # Tampered bundle with only an inactive epoch still aborts
  bad_inactive <- b
  bad_inactive$canonical_geometries <- g[c(1L, 3L), ]
  testthat::expect_error(
    whep::read_reporting_support(bad_inactive, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )

  # Tampered bundle with two overlapping active epochs still aborts
  bad_overlap <- b
  bad_overlap$canonical_geometries <- dplyr::bind_rows(g, g[2L, ])
  testthat::expect_error(
    whep::read_reporting_support(bad_overlap, require_layers = FALSE),
    class = "whep_reporting_bundle"
  )
})

testthat::test_that("RS-3: build_reporting_support propagates restricted access from all inputs", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  inv <- .reporting_test_inventory()
  dom <- .reporting_test_domain(x)
  r_tag <- tibble::tibble(data_access = "restricted")
  slots <- c("support", "footprints", "domain_support", "audit")

  cases <- list(
    inv_attr = list(
      inv = whep::whep_carry_access(inv, r_tag),
      dom = dom,
      g = x
    ),
    inv_col = list(
      inv = dplyr::mutate(inv, data_access = "restricted"),
      dom = dom,
      g = x
    ),
    dom_attr = list(
      inv = inv,
      dom = whep::whep_carry_access(dom, r_tag),
      g = x
    ),
    geom_attr = list(
      inv = inv,
      dom = dom,
      g = whep::whep_carry_access(x, r_tag)
    )
  )

  for (case in cases) {
    b <- suppressWarnings(whep::build_reporting_support(
      case$inv,
      case$dom,
      case$g
    ))
    for (slot in slots) {
      testthat::expect_s3_class(b[[slot]], "whep_restricted_tbl")
      testthat::expect_identical(
        whep::whep_data_access(b[[slot]]),
        "restricted"
      )
    }
    out <- whep::read_reporting_support(b, require_layers = FALSE)
    testthat::expect_s3_class(out, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
  }
})

testthat::test_that("RS-4: .rs_close_support rejects NA cell_id cleanly", {
  x_over <- tibble::tribble(
    ~cell_id,    ~polity_code, ~land_area_ha, ~domain_land_area_ha,
    NA_integer_, "A",          60 + 2e-7,     100,
    NA_integer_, "B",          40 + 2e-7,     100
  )
  testthat::expect_error(
    whep:::.rs_close_support(x_over),
    class = "whep_reporting_capacity"
  )

  x_under <- tibble::tribble(
    ~cell_id,    ~polity_code, ~land_area_ha, ~domain_land_area_ha,
    NA_integer_, "A",          40,            100
  )
  testthat::expect_error(
    whep:::.rs_close_support(x_under),
    class = "whep_reporting_capacity"
  )
})

testthat::test_that("RS-5: build_reporting_support validates layers and character sources", {
  testthat::skip_if_not_installed("sf")
  x <- .reporting_test_geoms()
  inv <- .reporting_test_inventory()
  dom <- .reporting_test_domain(x)

  for (bad_layers in list(123, "water", tibble::tibble(water = 1))) {
    testthat::expect_error(
      whep::build_reporting_support(inv, dom, x, layers = bad_layers),
      class = "whep_reporting_layers"
    )
  }

  # NULL layers is accepted as empty layer list
  b_null <- suppressWarnings(whep::build_reporting_support(
    inv,
    dom,
    x,
    layers = NULL
  ))
  testthat::expect_s3_class(b_null, "whep_reporting_support")

  inv_num <- inv
  inv_num$source <- 123
  testthat::expect_error(
    whep::build_reporting_support(inv_num, dom, x),
    class = "whep_reporting_inventory"
  )

  dom_num <- dom
  dom_num$domain_source <- 123
  testthat::expect_error(
    whep::build_reporting_support(inv, dom_num, x),
    class = "whep_reporting_domain"
  )
})
