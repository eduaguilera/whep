# The one crop placement the nitrogen and soil carbon chains share
# (R/crop_allocation.R, whep#1002). Offline: helper_crop_allocation.R.

.ca_grid <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~area_code, ~cell_area_frac,
    0.25, 50.25, 10L,        1,
    0.75, 50.25, 10L,        1
  )
}

testthat::test_that("the allocation is the soil carbon inputs' own weights", {
  inputs <- .ca_inputs()
  alloc <- suppressWarnings(whep:::.crop_allocation(2010L, .ca_grid(), inputs))
  # The carbon chain's per-year weights, built by its own helpers.
  engine <- suppressWarnings(
    whep:::.sci_engine_crops(2010L, .ca_grid(), inputs$engine_inputs)
  )
  carbon <- whep:::.sci_support_weights(
    whep:::.sci_spatialized_weights(engine),
    "fodder_pattern",
    list(country_grid = .ca_grid(), fodder_patterns = inputs$fodder_patterns)
  )
  key <- c("lon", "lat", "area_code", "item_prod_code")
  ours <- alloc$weights |>
    dplyr::transmute(
      lon,
      lat,
      area_code,
      item_prod_code = as.character(item_prod_code),
      area_weight
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(key)))
  theirs <- carbon$weights |>
    dplyr::select(dplyr::all_of(key), "area_weight") |>
    dplyr::arrange(dplyr::across(dplyr::all_of(key)))
  testthat::expect_equal(ours, theirs, ignore_attr = TRUE)
  testthat::expect_equal(
    dplyr::arrange(alloc$fallback, lon)$cropland_weight,
    dplyr::arrange(carbon$fallback, lon)$cropland_weight
  )
  # The fodder layer places alfalfa, which the engine leaves out.
  testthat::expect_true(641L %in% alloc$weights$item_prod_code)
})

testthat::test_that("a supplied allocation is checked, not trusted", {
  bad <- .ca_allocation()
  bad$weights$area_weight[1] <- 0.5
  testthat::expect_error(
    whep:::.crop_allocation(2010L, NULL, list(crop_allocation = bad)),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation(
      2011L,
      NULL,
      list(crop_allocation = .ca_allocation())
    ),
    class = "whep_crop_allocation"
  )
})

testthat::test_that("synthetic N is placed by the shared allocation", {
  totals <- tibble::tribble(
    ~year, ~area_code, ~n_t,
    2010L, 10L,        100
  )
  shares <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~area_share,
    2010L, 10L,        2511L,          0.7,
    2010L, 10L,        2807L,          0.3
  )
  cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 50.25, 10L,        1,            3000,
    0.75, 50.25, 10L,        1,            3000
  )
  out <- whep::spatialize_country_n_to_crops(
    totals,
    shares,
    cell_polity,
    resolution = "grid",
    data = list(crop_allocation = .ca_allocation())
  )
  wheat <- dplyr::arrange(out[out$item_cbs_code == 2511L, ], lon)
  testthat::expect_equal(wheat$n_t, 70 * c(0.75, 0.25))
  rice <- out[out$item_cbs_code == 2807L, ]
  testthat::expect_equal(rice$lon, 0.75)
  testthat::expect_equal(rice$n_t, 30)
  testthat::expect_equal(sum(out$n_t), 100)
})

testthat::test_that("an item the allocation does not place takes the fallback", {
  totals <- tibble::tribble(
    ~year, ~area_code, ~n_t,
    2010L, 10L,        50
  )
  # Barley (2513, production item 44) is not in the allocation.
  shares <- tibble::tribble(
    ~year, ~area_code, ~item_cbs_code, ~area_share,
    2010L, 10L,        2513L,          1
  )
  cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 50.25, 10L,        1,            3000,
    0.75, 50.25, 10L,        1,            3000
  )
  testthat::expect_warning(
    out <- whep::spatialize_country_n_to_crops(
      totals,
      shares,
      cell_polity,
      resolution = "grid",
      data = list(crop_allocation = .ca_allocation())
    ),
    "crop allocation"
  )
  testthat::expect_equal(dplyr::arrange(out, lon)$n_t, 50 * c(0.6, 0.4))
})

testthat::test_that("the crop NPP is spread by the allocation, totals kept", {
  npp <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~crop_npp_n_t, ~area_ha,
    2010L, 10L,        15L,             40,            600,
    2010L, 10L,        44L,             10,            100,
    2010L, 30L,        15L,             5,             50
  )
  out <- whep:::.n_grid_npp(npp, .ca_allocation())
  wheat <- dplyr::arrange(out[out$item_prod_code == 15L, ], lon)
  testthat::expect_equal(wheat$crop_npp_n_t, 40 * c(0.75, 0.25))
  testthat::expect_equal(wheat$area_ha, 600 * c(0.75, 0.25))
  # Barley has no cells of its own: the polity's cropland, 0.6 / 0.4.
  barley <- dplyr::arrange(out[out$item_prod_code == 44L, ], lon)
  testthat::expect_equal(barley$crop_npp_n_t, 10 * c(0.6, 0.4))
  testthat::expect_identical(unique(barley$item_cbs_code), 2513L)
  # Polity 30 has no cell at all: left out, for the caller's report.
  testthat::expect_false(30L %in% out$area_code)
  testthat::expect_identical(
    class(out$item_prod_code),
    class(npp$item_prod_code)
  )
})

testthat::test_that("the manure crop layer is spread by the allocation", {
  production <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~item_cbs_code, ~unit, ~value,
    ~live_anim_code,
    2010L, 10L,        15L,             2511L,          "ha",  600,
    NA
  )
  national <- whep:::.sci_manure_crop_layer(production)
  out <- whep:::.n_manure_crop_layer(
    "grid",
    production,
    .ca_grid(),
    .ca_allocation()
  )
  testthat::expect_equal(sum(out$crop_area_ha), sum(national$crop_area_ha))
  testthat::expect_equal(
    sort(out$crop_area_ha),
    sort(sum(national$crop_area_ha) * c(0.75, 0.25))
  )
})

testthat::test_that("the land support splits cropland by the allocation", {
  cell_polity <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac,
    0.25, 50.25, 10L,        1,
    0.75, 50.25, 10L,        1
  )
  type_cropland <- tibble::tribble(
    ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
    0.25, 50.25, 2010L, "c3ann",    1000,
    0.75, 50.25, 2010L, "c3ann",    800
  )
  harvested <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~faostat_area_ha,
    10L,        15L,             2010L, 600,
    10L,        27L,             2010L, 300,
    10L,        44L,             2010L, 100
  )
  out <- whep::build_ag_land_support(
    years = 2010L,
    grassland = "none",
    data = list(
      cell_polity = cell_polity,
      type_cropland = type_cropland,
      crop_allocation = .ca_allocation(),
      harvested_area = harvested
    )
  )
  # Cell 0.25: wheat 450 ha, barley 60 ha (fallback 0.6 x 100); cell 0.75:
  # wheat 150, rice 300, barley 40. Each cell's physical cropland is split in
  # those proportions and never inflated.
  a <- out[out$lon == 0.25, ]
  testthat::expect_equal(sum(a$area_ha), 1000)
  testthat::expect_equal(
    a$area_ha[a$item_cbs_code == 2511L],
    1000 * 450 / 510
  )
  testthat::expect_equal(
    a$area_ha[a$item_cbs_code == 2513L],
    1000 * 60 / 510
  )
  b <- out[out$lon == 0.75, ]
  testthat::expect_equal(sum(b$area_ha), 800)
  testthat::expect_equal(b$area_ha[b$item_cbs_code == 2807L], 800 * 300 / 490)
})

testthat::test_that("national areas fold to the bucket only off the support", {
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(276L, 277L),
        polity_area_code = c(206L, 206L)
      )
    },
    .package = "whep"
  )
  areas <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2015L, 276L,       15L,             100,
    2015L, 277L,       15L,             40
  )
  bucket <- whep:::.cell_polity_bucket_lookup()
  folded_code <- bucket$polity_area_code[bucket$area_code == 276L]
  # A bucket-only support cannot place the two territories faithfully.
  testthat::expect_error(
    whep:::.sci_areas_to_bucket(areas, folded_code),
    class = "whep_crop_allocation_identity"
  )
  kept <- whep:::.sci_areas_to_bucket(areas, c(276L, 277L))
  testthat::expect_setequal(kept$area_code, c(276L, 277L))
  testthat::expect_equal(sum(kept$harvested_area_ha), 140)
})

# ---- Guards (verification of whep#1002) -----------------------------------

.ca_cell_polity <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 50.25, 10L,        1,            3000,
    0.75, 50.25, 10L,        1,            3000
  )
}

.ca_spread <- function(data, split = "auto", cell_polity = .ca_cell_polity()) {
  whep::spatialize_country_n_to_crops(
    tibble::tibble(year = 2010L, area_code = 10L, n_t = 100),
    tibble::tibble(
      year = 2010L,
      area_code = 10L,
      item_cbs_code = 2511L,
      area_share = 1
    ),
    cell_polity,
    resolution = "grid",
    split = split,
    data = data
  )
}

testthat::test_that("a supplied static crop-pattern layer is refused", {
  # The chain no longer reads it; ignoring it would hand back a different
  # geography from the one the caller supplied without saying so.
  patterns <- .ca_crop_patterns()
  testthat::expect_error(
    .ca_spread(list(
      crop_allocation = .ca_allocation(),
      crop_patterns = patterns
    )),
    class = "whep_crop_allocation_static_layer"
  )
  testthat::expect_error(
    whep::build_ag_land_support(
      years = 2010L,
      grassland = "none",
      data = list(
        cell_polity = .ca_cell_polity(),
        crop_patterns = patterns
      )
    ),
    class = "whep_crop_allocation_static_layer"
  )
  testthat::expect_error(
    whep::build_n_inputs(data = list(crop_patterns = patterns)),
    class = "whep_crop_allocation_static_layer"
  )
})

testthat::test_that("the split stamp is the share the allocation was built on", {
  # Built here on polity_frac: the stamp says so.
  built <- suppressWarnings(.ca_spread(.ca_inputs()))
  testthat::expect_true(all(built$method_polity_split == "polity_frac"))
  # Supplied with a recorded share: auto takes it.
  recorded <- c(.ca_allocation(), list(share = "land_area_ha"))
  out <- .ca_spread(list(crop_allocation = recorded))
  testthat::expect_true(all(out$method_polity_split == "land_area_ha"))
  # An explicit split the supplied allocation was not built on is refused.
  testthat::expect_error(
    .ca_spread(list(crop_allocation = recorded), split = "polity_frac"),
    class = "whep_crop_allocation_split"
  )
  # Supplied without a record: stamped as such, never as the requested key.
  bare <- .ca_spread(list(crop_allocation = .ca_allocation()))
  testthat::expect_true(all(bare$method_polity_split == "supplied_allocation"))
})

testthat::test_that("a self-built allocation is checked like a supplied one", {
  testthat::local_mocked_bindings(
    .sci_support_weights = function(weights, method, d) {
      list(
        weights = dplyr::mutate(weights, area_weight = 0.3),
        fallback = tibble::tibble(
          lon = 0.25,
          lat = 50.25,
          area_code = 10L,
          cropland_weight = 1
        )
      )
    },
    .package = "whep"
  )
  testthat::expect_error(
    suppressWarnings(whep:::.crop_allocation(
      2010L,
      .ca_grid(),
      .ca_inputs()
    )),
    class = "whep_crop_allocation"
  )
})

testthat::test_that("the reallocation warning agrees in number", {
  said <- function(unmatched) {
    w <- testthat::capture_warning(whep:::.n_warn_unmatched(unmatched))
    stringr::str_squish(cli::ansi_strip(conditionMessage(w)))
  }
  one <- said(tibble::tibble(item_cbs_code = 2513L, n_t = 3))
  testthat::expect_match(
    one,
    "1 polity-crop total (3 t N) had no cells in the crop allocation; spreading it over",
    fixed = TRUE
  )
  two <- said(tibble::tibble(item_cbs_code = c(2511L, 2513L), n_t = c(1, 2)))
  testthat::expect_match(
    two,
    "2 polity-crop totals (3 t N) had no cells in the crop allocation; spreading them over",
    fixed = TRUE
  )
})


testthat::test_that("allocation weights are finite and nonnegative", {
  purrr::walk(c("weights", "fallback"), \(table) {
    col <- if (table == "weights") "area_weight" else "cropland_weight"
    purrr::walk(list(c(-1, 2), c(NA_real_, 1), c(Inf, -Inf)), \(values) {
      allocation <- .ca_allocation()
      allocation[[table]][[col]][1:2] <- values
      testthat::expect_error(
        whep:::.crop_allocation_check(allocation, 2010L),
        class = "whep_crop_allocation"
      )
    })
  })
})


.ca_native_allocation <- function() {
  list(
    weights = tibble::tribble(
      ~lon, ~lat, ~area_code, ~reporting_polity_code, ~item_prod_code,
      ~year, ~crop_area_ha, ~area_weight,
      0.25, 50.25, 999L, "FIXTURE-A", 15L, 2010L, 10, 1,
      0.75, 50.25, 999L, "FIXTURE-B", 15L, 2010L, 10, 1
    ),
    fallback = tibble::tribble(
      ~lon, ~lat, ~area_code, ~reporting_polity_code, ~year,
      ~cropland_weight,
      0.25, 50.25, 999L, "FIXTURE-A", 2010L, 1,
      0.75, 50.25, 999L, "FIXTURE-B", 2010L, 1
    )
  )
}

.ca_native_totals <- function() {
  tibble::tribble(
    ~reporting_polity_code, ~area_code, ~item_prod_code, ~year, ~n_t,
    "FIXTURE-A", 999L, 15L, 2010L, 30,
    "FIXTURE-B", 999L, 15L, 2010L, 70
  )
}

testthat::test_that("crop allocation keeps distinct same-bucket polities", {
  allocation <- whep:::.crop_allocation_check(.ca_native_allocation(), 2010L)
  result <- whep:::.crop_allocation_spread(
    .ca_native_totals(),
    allocation,
    "n_t"
  )$spread
  testthat::expect_equal(sum(result$n_t), 100)
  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_equal(result$lon, c(0.25, 0.75))
  testthat::expect_equal(
    result$reporting_polity_code,
    c("FIXTURE-A", "FIXTURE-B")
  )
  testthat::expect_equal(result$n_t, c(30, 70))
  mapping <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)
  pooled <- whep:::.crop_allocation_cbs(allocation, mapping)
  testthat::expect_equal(pooled$cell_share, c(1, 1))
  testthat::expect_equal(
    pooled$reporting_polity_code,
    c("FIXTURE-A", "FIXTURE-B")
  )
})

testthat::test_that("native NPP and fallback never cross polity identities", {
  allocation <- .ca_native_allocation()
  targets <- .ca_native_totals()
  targets$item_prod_code[2] <- 44L
  out <- whep:::.n_grid_npp(targets, allocation)
  testthat::expect_equal(out$n_t, c(30, 70))
  testthat::expect_equal(out$lon, c(0.25, 0.75))
  testthat::expect_equal(out$reporting_polity_code, c("FIXTURE-A", "FIXTURE-B"))
})

testthat::test_that("native crop input needs no numeric geography", {
  allocation <- purrr::map(.ca_native_allocation(), \(x) {
    x |>
      dplyr::select(-"area_code") |>
      dplyr::rename(polity_code = "reporting_polity_code")
  })
  allocation <- whep:::.crop_allocation_check(allocation, 2010L)
  targets <- dplyr::select(.ca_native_totals(), -"area_code")
  result <- whep:::.crop_allocation_spread(targets, allocation, "n_t")$spread
  testthat::expect_equal(result$n_t, c(30, 70))
  testthat::expect_equal(result$lon, c(0.25, 0.75))
})

testthat::test_that("mixed crop geography is refused explicitly", {
  allocation <- .ca_native_allocation()
  legacy <- dplyr::select(.ca_native_totals(), -"reporting_polity_code")
  testthat::expect_error(
    whep:::.crop_allocation_spread(legacy, allocation, "n_t"),
    class = "whep_crop_allocation_identity"
  )
  allocation <- purrr::map(allocation, \(x) {
    dplyr::mutate(x, area_code = c(10L, 20L))
  })
  legacy$area_code <- c(10L, 20L)
  testthat::expect_error(
    whep:::.crop_allocation_spread(legacy, allocation, "n_t"),
    class = "whep_crop_allocation_identity"
  )
})

testthat::test_that("incomplete or conflicting crop identities are refused", {
  allocation <- .ca_native_allocation()
  allocation$weights$reporting_polity_code[1] <- NA_character_
  testthat::expect_error(
    whep:::.crop_allocation_check(allocation, 2010L),
    class = "whep_crop_allocation_identity"
  )
  allocation <- .ca_native_allocation()
  allocation$weights$polity_code <- c("FIXTURE-X", "FIXTURE-B")
  testthat::expect_error(
    whep:::.crop_allocation_check(allocation, 2010L),
    class = "whep_crop_allocation_identity"
  )
})

testthat::test_that("legacy crop consumers refuse identity erasure", {
  allocation <- .ca_native_allocation()
  testthat::expect_error(
    whep:::.n_manure_crop_layer(
      "grid",
      .ca_native_totals(),
      .ca_grid(),
      allocation
    ),
    class = "whep_crop_allocation_identity"
  )
  testthat::expect_error(
    whep:::.als_crop_composition(
      list(crop_allocation = allocation),
      .ca_grid(),
      2010L
    ),
    class = "whep_crop_allocation_identity"
  )
  testthat::expect_error(
    whep:::.crop_allocation(
      2010L,
      NULL,
      list(gridded_crops = allocation$weights)
    ),
    class = "whep_crop_allocation_identity"
  )
})


testthat::test_that("a successor alone cannot expand to a shared bucket", {
  testthat::local_mocked_bindings(
    .cell_polity_bucket_lookup = function() {
      tibble::tibble(
        area_code = c(276L, 277L),
        polity_area_code = c(206L, 206L)
      )
    },
    .package = "whep"
  )
  area <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2015L, 276L, 15L, 100
  )
  testthat::expect_error(
    whep:::.sci_areas_to_bucket(area, 206L),
    class = "whep_crop_allocation_identity"
  )
})

testthat::test_that("the synthetic N caller rejects ambiguous identities", {
  totals <- .ca_native_totals()
  shares <- dplyr::mutate(totals, item_cbs_code = 2511L, area_share = 1)
  testthat::expect_error(
    whep::spatialize_country_n_to_crops(
      totals,
      shares,
      .ca_grid(),
      resolution = "grid",
      data = list(crop_allocation = .ca_native_allocation())
    ),
    class = "whep_crop_allocation_identity"
  )
})

testthat::test_that("NPP geography and commodity provenance are not scaled", {
  targets <- dplyr::mutate(
    .ca_native_totals(),
    polity_area_code = 999L,
    source_area_code = 10L,
    item_cbs_code = 2511L
  )
  out <- whep:::.n_grid_npp(targets, .ca_native_allocation())
  testthat::expect_equal(out$polity_area_code, c(999L, 999L))
  testthat::expect_equal(out$source_area_code, c(10L, 10L))
  testthat::expect_equal(out$item_cbs_code, c(2511L, 2511L))
})


testthat::test_that("out-of-scope sources are not folded into absent buckets", {
  area <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~harvested_area_ha,
    2015L, 277L, 15L, 100
  )
  result <- whep:::.sci_areas_to_bucket(area, 10L)
  testthat::expect_identical(result$area_code, 277L)
  testthat::expect_equal(result$harvested_area_ha, 100)
})

testthat::test_that("NPP densities survive cell allocation unchanged", {
  npp <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~crop_npp_n_t, ~area_ha,
    ~yield_dm_t_ha,
    2010L, 10L, 15L, 40, 600, 2
  )
  result <- whep:::.n_grid_npp(npp, .ca_allocation()) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(result$crop_npp_n_t, c(30, 10))
  testthat::expect_equal(result$area_ha, c(450, 150))
  testthat::expect_equal(result$yield_dm_t_ha, c(2, 2))
})

testthat::test_that("NPP allocation refuses an unclassified numeric unit", {
  npp <- dplyr::mutate(.ca_native_totals(), unknown_quantity = 1)
  testthat::expect_error(
    whep:::.n_grid_npp(npp, .ca_native_allocation()),
    "neither a quantity"
  )
})

testthat::test_that("crop allocation pure polity_code matches area_code numerically", {
  # Pure polity_code-only allocation & NPP (zero area_code, zero
  # reporting_polity_code), mirroring .ca_allocation() for AUS-1901-2025.
  pol_alloc <- list(
    weights = .ca_allocation()$weights |>
      dplyr::mutate(polity_code = "AUS-1901-2025") |>
      dplyr::select(-"area_code"),
    fallback = .ca_allocation()$fallback |>
      dplyr::mutate(polity_code = "AUS-1901-2025") |>
      dplyr::select(-"area_code")
  )
  checked <- whep:::.crop_allocation_check(pol_alloc, 2010L)
  testthat::expect_false("area_code" %in% names(checked$weights))
  testthat::expect_false("reporting_polity_code" %in% names(checked$weights))
  testthat::expect_identical(
    whep:::.crop_alloc_key(checked$weights),
    "polity_code"
  )

  # CBS pooling keeps pure polity_code with exact cell_share parity.
  mapping <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L,             2511L,
    27L,             2807L
  )
  cbs_area <- whep:::.crop_allocation_cbs(.ca_allocation(), mapping) |>
    dplyr::arrange(.data$item_cbs_code, .data$lon)
  cbs_pol <- whep:::.crop_allocation_cbs(checked, mapping) |>
    dplyr::arrange(.data$item_cbs_code, .data$lon)
  testthat::expect_false("area_code" %in% names(cbs_pol))
  testthat::expect_true("polity_code" %in% names(cbs_pol))
  testthat::expect_equal(
    cbs_pol$cell_share,
    cbs_area$cell_share,
    tolerance = 1e-12
  )

  # NPP spreading (matched + fallback) matches legacy area_code numerically.
  npp_area <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~crop_npp_n_t, ~area_ha,
    2010L, 10L,        15L,             40,            600,
    2010L, 10L,        44L,             10,            100
  )
  npp_pol <- npp_area |>
    dplyr::mutate(polity_code = "AUS-1901-2025") |>
    dplyr::select(-"area_code")
  out_area <- whep:::.n_grid_npp(npp_area, .ca_allocation()) |>
    dplyr::arrange(.data$item_prod_code, .data$lon)
  out_pol <- whep:::.n_grid_npp(npp_pol, checked) |>
    dplyr::arrange(.data$item_prod_code, .data$lon)
  testthat::expect_false("area_code" %in% names(out_pol))
  testthat::expect_equal(
    out_pol$crop_npp_n_t,
    out_area$crop_npp_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(out_pol$area_ha, out_area$area_ha, tolerance = 1e-12)

  # Mixing legacy area_code NPP against a native polity_code allocation aborts.
  testthat::expect_error(
    whep:::.n_grid_npp(npp_area, checked),
    class = "whep_crop_allocation_identity"
  )
})

testthat::test_that("crop allocation fast paths preserve dt immutability, access, and edges", {
  alloc <- .ca_native_allocation()
  alloc_dt <- list(
    weights = data.table::as.data.table(alloc$weights),
    fallback = data.table::as.data.table(alloc$fallback)
  )
  w_snap <- data.table::copy(alloc_dt$weights)
  fb_snap <- data.table::copy(alloc_dt$fallback)

  chk <- whep:::.crop_allocation_check(alloc_dt, 2010L)
  testthat::expect_identical(alloc_dt$weights, w_snap)
  testthat::expect_identical(alloc_dt$fallback, fb_snap)
  testthat::expect_null(attr(chk$weights, ".internal.selfref"))
  testthat::expect_null(attr(chk$fallback, ".internal.selfref"))

  # Empty table spread and all-matched spread (fallback untouched)
  tot_dt <- data.table::as.data.table(.ca_native_totals())
  tot_snap <- data.table::copy(tot_dt)
  sp_all <- whep:::.crop_allocation_spread(tot_dt, chk, "n_t")
  testthat::expect_identical(tot_dt, tot_snap)
  testthat::expect_identical(nrow(sp_all$unplaced), 0L)
  testthat::expect_null(attr(sp_all$spread, ".internal.selfref"))

  sp_empty <- whep:::.crop_allocation_spread(tot_dt[0L], chk, "n_t")
  testthat::expect_identical(nrow(sp_empty$spread), 0L)
  testthat::expect_identical(nrow(sp_empty$unplaced), 0L)
  testthat::expect_true(all(c("lon", "lat") %in% names(sp_empty$spread)))

  # Many-to-many CBS mapping and empty CBS mapping
  m2m <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L,             2511L,
    15L,             2520L
  )
  cbs_m2m <- whep:::.crop_allocation_cbs(chk, m2m)
  testthat::expect_identical(nrow(cbs_m2m), 4L)
  testthat::expect_equal(cbs_m2m$cell_share, rep(1, 4L))
  cbs_empty <- whep:::.crop_allocation_cbs(chk, m2m[0L, ])
  testthat::expect_identical(nrow(cbs_empty), 0L)
  testthat::expect_true("reporting_polity_code" %in% names(cbs_empty))

  # Whitespace polity and NA integer year abort with expected classes
  bad_ws <- alloc
  bad_ws$weights$reporting_polity_code[[1L]] <- "   "
  testthat::expect_error(
    whep:::.crop_allocation_check(bad_ws, 2010L),
    class = "whep_crop_allocation_identity"
  )
  testthat::expect_error(
    whep:::.crop_alloc_check_years(c(2010L, NA_integer_)),
    class = "whep_crop_allocation_year"
  )

  # Restricted provenance propagates across check, cbs, and spread
  res_alloc <- list(
    weights = alloc$weights |>
      dplyr::mutate(data_access = "restricted") |>
      whep::whep_carry_access(),
    fallback = alloc$fallback
  )
  chk_res <- whep:::.crop_allocation_check(res_alloc, 2010L)
  testthat::expect_identical(
    whep::whep_data_access(chk_res$weights),
    "restricted"
  )
  cbs_res <- whep:::.crop_allocation_cbs(res_alloc, m2m)
  testthat::expect_identical(whep::whep_data_access(cbs_res), "restricted")
  sp_res <- whep:::.crop_allocation_spread(
    .ca_native_totals(),
    res_alloc,
    "n_t"
  )
  testthat::expect_identical(
    whep::whep_data_access(sp_res$spread),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(sp_res$unplaced),
    "restricted"
  )
})

# ---- Regression & invariant hardening -------------------------------------

.ca_clean_inputs <- function() {
  inp <- .ca_inputs()
  inp$engine_inputs$country_areas <- dplyr::filter(
    inp$engine_inputs$country_areas,
    .data$area_code == 10L
  )
  inp
}

testthat::test_that("gridded_crops avoids reading engine_inputs pins", {
  inp <- .ca_clean_inputs()
  engine <- whep:::.sci_engine_crops(2010L, .ca_grid(), inp$engine_inputs)
  testthat::local_mocked_bindings(
    .sci_read_engine_inputs = function() {
      cli::cli_abort("Unexpected engine pin read.")
    },
    .package = "whep"
  )
  alloc <- whep:::.crop_allocation(
    2010L,
    .ca_grid(),
    list(gridded_crops = engine, fodder_patterns = inp$fodder_patterns)
  )
  ref <- whep:::.crop_allocation(2010L, .ca_grid(), inp)
  testthat::expect_equal(alloc$weights, ref$weights)
  testthat::expect_equal(alloc$fallback, ref$fallback)
})

testthat::test_that("empty or NULL years build typed empty allocation without pins", {
  testthat::local_mocked_bindings(
    .sci_read_engine_inputs = function() {
      cli::cli_abort("Unexpected engine pin read.")
    },
    .sci_read_fodder_patterns = function() {
      cli::cli_abort("Unexpected fodder pin read.")
    },
    .package = "whep"
  )
  for (yrs in list(integer(0), numeric(0), NULL)) {
    out <- whep:::.crop_allocation(yrs, .ca_grid(), list())
    testthat::expect_identical(nrow(out$weights), 0L)
    testthat::expect_identical(nrow(out$fallback), 0L)
    testthat::expect_true(all(
      c(
        "lon",
        "lat",
        "area_code",
        "item_prod_code",
        "year",
        "crop_area_ha",
        "area_weight"
      ) %in%
        names(out$weights)
    ))
    testthat::expect_true(all(
      c("lon", "lat", "area_code", "year", "cropland_weight") %in%
        names(out$fallback)
    ))
    testthat::expect_identical(out$share, "cell_area_frac")
  }
  pol_grid <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    polity_frac = 1
  )
  out_pol <- whep:::.crop_allocation(integer(0), pol_grid, list())
  testthat::expect_identical(nrow(out_pol$weights), 0L)
  testthat::expect_true("polity_code" %in% names(out_pol$weights))
  testthat::expect_true("polity_code" %in% names(out_pol$fallback))
  testthat::expect_identical(out_pol$share, "polity_frac")

  # Atomic data aborts cleanly rather than failing with `$` operator error
  testthat::expect_error(
    whep:::.crop_allocation(2010L, .ca_grid(), data = 1L),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_alloc_refuse_patterns(1L, "test_fn"),
    class = "whep_crop_allocation"
  )
})

testthat::test_that("restricted provenance propagates across build and container checks", {
  inp <- .ca_clean_inputs()
  res_mark <- tibble::tibble(data_access = "restricted")

  # Restricted cell_polity
  r_grid <- whep::whep_carry_access(.ca_grid(), res_mark)
  out_g <- whep:::.crop_allocation(2010L, r_grid, inp)
  testthat::expect_identical(
    whep::whep_data_access(out_g$weights),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(out_g$fallback),
    "restricted"
  )

  # Restricted engine_inputs
  inp_eng <- inp
  inp_eng$engine_inputs$country_areas <- whep::whep_carry_access(
    inp_eng$engine_inputs$country_areas,
    res_mark
  )
  out_e <- whep:::.crop_allocation(2010L, .ca_grid(), inp_eng)
  testthat::expect_identical(
    whep::whep_data_access(out_e$weights),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(out_e$fallback),
    "restricted"
  )

  # Restricted fodder_patterns
  inp_fod <- inp
  inp_fod$fodder_patterns <- whep::whep_carry_access(
    inp_fod$fodder_patterns,
    res_mark
  )
  out_f <- whep:::.crop_allocation(2010L, .ca_grid(), inp_fod)
  testthat::expect_identical(
    whep::whep_data_access(out_f$weights),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(out_f$fallback),
    "restricted"
  )

  # Restricted gridded_crops in .crop_allocation_year() and .crop_allocation()
  eng <- whep:::.sci_engine_crops(2010L, .ca_grid(), inp$engine_inputs)
  r_eng <- whep::whep_carry_access(eng, res_mark)
  yr_out <- whep:::.crop_allocation_year(
    2010L,
    .ca_grid(),
    NULL,
    inp$fodder_patterns,
    r_eng
  )
  testthat::expect_identical(
    whep::whep_data_access(yr_out$weights),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(yr_out$fallback),
    "restricted"
  )

  # Empty years still carry restricted provenance from cell_polity without pins
  testthat::local_mocked_bindings(
    .sci_read_engine_inputs = function() {
      cli::cli_abort("Unexpected engine pin read.")
    },
    .sci_read_fodder_patterns = function() {
      cli::cli_abort("Unexpected fodder pin read.")
    },
    .package = "whep"
  )
  out_emp <- whep:::.crop_allocation(integer(0), r_grid, list())
  testthat::expect_identical(
    whep::whep_data_access(out_emp$weights),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(out_emp$fallback),
    "restricted"
  )

  # Direct list-container whep_access attribute carries through check/cbs/spread/npp
  alloc_cont <- whep::whep_carry_access(.ca_allocation(), res_mark)
  chk_c <- whep:::.crop_allocation_check(alloc_cont, 2010L)
  testthat::expect_identical(
    whep::whep_data_access(chk_c$weights),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(chk_c$fallback),
    "restricted"
  )
  map_one <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)
  cbs_c <- whep:::.crop_allocation_cbs(alloc_cont, map_one)
  testthat::expect_identical(whep::whep_data_access(cbs_c), "restricted")
  tbl_leg <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~n_t,
    10L, 15L, 2010L, 50
  )
  sp_c <- whep:::.crop_allocation_spread(tbl_leg, alloc_cont, "n_t")
  testthat::expect_identical(whep::whep_data_access(sp_c$spread), "restricted")
  testthat::expect_identical(
    whep::whep_data_access(sp_c$unplaced),
    "restricted"
  )
  npp_c <- whep:::.n_grid_npp(tbl_leg, alloc_cont)
  testthat::expect_identical(whep::whep_data_access(npp_c), "restricted")

  # Restricted fallback alone must not falsely taint public CBS weights
  alloc_fb_only <- list(
    weights = .ca_allocation()$weights,
    fallback = whep::whep_carry_access(.ca_allocation()$fallback, res_mark)
  )
  cbs_pub <- whep:::.crop_allocation_cbs(alloc_fb_only, map_one)
  testthat::expect_identical(whep::whep_data_access(cbs_pub), "unknown")
})

testthat::test_that(".crop_allocation_share returns NULL when no share col exists", {
  no_share <- tibble::tibble(lon = 0.25, lat = 50.25, area_code = 10L)
  testthat::expect_null(whep:::.crop_allocation_share(no_share))
  testthat::expect_null(whep:::.crop_allocation_share(NULL))
  with_both <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    cell_area_frac = 1,
    polity_frac = 1
  )
  testthat::expect_identical(
    whep:::.crop_allocation_share(with_both),
    "polity_frac"
  )
})

testthat::test_that(".crop_allocation_check rejects malformed allocations cleanly", {
  alloc <- .ca_allocation()
  n_alloc <- .ca_native_allocation()
  for (bad in list(
    NULL,
    1L,
    "bad",
    alloc$weights,
    list(),
    list(weights = NULL, fallback = n_alloc$fallback),
    list(weights = alloc$weights, fallback = NULL),
    list(weights = as.list(alloc$weights), fallback = alloc$fallback),
    list(weights = alloc$weights, fallback = as.list(alloc$fallback))
  )) {
    testthat::expect_error(
      whep:::.crop_allocation_check(bad, 2010L),
      class = "whep_crop_allocation"
    )
  }

  # Keyed data.table inputs stay immutable and yield clean tibbles
  dt_w <- data.table::as.data.table(alloc$weights)
  data.table::setkey(dt_w, area_code, item_prod_code, year)
  dt_fb <- data.table::as.data.table(alloc$fallback)
  data.table::setkey(dt_fb, area_code, year)
  snap_w <- data.table::copy(dt_w)
  snap_fb <- data.table::copy(dt_fb)
  chk <- whep:::.crop_allocation_check(
    list(weights = dt_w, fallback = dt_fb),
    2010L
  )
  testthat::expect_identical(dt_w, snap_w)
  testthat::expect_identical(dt_fb, snap_fb)
  testthat::expect_null(attr(chk$weights, ".internal.selfref"))
  testthat::expect_null(attr(chk$weights, "sorted"))
  testthat::expect_null(attr(chk$fallback, ".internal.selfref"))
  testthat::expect_null(attr(chk$fallback, "sorted"))
})

testthat::test_that(".crop_allocation_check rejects bad coords, codes, and logical weights", {
  # Invalid lon/lat (NA, NaN, Inf, character) in weights and fallback
  for (tbl in c("weights", "fallback")) {
    for (col in c("lon", "lat")) {
      for (val in list(NA_real_, NaN, Inf, -Inf)) {
        bad <- .ca_allocation()
        bad[[tbl]][[col]][[1L]] <- val
        testthat::expect_error(
          whep:::.crop_allocation_check(bad, 2010L),
          class = "whep_crop_allocation"
        )
      }
      bad_chr <- .ca_allocation()
      bad_chr[[tbl]][[col]] <- as.character(bad_chr[[tbl]][[col]])
      testthat::expect_error(
        whep:::.crop_allocation_check(bad_chr, 2010L),
        class = "whep_crop_allocation"
      )
    }
  }

  # Invalid item_prod_code: NA, unparseable string, fractional, overflow, logical
  for (bad_items in list(
    c(15L, 15L, NA_integer_),
    c("15", "15", "bad"),
    c(15, 15, 27.5),
    c(15, 15, 1e12),
    c(TRUE, TRUE, FALSE)
  )) {
    bad <- .ca_allocation()
    bad$weights$item_prod_code <- bad_items
    testthat::expect_error(
      whep:::.crop_allocation_check(bad, 2010L),
      class = "whep_crop_allocation"
    )
  }

  # Invalid legacy area_code: NA, unparseable string, fractional, overflow, logical
  for (bad_areas in list(
    c(10L, 10L, NA_integer_),
    c("10", "10", "bad"),
    c(10, 10, 10.5),
    c(10, 10, 1e12),
    c(TRUE, TRUE, TRUE)
  )) {
    bad <- .ca_allocation()
    bad$weights$area_code <- bad_areas
    testthat::expect_error(
      whep:::.crop_allocation_check(bad, 2010L),
      class = "whep_crop_allocation"
    )
  }

  # Logical weights (TRUE/FALSE) and 0-row character weights must abort
  bad_lgl <- .ca_allocation()
  bad_lgl$weights$area_weight <- c(TRUE, FALSE, TRUE)
  testthat::expect_error(
    whep:::.crop_allocation_check(bad_lgl, 2010L),
    class = "whep_crop_allocation"
  )
  bad_fb_lgl <- .ca_allocation()
  bad_fb_lgl$fallback$cropland_weight <- c(TRUE, FALSE)
  testthat::expect_error(
    whep:::.crop_allocation_check(bad_fb_lgl, 2010L),
    class = "whep_crop_allocation"
  )
  bad_zero_chr <- .ca_allocation()
  bad_zero_chr$weights <- bad_zero_chr$weights[0L, ]
  bad_zero_chr$weights$area_weight <- character(0)
  testthat::expect_error(
    whep:::.crop_allocation_check(bad_zero_chr, 2010L),
    class = "whep_crop_allocation"
  )

  # .crop_allocation_year() validates single integer year before reading pins
  testthat::local_mocked_bindings(
    .sci_read_engine_inputs = function() {
      cli::cli_abort("Unexpected engine pin read.")
    },
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.crop_allocation_year(c(2010L, 2011L), .ca_grid(), NULL, NULL, NULL),
    class = "whep_crop_allocation_year"
  )
  testthat::expect_error(
    whep:::.crop_allocation_year(2010.5, .ca_grid(), NULL, NULL, NULL),
    class = "whep_crop_allocation_year"
  )
})

testthat::test_that(".crop_allocation_cbs blocks NA==NA joins, NA CBS pooling, and duplicate mappings", {
  # NA item_prod_code never matches NA in 1-to-1 or m2m mapping paths
  bad_w <- .ca_allocation()
  bad_w$weights$item_prod_code[[3L]] <- NA_integer_
  map_1to1 <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    NA_integer_, 9999L
  )
  out_1to1 <- whep:::.crop_allocation_cbs(bad_w, map_1to1)
  testthat::expect_false(9999L %in% out_1to1$item_cbs_code)
  testthat::expect_identical(nrow(out_1to1), 2L)

  map_m2m <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    15L, 2512L,
    NA_integer_, 9999L
  )
  out_m2m <- whep:::.crop_allocation_cbs(bad_w, map_m2m)
  testthat::expect_false(9999L %in% out_m2m$item_cbs_code)
  testthat::expect_identical(nrow(out_m2m), 4L)

  # NA item_cbs_code in crosswalk never creates a bogus NA CBS group
  map_na_cbs <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    27L, NA_integer_
  )
  out_na_cbs <- whep:::.crop_allocation_cbs(.ca_allocation(), map_na_cbs)
  testthat::expect_false(anyNA(out_na_cbs$item_cbs_code))
  testthat::expect_identical(unique(out_na_cbs$item_cbs_code), 2511L)

  # Duplicate (item_prod_code, item_cbs_code) rows do not double-count area
  eq_alloc <- list(
    weights = tibble::tribble(
      ~lon, ~lat, ~area_code, ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
      0.25, 50.25, 10L, 15L, 2010L, 100, 1,
      0.75, 50.25, 10L, 16L, 2010L, 100, 1
    )
  )
  dup_map <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    15L, 2511L,
    16L, 2511L
  )
  out_dup <- whep:::.crop_allocation_cbs(eq_alloc, dup_map) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(out_dup$cell_share, c(0.5, 0.5))
})

testthat::test_that(".crop_allocation_cbs validates columns/areas and handles sum overflow", {
  map_one <- tibble::tribble(~item_prod_code, ~item_cbs_code, 15L, 2511L)

  # Malformed inputs & missing columns
  testthat::expect_error(
    whep:::.crop_allocation_cbs(NULL, map_one),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_cbs(.ca_allocation(), NULL),
    class = "whep_crop_allocation"
  )
  no_ha <- list(
    weights = dplyr::select(.ca_allocation()$weights, -"crop_area_ha")
  )
  testthat::expect_error(
    whep:::.crop_allocation_cbs(no_ha, map_one),
    "crop_area_ha"
  )
  testthat::expect_error(
    whep:::.crop_allocation_cbs(
      .ca_allocation(),
      tibble::tibble(item_prod_code = 15L)
    ),
    "item_cbs_code"
  )

  # Negative, NA, NaN, Inf, non-numeric crop_area_ha abort instead of corrupting
  for (bad_ha in list(-50, NA_real_, NaN, Inf, -Inf)) {
    bad_a <- .ca_allocation()
    bad_a$weights$crop_area_ha[[1L]] <- bad_ha
    testthat::expect_error(
      whep:::.crop_allocation_cbs(bad_a, map_one),
      class = "whep_crop_allocation"
    )
  }
  bad_ha_chr <- .ca_allocation()
  bad_ha_chr$weights$crop_area_ha <- as.character(
    bad_ha_chr$weights$crop_area_ha
  )
  testthat::expect_error(
    whep:::.crop_allocation_cbs(bad_ha_chr, map_one),
    class = "whep_crop_allocation"
  )

  # Invalid lon/lat/area_code in weights abort
  bad_lon <- .ca_allocation()
  bad_lon$weights$lon[[1L]] <- NA_real_
  testthat::expect_error(
    whep:::.crop_allocation_cbs(bad_lon, map_one),
    class = "whep_crop_allocation"
  )
  bad_ac <- .ca_allocation()
  bad_ac$weights$area_code[[1L]] <- NA_integer_
  testthat::expect_error(
    whep:::.crop_allocation_cbs(bad_ac, map_one),
    class = "whep_crop_allocation"
  )

  # Across-cell sum overflow (1e308 + 1e308 = Inf) preserves exact shares
  ovf_cell <- .ca_allocation()
  ovf_cell$weights$crop_area_ha[1:2] <- c(1e308, 1e308)
  out_ovf <- whep:::.crop_allocation_cbs(ovf_cell, map_one) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(out_ovf$cell_share, c(0.5, 0.5))
  testthat::expect_equal(sum(out_ovf$cell_share), 1)

  # Within-cell multi-prod sum overflow (1e308 + 1e308 in cell 1, 1e308 in cell 2)
  ovf_in <- list(
    weights = tibble::tribble(
      ~lon, ~lat, ~area_code, ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
      0.25, 50.25, 10L, 15L, 2010L, 1e308, 1,
      0.25, 50.25, 10L, 16L, 2010L, 1e308, 1,
      0.75, 50.25, 10L, 16L, 2010L, 1e308, 1
    )
  )
  map_pair <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    16L, 2511L
  )
  out_ovf_in <- whep:::.crop_allocation_cbs(ovf_in, map_pair) |>
    dplyr::arrange(.data$lon)
  testthat::expect_equal(out_ovf_in$cell_share, c(2 / 3, 1 / 3))
  testthat::expect_equal(sum(out_ovf_in$cell_share), 1)
})

testthat::test_that(".crop_allocation_spread validates inputs, extensive cols, and lon/lat collisions", {
  alloc <- .ca_allocation()
  tbl <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~n_t, ~label,
    10L, 15L, 2010L, 100, "a"
  )

  # Malformed table/allocation and missing required columns (even on 0-row table)
  testthat::expect_error(
    whep:::.crop_allocation_spread(NULL, alloc, "n_t"),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl, NULL, "n_t"),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(
      tibble::tibble(area_code = integer(), year = integer(), n_t = double()),
      alloc,
      "n_t"
    ),
    "item_prod_code"
  )

  # Table already carrying lon or lat aborts instead of creating corrupt tibble
  for (coord in c("lon", "lat")) {
    bad_tbl <- tbl
    bad_tbl[[coord]] <- 99
    testthat::expect_error(
      whep:::.crop_allocation_spread(bad_tbl, alloc, "n_t"),
      class = "whep_crop_allocation"
    )
  }

  # Unknown, NA, non-character, or non-numeric extensive columns abort (including 0-row)
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl, alloc, c("n_t", "does_not_exist")),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl, alloc, c("n_t", NA_character_)),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl, alloc, 1L),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl, alloc, "label"),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl[0L, ], alloc, "label"),
    class = "whep_crop_allocation"
  )
})

testthat::test_that(".crop_allocation_spread blocks NA==NA, scipen drops, fractional truncation, and bad weights", {
  # NA item_prod_code never matches NA in weights; falls back to cropland instead
  na_w_alloc <- .ca_allocation()
  na_w_alloc$weights$item_prod_code[[3L]] <- NA_integer_
  tbl_na_item <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~n_t,
    10L, NA_integer_, 2010L, 100
  )
  sp_na_item <- whep:::.crop_allocation_spread(tbl_na_item, na_w_alloc, "n_t")
  testthat::expect_equal(
    dplyr::arrange(sp_na_item$spread, .data$lon)$n_t,
    c(60, 40)
  )

  # NA area_code never matches NA in weights or fallback; lands in unplaced
  na_fb_alloc <- .ca_allocation()
  na_fb_alloc$weights$area_code <- NA_integer_
  na_fb_alloc$fallback$area_code <- NA_integer_
  tbl_na_area <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~n_t,
    NA_integer_, 15L, 2010L, 40,
    NA_integer_, 44L, 2010L, 60
  )
  sp_na_area <- whep:::.crop_allocation_spread(tbl_na_area, na_fb_alloc, "n_t")
  testthat::expect_identical(nrow(sp_na_area$spread), 0L)
  testthat::expect_identical(nrow(sp_na_area$unplaced), 2L)
  testthat::expect_equal(sum(sp_na_area$unplaced$n_t), 100)

  # Double area_code 100000 matches integer 100000L (no '1e+05' mismatch)
  big_alloc <- .ca_allocation()
  big_alloc$weights$area_code <- 100000L
  big_alloc$fallback$area_code <- 100000L
  tbl_big <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~n_t,
    100000, 15L, 2010L, 100,
    100000, 44L, 2010L, 50
  )
  sp_big <- whep:::.crop_allocation_spread(tbl_big, big_alloc, "n_t")
  testthat::expect_identical(nrow(sp_big$unplaced), 0L)
  testthat::expect_equal(sum(sp_big$spread$n_t), 150)

  # Fractional item_prod_code 15.5 must not silently truncate to 15L
  tbl_frac <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~n_t,
    10L, 15.5, 2010L, 100
  )
  sp_frac <- whep:::.crop_allocation_spread(tbl_frac, .ca_allocation(), "n_t")
  # Falls back to 0.6 / 0.4 instead of wheat's 0.75 / 0.25
  testthat::expect_equal(
    dplyr::arrange(sp_frac$spread, .data$lon)$n_t,
    c(60, 40)
  )

  # Unchecked allocation with NA, negative, Inf, or non-unit-sum weights aborts
  tbl_ok <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~n_t,
    10L, 15L, 2010L, 100
  )
  for (bad_w in list(
    c(NA_real_, 0.25),
    c(-0.25, 1.25),
    c(Inf, 0),
    c(0.5, 0.25)
  )) {
    bad_a <- .ca_allocation()
    bad_a$weights$area_weight[1:2] <- bad_w
    testthat::expect_error(
      whep:::.crop_allocation_spread(tbl_ok, bad_a, "n_t"),
      class = "whep_crop_allocation"
    )
  }
  bad_fb_sum <- .ca_allocation()
  bad_fb_sum$fallback$cropland_weight <- c(0.3, 0.3)
  tbl_fb <- tibble::tribble(
    ~area_code, ~item_prod_code, ~year, ~n_t,
    10L, 44L, 2010L, 100
  )
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl_fb, bad_fb_sum, "n_t"),
    class = "whep_crop_allocation"
  )
  bad_coord_sp <- .ca_allocation()
  bad_coord_sp$weights$lon[[1L]] <- NA_real_
  testthat::expect_error(
    whep:::.crop_allocation_spread(tbl_ok, bad_coord_sp, "n_t"),
    class = "whep_crop_allocation"
  )
})

testthat::test_that("legacy_check, check_years, and npp helpers reject edge-case corruption", {
  # Fractional or padded-character area_code cannot bypass pooling guard
  frac_tbl <- tibble::tribble(
    ~area_code, ~year, ~polity_code,
    10.1, 2010L, "POL-A",
    10.2, 2010L, "POL-B"
  )
  testthat::expect_error(
    whep:::.crop_alloc_legacy_check(frac_tbl),
    class = "whep_crop_allocation_identity"
  )
  pad_tbl <- tibble::tribble(
    ~area_code, ~year, ~polity_code,
    "10", 2010L, "POL-A",
    "010", 2010L, "POL-B"
  )
  testthat::expect_error(
    whep:::.crop_alloc_legacy_check(pad_tbl),
    class = "whep_crop_allocation_identity"
  )
  na_ac_tbl <- tibble::tribble(
    ~area_code, ~year, ~polity_code,
    NA_integer_, 2010L, "POL-A"
  )
  testthat::expect_error(
    whep:::.crop_alloc_legacy_check(na_ac_tbl),
    class = "whep_crop_allocation_identity"
  )

  # S3 integer/double year classes and non-whole/overflow years are rejected
  for (bad_yr in list(
    structure(2010L, class = "Date"),
    as.Date("2010-01-01"),
    factor(2010L),
    "2010",
    2010.5,
    Inf,
    NaN,
    NA,
    -2147483648,
    2147483648
  )) {
    testthat::expect_error(
      whep:::.crop_alloc_check_years(bad_yr),
      class = "whep_crop_allocation_year"
    )
  }

  # .n_npp_extensive_columns and .n_grid_npp reject non-data.frame / missing col
  testthat::expect_error(
    whep:::.n_npp_extensive_columns(NULL),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.n_grid_npp(NULL, .ca_allocation()),
    class = "whep_crop_allocation"
  )
  testthat::expect_error(
    whep:::.n_grid_npp(
      tibble::tibble(area_code = 10L, year = 2010L, crop_npp_n_t = 10),
      .ca_allocation()
    ),
    "item_prod_code"
  )
})

testthat::test_that("crop allocation mass conservation, scale, and permutation invariants hold", {
  # Multi-polity, multi-year, multi-regime conservation (spread + unplaced == total)
  alloc <- list(
    weights = tibble::tribble(
      ~lon, ~lat, ~polity_code, ~item_prod_code, ~year, ~crop_area_ha, ~area_weight,
      0.25, 50.25, "POL-A", 15L, 2010L, 60, 0.6,
      0.75, 50.25, "POL-A", 15L, 2010L, 40, 0.4,
      0.25, 50.25, "POL-A", 15L, 2011L, 25, 0.25,
      0.75, 50.25, "POL-A", 15L, 2011L, 75, 0.75,
      1.25, 51.25, "POL-B", 27L, 2010L, 80, 0.8,
      1.75, 51.25, "POL-B", 27L, 2010L, 20, 0.2
    ),
    fallback = tibble::tribble(
      ~lon, ~lat, ~polity_code, ~year, ~cropland_weight,
      0.25, 50.25, "POL-A", 2010L, 0.5,
      0.75, 50.25, "POL-A", 2010L, 0.5,
      0.25, 50.25, "POL-A", 2011L, 0.2,
      0.75, 50.25, "POL-A", 2011L, 0.8,
      1.25, 51.25, "POL-B", 2010L, 0.7,
      1.75, 51.25, "POL-B", 2010L, 0.3
    )
  )
  chk <- whep:::.crop_allocation_check(alloc, c(2010L, 2011L))
  tbl <- tibble::tribble(
    ~polity_code, ~item_prod_code, ~year, ~regime, ~n_t, ~area_ha, ~yield_t_ha,
    "POL-A", 15L, 2010L, "rf", 120.5, 600, 2.0,
    "POL-A", 15L, 2010L, "ir", 79.5, 400, 3.0,
    "POL-A", 44L, 2010L, "rf", 50.0, 200, 1.5,
    "POL-A", 15L, 2011L, "rf", 90.0, 300, 2.2,
    "POL-B", 27L, 2010L, "rf", 33.3, 111, 4.0,
    "POL-B", 44L, 2010L, "rf", 17.7, 55, 1.8,
    "POL-C", 15L, 2010L, "rf", 42.0, 99, 1.0
  )
  sp <- whep:::.crop_allocation_spread(tbl, chk, c("n_t", "area_ha"))
  for (col in c("n_t", "area_ha")) {
    testthat::expect_equal(
      sum(sp$spread[[col]]) + sum(sp$unplaced[[col]]),
      sum(tbl[[col]]),
      tolerance = 1e-12
    )
  }
  # Per-row exact conservation for every placed (polity, item, year, regime)
  placed_sums <- sp$spread |>
    dplyr::summarise(
      n_t = sum(.data$n_t),
      area_ha = sum(.data$area_ha),
      yield_min = min(.data$yield_t_ha),
      yield_max = max(.data$yield_t_ha),
      .by = c("polity_code", "item_prod_code", "year", "regime")
    )
  expected_placed <- dplyr::filter(tbl, .data$polity_code != "POL-C") |>
    dplyr::arrange(
      .data$polity_code,
      .data$item_prod_code,
      .data$year,
      .data$regime
    )
  placed_sums <- dplyr::arrange(
    placed_sums,
    .data$polity_code,
    .data$item_prod_code,
    .data$year,
    .data$regime
  )
  testthat::expect_equal(
    placed_sums$n_t,
    expected_placed$n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    placed_sums$area_ha,
    expected_placed$area_ha,
    tolerance = 1e-12
  )
  testthat::expect_equal(placed_sums$yield_min, expected_placed$yield_t_ha)
  testthat::expect_equal(placed_sums$yield_max, expected_placed$yield_t_ha)

  # CBS cell_share simplex, scale invariance, and permutation invariance
  map_cbs <- tibble::tribble(
    ~item_prod_code, ~item_cbs_code,
    15L, 2511L,
    27L, 2807L
  )
  cbs_base <- whep:::.crop_allocation_cbs(chk, map_cbs) |>
    dplyr::arrange(
      .data$polity_code,
      .data$year,
      .data$item_cbs_code,
      .data$lon,
      .data$lat
    )
  grp_sums <- dplyr::summarise(
    cbs_base,
    s = sum(.data$cell_share),
    .by = c("polity_code", "year", "item_cbs_code")
  )
  testthat::expect_equal(grp_sums$s, rep(1, nrow(grp_sums)), tolerance = 1e-12)
  testthat::expect_true(all(
    cbs_base$cell_share > 0 & cbs_base$cell_share <= 1
  ))

  # Positive rescaling of crop_area_ha leaves cell_share invariant
  scaled_alloc <- chk
  scaled_alloc$weights$crop_area_ha <- scaled_alloc$weights$crop_area_ha * 3.7
  cbs_scaled <- whep:::.crop_allocation_cbs(scaled_alloc, map_cbs) |>
    dplyr::arrange(
      .data$polity_code,
      .data$year,
      .data$item_cbs_code,
      .data$lon,
      .data$lat
    )
  testthat::expect_equal(
    cbs_scaled$cell_share,
    cbs_base$cell_share,
    tolerance = 1e-12
  )

  # Row permutation of weights leaves CBS cell_share invariant
  perm_alloc <- chk
  perm_alloc$weights <- perm_alloc$weights[
    rev(seq_len(nrow(perm_alloc$weights))),
  ]
  cbs_perm <- whep:::.crop_allocation_cbs(perm_alloc, map_cbs) |>
    dplyr::arrange(
      .data$polity_code,
      .data$year,
      .data$item_cbs_code,
      .data$lon,
      .data$lat
    )
  testthat::expect_equal(
    cbs_perm$cell_share,
    cbs_base$cell_share,
    tolerance = 1e-12
  )

  # Pointblank column invariants on checked weights and CBS output
  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_vals_not_null(
    chk$weights,
    columns = c(
      "lon",
      "lat",
      "polity_code",
      "item_prod_code",
      "year",
      "area_weight"
    )
  )
  pointblank::expect_col_vals_between(
    chk$weights,
    columns = "area_weight",
    left = 0,
    right = 1
  )
  pointblank::expect_col_vals_between(
    cbs_base,
    columns = "cell_share",
    left = 0,
    right = 1
  )
})
