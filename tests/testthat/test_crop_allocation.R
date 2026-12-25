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
  alloc <- whep:::.crop_allocation(2010L, .ca_grid(), inputs)
  # The carbon chain's per-year weights, built by its own helpers.
  engine <- whep:::.sci_engine_crops(2010L, .ca_grid(), inputs$engine_inputs)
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
  built <- .ca_spread(.ca_inputs())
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
    whep:::.crop_allocation(
      2010L,
      .ca_grid(),
      .ca_inputs()
    ),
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
