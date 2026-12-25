# Tests for R/n_balance.R (Module C, Task C7): build_nitrogen_balance().

# Helper fixtures --------------------------------------------------------------
# Shared minimal tables live in helper_n_balance.R (`nb_fixture_*()`).

.nb_ag_land_support <- function() {
  tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~land_use, ~area_ha,
    0.25, 50.25, 10L, 2511L, 2010L, "cropland", 1000,
    0.25, 50.25, 10L, 3000L, 2010L, "grassland", 2000
  )
}

.nb_carbon_balance <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~area_code,
    ~land_use,
    ~year,
    ~area_ha,
    ~son_change_kgn_ha,
    0.25,
    50.25,
    10L,
    "Cropland",
    2010L,
    50,
    -0.4 # negative son_change_kgn_ha means SOM sequestration is positive
  )
}

.nb_primary_prod <- function() {
  tibble::tribble(
    ~year,
    ~area_code,
    ~item_cbs_code,
    ~unit,
    ~value,
    2010L,
    10L,
    2511L,
    "ha",
    700
  )
}

.nb_crop_patterns <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~item_prod_code,
    ~harvest_fraction,
    0.25,
    50.25,
    15L,
    1
  )
}

.nb_residue_destiny_input <- function() {
  tibble::tribble(
    ~lon,
    ~lat,
    ~area_code,
    ~item_cbs_code,
    ~year,
    ~item_prod_code,
    ~residue_dm_t,
    ~region_krausmann,
    ~region_un_sub,
    0.25,
    50.25,
    10L,
    2511L,
    2010L,
    "15",
    135.75,
    "Western Europe",
    "Western Europe"
  )
}

.nb_full_data <- function() {
  list(
    bnf_input = nb_fixture_bnf_input(),
    npp_n_input = nb_fixture_npp_input(area_ha = 40),
    livestock_intake = nb_fixture_livestock_intake(),
    gridded = nb_fixture_gridded(crop = "barley"),
    nhx = nb_fixture_nhx(),
    noy = nb_fixture_noy(),
    urban_population = nb_fixture_urban_population(),
    # Named, because the default basis is the total population: the pinned
    # balances below were measured on the urban basis.
    human_n_population_basis = "urban",
    # The fixture's one human-N cell carries ~39 kt N on 1,000 ha, far above
    # its 170 t room, with no other cropland in its polity: the room cap
    # (#1336) would leave every tonne where it is and warn on every build.
    # These tests pin the balance, not the cap, which test_n_human.R pins.
    human_n_method_local_residual = "uncapped",
    cropland_ha = nb_fixture_cropland_ha(),
    cell_polity = nb_fixture_cell_polity(),
    ag_land_support = .nb_ag_land_support(),
    carbon_balance = .nb_carbon_balance(),
    primary_prod = .nb_primary_prod(),
    fertilizer = nb_fixture_fertilizer(),
    crop_allocation = .ca_static_allocation(
      nb_fixture_cell_polity(),
      .nb_crop_patterns(),
      nb_fixture_type_cropland()
    ),
    type_cropland = nb_fixture_type_cropland(),
    residue_destiny_input = .nb_residue_destiny_input()
  )
}

# Joins loss/leaching drivers for every item_cbs_code present in the
# assembled n_inputs, so the join in build_nitrogen_balance() never drops a
# row for a driver mismatch (the tests use method = "ipcc"/"ipcc2019"/
# "ipcc_fracleach", the simplest methods, to keep driver requirements small).
# Built once per run (helper_n_balance.R): it is the same list every time.
.nb_data_with_drivers <- function() {
  memo_n_fixture("nb_data_with_drivers", .nb_build_data_with_drivers)
}

.nb_build_data_with_drivers <- function() {
  data <- .nb_full_data()
  n_inputs <- whep::build_n_inputs(data = data)
  item_codes <- unique(n_inputs$item_cbs_code)
  fert_types <- c(
    "Excreta",
    "Liquid",
    "Solid",
    "SOM",
    "Synthetic",
    "Human",
    "Recycling"
  )
  data$n_balance_drivers <- tidyr::expand_grid(
    tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      area_code = 10L,
      item_cbs_code = item_codes,
      year = 2010L
    ),
    fert_type = fert_types
  ) |>
    # `climate` and `irrig_type` feed the ATL/MED options; `moisture_regime`
    # feeds the IPCC 2019 wet/dry default. The fixture sets each driver
    # independently, and "wet" keeps the wet/dry leaching defined without the
    # rainfed/irrigated split most tests here switch off.
    dplyr::mutate(
      climate = "MED",
      irrig_type = "Rainfed",
      moisture_regime = "wet"
    )
  # Leaching runs on every balance row, including the output-only SOM
  # sequestration row that carries no crop (NA item_cbs_code).
  data$n_balance_leaching_drivers <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = union(item_codes, NA_integer_),
    year = 2010L,
    moisture_regime = "wet",
    climate = "MED",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = NA_real_,
    tillage = "Not_specified",
    som_share = 0.03
  )
  data$drainage_mm <- 400
  data
}

# With no `data`, the default balance is built once per run and shared: many
# tests read one property each off that same balance. Passing `data` always
# builds afresh, so a test that changes an input really runs the builder.
.nb_run <- function(data = NULL, resolution = "grid") {
  if (is.null(data)) {
    return(memo_n_fixture(
      paste0("nb_run_", resolution),
      function() .nb_build(.nb_data_with_drivers(), resolution)
    ))
  }
  .nb_build(data, resolution)
}

.nb_build <- function(data, resolution) {
  whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    resolution = resolution,
    data = data
  )
}

# build_n_inputs() on the unchanged driver fixture, built once per run.
.nb_inputs_with_drivers <- function() {
  memo_n_fixture(
    "nb_inputs_with_drivers",
    function() whep::build_n_inputs(data = .nb_data_with_drivers())
  )
}

# Tests --------------------------------------------------------------------

testthat::test_that("calculate_npp_carbon_nitrogen runs once per build_nitrogen_balance call", {
  # build_n_inputs()'s "recycling" term and this function's own prod_n_t
  # term both need calculate_npp_carbon_nitrogen()'s result; a prior
  # version recomputed it twice despite an .n_balance_npp() cache helper
  # because the cache was never populated before the first call site ran.
  # Prepare the fixture data BEFORE mocking: .nb_data_with_drivers() makes
  # its own build_n_inputs() call to derive driver rows, which is a
  # legitimate, separate call outside build_nitrogen_balance() and must
  # not be counted here.
  data <- .nb_data_with_drivers()
  call_count <- 0
  real_fn <- whep::calculate_npp_carbon_nitrogen
  testthat::local_mocked_bindings(
    calculate_npp_carbon_nitrogen = function(...) {
      call_count <<- call_count + 1
      real_fn(...)
    },
    .package = "whep"
  )
  .nb_run(data = data)
  testthat::expect_equal(call_count, 1L)
})

testthat::test_that("balance closes: n_balance_t equals input minus output", {
  out <- .nb_run()
  testthat::expect_true(nrow(out) > 0)
  testthat::expect_true(all(
    abs(out$n_balance_t - (out$n_input_full_t - out$n_output_full_t)) < 1e-6
  ))
})

testthat::test_that("surplus_t is never negative", {
  out <- .nb_run()
  testthat::expect_true(all(out$surplus_t >= 0))
})

testthat::test_that("output-only production keys are preserved", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  inputs <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_full_t = 1
  )
  npp <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2513L,
    year = 2010L,
    product_n_t = 2
  )

  out <- whep:::.nb_add_prod_n(inputs, list(.npp_cache = npp), key)

  testthat::expect_setequal(out$item_cbs_code, c(2511L, 2513L))
  testthat::expect_equal(out$prod_n_t[out$item_cbs_code == 2513L], 2)
  testthat::expect_equal(out$n_input_full_t[out$item_cbs_code == 2513L], 0)
})

testthat::test_that("output-only residue-destiny keys are preserved", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  inputs <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2807L,
    year = 2010L,
    n_input_full_t = 1
  )
  data <- list(residue_destiny_input = .nb_residue_destiny_input())

  out <- whep:::.nb_add_residue_destiny(inputs, data, key)

  testthat::expect_setequal(out$item_cbs_code, c(2511L, 2807L))
  testthat::expect_equal(out$n_input_full_t[out$item_cbs_code == 2511L], 0)
  testthat::expect_false(anyNA(
    out$used_residue_n_t[out$item_cbs_code == 2511L]
  ))
})

testthat::test_that("bedding residue N leaves the field without leaking", {
  # whep#1005: bedding is carved out of the burn share, so the nitrogen it
  # carries stops being counted as burnt. It still LEAVES the field, so it has
  # to arrive as its own output term -- otherwise the removed nitrogen simply
  # vanishes from n_output_full_t and the surplus is overstated by it.
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  inputs <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_full_t = 1
  )
  bare <- whep:::.nb_add_residue_destiny(
    inputs,
    list(
      residue_destiny_input = .nb_residue_destiny_input(),
      residue_bedding = "fraction"
    ),
    key
  )
  bedded <- whep:::.nb_add_residue_destiny(
    inputs,
    list(
      residue_destiny_input = .nb_residue_destiny_input(),
      residue_bedding = "fraction",
      residue_bedding_fraction = 0.4
    ),
    key
  )
  removed <- function(x) {
    x$used_residue_n_t + x$bedding_residue_n_t + x$burnt_residue_n_t
  }
  testthat::expect_equal(bare$bedding_residue_n_t, 0)
  testthat::expect_gt(bedded$bedding_residue_n_t, 0)
  testthat::expect_lt(bedded$burnt_residue_n_t, bare$burnt_residue_n_t)
  testthat::expect_equal(removed(bedded), removed(bare))
})

testthat::test_that("bedded straw N comes back as a manure input", {
  # whep#1445: the bedding the balance books as leaving the field must return
  # in the housed manure it is mixed into. IPCC 2019 Eq. 10.34 puts bedding N
  # outside the storage loss term, so all of it reaches the land.
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  manure <- c("manure_solid", "manure_liquid", "excreta")
  run <- function(fraction) {
    data <- .nb_full_data()
    data$residue_bedding <- "fraction"
    data$residue_bedding_fraction <- fraction
    inputs <- suppressWarnings(whep::build_n_inputs(data = data))
    removed <- inputs |>
      dplyr::distinct(dplyr::across(dplyr::all_of(key))) |>
      whep:::.nb_add_residue_destiny(data, key)
    list(
      manure_n = sum(inputs$n_input_t[inputs$fert_type %in% manure]),
      bedding_n = sum(removed$bedding_residue_n_t)
    )
  }
  bare <- run(0)
  bedded <- run(0.4)

  testthat::expect_gt(bedded$bedding_n, 0)
  testthat::expect_equal(
    bedded$manure_n - bare$manure_n,
    bedded$bedding_n,
    tolerance = 1e-9
  )
})

testthat::test_that("a balance without bedding passes no bedding supply", {
  # A zero bedding share is a declared choice, not an absent input: the manure
  # engine then runs exactly as before bedding existed.
  data <- .nb_full_data()
  data$residue_bedding <- "fraction"
  testthat::expect_null(whep:::.ni_manure_bedding(data))
  data$residue_destiny_input <- NULL
  data$residue_bedding_fraction <- 0.4
  testthat::expect_null(whep:::.ni_manure_bedding(data))
})

testthat::test_that("the bedding supply is national, keyed on the territory", {
  # The straw is booked where it grew, the manure where the animals are; the
  # national supply is spread over the housed streams by add_manure_bedding().
  data <- .nb_full_data()
  data$residue_bedding <- "fraction"
  data$residue_bedding_fraction <- 0.4
  supply <- whep:::.ni_manure_bedding(data)

  testthat::expect_named(
    supply,
    c("year", "territory", "bedding_dm_t", "bedding_c_t", "bedding_n_t")
  )
  testthat::expect_identical(supply$territory, "AUS-1901-2025")
})

testthat::test_that("recycling and the residue removals read one destiny argument set", {
  # The residue left on the field (recycled) and the residue that leaves it
  # (used, bedding, burnt) are the two halves of one destiny split, so both
  # paths must call it with the same method, recovery variant and bedding
  # fraction.
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  residue <- dplyr::mutate(
    nb_fixture_npp_input(area_ha = 40),
    region_krausmann = "Western Europe",
    region_un_sub = "Western Europe"
  )
  data <- list(
    npp_n_input = residue,
    residue_destiny_input = residue,
    residue_destiny_recovery = "wirsenius",
    residue_bedding = "fraction",
    residue_bedding_fraction = 0.3
  )
  calls <- list()
  real <- whep::calculate_residue_destinies
  testthat::local_mocked_bindings(
    calculate_residue_destinies = function(x, ...) {
      calls[[length(calls) + 1L]] <<- list(...)
      real(x, ...)
    },
    .package = "whep"
  )
  npp <- whep:::.n_balance_npp(data)
  row <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_full_t = 1
  )
  out <- whep:::.nb_add_residue_destiny(row, data, key)
  testthat::expect_length(calls, 2L)
  testthat::expect_identical(calls[[1]], calls[[2]])
  testthat::expect_identical(calls[[1]]$recovery, "wirsenius")
  testthat::expect_identical(calls[[1]]$bedding_fraction, 0.3)
  testthat::expect_identical(calls[[1]]$method, "recovery_regional")
  # What stays plus what leaves is the whole residue nitrogen.
  testthat::expect_equal(
    npp$residue_soil_n_t +
      out$used_residue_n_t +
      out$bedding_residue_n_t +
      out$burnt_residue_n_t,
    npp$residue_n_t
  )
  testthat::expect_gt(out$bedding_residue_n_t, 0)
})

testthat::test_that("the manure bedding reads the balance's one destiny split", {
  # Recycling, the residue removals and the bedding that comes back as manure
  # are read from one destiny split with one argument set, the recovery
  # variant left at the package default. What stays plus what leaves is the
  # gross residue N, and the bedded N that leaves the field is the bedded N
  # the manure input brings back.
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  residue <- dplyr::mutate(
    nb_fixture_npp_input(area_ha = 40),
    region_krausmann = "Western Europe",
    region_un_sub = "Western Europe"
  )
  data <- list(
    npp_n_input = residue,
    residue_destiny_input = residue,
    residue_bedding = "fraction",
    residue_bedding_fraction = 0.3
  )
  calls <- list()
  real <- whep::calculate_residue_destinies
  default <- eval(formals(real)$recovery)[[1]]
  testthat::local_mocked_bindings(
    calculate_residue_destinies = function(x, ...) {
      calls[[length(calls) + 1L]] <<- list(...)
      real(x, ...)
    },
    .package = "whep"
  )
  npp <- whep:::.n_balance_npp(data)
  row <- dplyr::distinct(residue, dplyr::across(dplyr::all_of(key)))
  out <- whep:::.nb_add_residue_destiny(row, data, key)
  supply <- whep:::.ni_manure_bedding(data)

  testthat::expect_length(calls, 3L)
  testthat::expect_identical(calls[[1]], calls[[2]])
  testthat::expect_identical(calls[[1]], calls[[3]])
  testthat::expect_identical(calls[[1]]$recovery, default)
  testthat::expect_gt(out$bedding_residue_n_t, 0)
  testthat::expect_equal(
    npp$residue_soil_n_t +
      out$used_residue_n_t +
      out$bedding_residue_n_t +
      out$burnt_residue_n_t,
    npp$residue_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(supply$bedding_n_t),
    sum(out$bedding_residue_n_t),
    tolerance = 1e-12
  )
})

testthat::test_that("bedded straw N is priced as applied manure, not as excreta", {
  # add_manure_bedding() places the straw on the housed, litter-using streams
  # only, so it lands as "manure_solid" and IPCC 2019 Table 11.1 prices it with
  # EF1 for other N inputs, never with the EF3PRP of grazing deposition. The
  # excreta rows and their species mix must come out untouched. The drivers
  # are set dry, where EF1 (0.005) differs from both EF3PRP factors.
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  run <- function(fraction) {
    data <- .nb_data_with_drivers()
    data$residue_bedding <- "fraction"
    data$residue_bedding_fraction <- fraction
    data$n_balance_drivers$moisture_regime <- "dry"
    inputs <- suppressWarnings(whep::build_n_inputs(data = data))
    loss <- whep:::.nb_loss_rows(inputs, key, data) |>
      whep::calculate_soil_n2o(method = "ipcc2019")
    list(inputs = inputs, loss = loss)
  }
  type_n <- function(x, type, col = "n_input_t") {
    sum(x[[col]][x$fert_type == type])
  }
  excreta <- function(x) {
    x |>
      dplyr::filter(.data$fert_type %in% c("excreta", "Excreta")) |>
      dplyr::arrange(dplyr::across(dplyr::all_of(key)))
  }
  bare <- run(0)
  bedded <- run(0.4)
  bedding_n <- type_n(bedded$inputs, "manure_solid") -
    type_n(bare$inputs, "manure_solid")
  manure <- c("manure_solid", "manure_liquid", "excreta")

  testthat::expect_gt(bedding_n, 0)
  testthat::expect_equal(
    sum(bedded$inputs$n_input_t[bedded$inputs$fert_type %in% manure]) -
      sum(bare$inputs$n_input_t[bare$inputs$fert_type %in% manure]),
    bedding_n,
    tolerance = 1e-12
  )
  testthat::expect_gt(nrow(excreta(bare$inputs)), 0L)
  testthat::expect_identical(excreta(bedded$inputs), excreta(bare$inputs))
  testthat::expect_identical(excreta(bedded$loss), excreta(bare$loss))
  solid <- dplyr::filter(bedded$loss, .data$fert_type == "Solid")
  testthat::expect_true(all(solid$method_soil_n2o == "ipcc2019_wet_dry"))
  testthat::expect_equal(
    type_n(bedded$loss, "Solid", "n2o_direct_n_t") -
      type_n(bare$loss, "Solid", "n2o_direct_n_t"),
    bedding_n * whep:::.ipcc2019_soil_ef("EF1", "all_dry"),
    tolerance = 1e-12
  )
})

testthat::test_that("bedding residue N is an output of the full balance", {
  aggregated <- whep:::.nb_output_aggregates(tibble::tibble(
    prod_n_t = 10,
    used_residue_n_t = 2,
    bedding_residue_n_t = 3,
    burnt_residue_n_t = 1,
    grazed_weeds_n_t = 0,
    som_sequestration_n_t = 0,
    nh3_n_t = 0
  ))
  testthat::expect_equal(aggregated$n_output_full_t, 16)
})

testthat::test_that("duplicate loss-driver keys abort instead of duplicating emissions", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  n_inputs <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2511L,
    year = 2010L,
    fert_type = "synthetic",
    n_input_t = 10
  )
  drivers <- tibble::tibble(
    lon = c(0.25, 0.25),
    lat = c(50.25, 50.25),
    area_code = c(10L, 10L),
    item_cbs_code = c(2511L, 2511L),
    year = c(2010L, 2010L),
    fert_type = c("Synthetic", "Synthetic"),
    climate = c("MED", "MED")
  )

  testthat::expect_error(
    whep:::.nb_loss_rows(n_inputs, key, list(n_balance_drivers = drivers))
  )
})

testthat::test_that("a balance with no loss-relevant inputs gets zero losses", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  balance <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2511L,
    year = 2010L
  )
  n_inputs <- dplyr::mutate(balance, fert_type = "bnf", n_input_t = 10)
  methods <- list(
    nh3 = "manner",
    n2o = "ipcc2019",
    leaching = "meisinger_drainage"
  )

  out <- whep:::.nb_losses(balance, n_inputs, key, methods, list())

  testthat::expect_equal(out$nh3_n_t, 0)
  testthat::expect_equal(out$n2o_direct_n_t, 0)
  testthat::expect_equal(out$n2o_indirect_nh3_n_t, 0)
})

testthat::test_that("loss methods are validated even when no loss rows exist", {
  testthat::expect_error(whep:::.nb_methods(list(nh3 = "not_a_method")))
  testthat::expect_error(whep:::.nb_methods(list(n2o = "not_a_method")))
  testthat::expect_error(whep:::.nb_methods(list(leaching = "not_a_method")))
  testthat::expect_error(whep:::.nb_methods(list(nh_3 = "ipcc")))
})

testthat::test_that("an unknown methods name aborts with its own name (#621)", {
  # The bare `expect_error()` above is why this survived: cli's own formatter
  # error is still an error. The plural marker sat ahead of both
  # interpolations, so cli deferred it and then refused the message for
  # carrying more than one candidate quantity -- "Multiple quantities for
  # pluralization", a simpleError, on every unknown name. Assert the class and
  # the content, not just that something was thrown. Two unknown names, so the
  # plural branch is the one exercised.
  cnd <- testthat::expect_error(
    whep:::.nb_methods(list(nh_3 = "ipcc", n20 = "ipcc2019")),
    class = "rlang_error"
  )
  testthat::expect_match(conditionMessage(cnd), "nh_3")
  testthat::expect_match(conditionMessage(cnd), "n20")
  testthat::expect_match(conditionMessage(cnd), "names")
  # One unknown name takes the singular branch and must still name it.
  cnd1 <- testthat::expect_error(
    whep:::.nb_methods(list(nh_3 = "ipcc")),
    class = "rlang_error"
  )
  testthat::expect_match(conditionMessage(cnd1), "name:")
  testthat::expect_match(conditionMessage(cnd1), "nh_3")
})

testthat::test_that("example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_nitrogen_balance(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c("nue_std", "nue_som", "nue_useful", "surplus_share", "method_nh3")
  )
})

testthat::test_that("example fixture carries a positive area_ha keyed to the crop", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_nitrogen_balance(example = TRUE)
  pointblank::expect_col_exists(out, "area_ha")
  # area_ha is explicit physical agricultural support, keyed to the crop.
  testthat::expect_true(all(out$area_ha > 0))
  testthat::expect_true(rlang::has_name(out, "item_cbs_code"))
})

testthat::test_that("build_nitrogen_balance emits per-crop area_ha on the grid key", {
  testthat::skip_if_not_installed("pointblank")
  # Explicit agricultural support supplies the physical crop area (1000 ha
  # for item_cbs 2511). It must survive on the grid row so boundary pressure
  # is not computed from harvested-area proxies.
  out <- .nb_run()
  pointblank::expect_col_exists(out, "area_ha")
  crop <- dplyr::filter(out, !is.na(item_cbs_code), item_cbs_code == 2511L)
  testthat::expect_equal(nrow(crop), 1L)
  testthat::expect_equal(crop$area_ha, 1000)
  testthat::expect_true(all(crop$area_ha > 0))
})

testthat::test_that("resolution = \"polity\" sums area_ha per key over cells", {
  testthat::skip_if_not_installed("pointblank")
  grid <- .nb_run(resolution = "grid")
  polity <- .nb_run(resolution = "polity")
  pointblank::expect_col_exists(polity, "area_ha")
  # Single grid cell, so physical crop area is conserved across resolutions.
  testthat::expect_equal(
    sum(polity$area_ha),
    sum(grid$area_ha),
    tolerance = 1e-6
  )
  crop_polity <- dplyr::filter(
    polity,
    !is.na(item_cbs_code),
    item_cbs_code == 2511L
  )
  testthat::expect_equal(crop_polity$area_ha, 1000)
})

testthat::test_that("example fixture closes and has non-negative surplus", {
  out <- whep::build_nitrogen_balance(example = TRUE)
  testthat::expect_true(all(
    abs(out$n_balance_t - (out$n_input_full_t - out$n_output_full_t)) < 1e-6
  ))
  testthat::expect_true(all(out$surplus_t >= 0))
})

testthat::test_that("the N-limitation SOM cap engages and recomputes every downstream value", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")

  # Directly test the private two-pass sequence on a constructed scenario:
  # n_balance_t < 0 (deficit) and som_sequestration_n_t > 0 before the cap.
  before_cap <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_full_t = 50,
    n_input_full_nosom_t = 45,
    n_input_std_t = 45,
    n_input_som_t = 48,
    n_input_for_n2o_t = 40,
    prod_n_t = 20,
    used_residue_n_t = 5,
    bedding_residue_n_t = 0,
    burnt_residue_n_t = 2,
    grazed_weeds_n_t = 3,
    som_sequestration_n_t = 10, # would push n_output_full_t above 50+
    nh3_n_t = 30
  )
  pass1 <- whep:::.nb_indicators_pass1(before_cap)
  # n_output_full_t sums to 70 (20 + 5 + 2 + 3 + 30 + 10) against an input
  # of 50, so n_balance_t is negative.
  testthat::expect_lt(pass1$n_balance_t, 0)
  testthat::expect_gt(pass1$som_sequestration_n_t, 0)

  capped <- whep:::.nb_cap_som(pass1)
  # Capped som is pmax(0, 10 + n_balance_t), i.e. 0 here, strictly smaller
  # than the uncapped value of 10.
  testthat::expect_lt(capped$som_sequestration_n_t, pass1$som_sequestration_n_t)
  testthat::expect_equal(capped$som_sequestration_n_t, 0)

  # Recompute every downstream output/balance value from the capped SOM (the
  # SAME .nb_output_aggregates()/.nb_balance() helpers the real pipeline
  # uses), confirming nothing downstream is left stale.
  recomputed <- capped |>
    whep:::.nb_output_aggregates() |>
    whep:::.nb_balance()
  expected_output_full <- 20 + 5 + 2 + 3 + 30 + 0
  testthat::expect_equal(recomputed$n_output_full_t, expected_output_full)
  testthat::expect_equal(
    recomputed$n_balance_t,
    50 - expected_output_full,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    recomputed$surplus_t,
    pmax(0, 50 - expected_output_full)
  )
  # The stale pre-cap n_output_full_t (70) must not survive anywhere.
  testthat::expect_false(isTRUE(all.equal(recomputed$n_output_full_t, 70)))
})

testthat::test_that("resolution = \"polity\" re-aggregates resolution = \"grid\"", {
  grid <- .nb_run(resolution = "grid")
  polity <- .nb_run(resolution = "polity")

  testthat::expect_true(nrow(polity) > 0)
  # Mass-conserving input/output totals must match exactly between
  # resolutions (both were built from the same single grid cell).
  testthat::expect_equal(
    sum(polity$n_input_full_t),
    sum(grid$n_input_full_t),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(polity$prod_n_t),
    sum(grid$prod_n_t),
    tolerance = 1e-6
  )
  testthat::expect_equal(
    sum(polity$n_output_full_t),
    sum(grid$n_output_full_t),
    tolerance = 1e-6
  )
})

testthat::test_that("NUE denominators are not accidentally collapsed", {
  x <- tibble::tibble(
    n_input_std_t = 100,
    n_input_full_t = 90, # deliberately != n_input_std_t and n_input_som_t
    n_input_som_t = 80,
    prod_n_t = 40,
    n_output_residues_t = 50,
    n_output_som_t = 45,
    n_output_useful_t = 60,
    n_output_full_t = 70
  )
  out <- whep:::.nb_nue(x)

  testthat::expect_equal(out$nue_std, 40 / 100)
  testthat::expect_equal(out$nue_residues, 50 / 100)
  # nue_som and nue_useful divide by n_input_full_t (90), NOT n_input_std_t
  # (100) or n_input_som_t (80).
  testthat::expect_equal(out$nue_som, 45 / 90)
  testthat::expect_equal(out$nue_useful, 60 / 90)
  # nue_full divides by n_input_som_t (80), a THIRD distinct denominator.
  testthat::expect_equal(out$nue_full, 70 / 80)
  testthat::expect_false(isTRUE(all.equal(out$nue_som, 45 / 80)))
  testthat::expect_false(isTRUE(all.equal(out$nue_full, 70 / 90)))
})

testthat::test_that("zero-input balance rows have undefined, not infinite, ratios", {
  balance <- tibble::tibble(
    n_input_full_t = 0,
    n_output_full_t = 2
  ) |>
    whep:::.nb_balance()
  nue <- tibble::tibble(
    n_input_std_t = 0,
    n_input_full_t = 0,
    n_input_som_t = 0,
    prod_n_t = 2,
    n_output_residues_t = 2,
    n_output_som_t = 2,
    n_output_useful_t = 2,
    n_output_full_t = 2
  ) |>
    whep:::.nb_nue()

  testthat::expect_true(is.na(balance$surplus_share))
  testthat::expect_true(all(is.na(dplyr::select(
    nue,
    dplyr::starts_with("nue_")
  ))))
})

testthat::test_that("method_nh3/method_soil_n2o/method_leaching are stamped", {
  out <- .nb_run()
  testthat::expect_true(all(out$method_nh3 == "ipcc"))
  # Each soil-N2O stamp names the factor its loss rows took; a row with no
  # loss row says so.
  stamps <- unlist(strsplit(out$method_soil_n2o, "|", fixed = TRUE))
  testthat::expect_true(all(
    stamps %in%
      c("ipcc2019_no_loss_row", "ipcc2019_wet_dry", "ipcc2019_ef3prp_blend")
  ))
  testthat::expect_true(all(out$method_leaching == "ipcc_fracleach_wet"))
})

testthat::test_that("a balance row with no loss row is stamped as such", {
  # A row with no N2O-relevant input forms no loss row, so it emits nothing
  # and no factor was applied to it; its stamp must not read as a priced
  # row's, which under several methods is the bare method name.
  out <- .nb_run()
  no_loss <- out$method_soil_n2o == "ipcc2019_no_loss_row"
  testthat::expect_true(any(no_loss))
  testthat::expect_true(all(out$n_input_for_n2o_t[no_loss] == 0))
  testthat::expect_true(all(out$n2o_direct_n_t[no_loss] == 0))
  testthat::expect_true(all(out$n2o_indirect_nh3_n_t[no_loss] == 0))
  testthat::expect_true(all(
    out$method_n2o_indirect_nh3[no_loss] == "ipcc2019_no_loss_row"
  ))
  testthat::expect_false(any(out$method_soil_n2o == "ipcc2019"))
})

testthat::test_that("resolution argument is validated", {
  testthat::expect_error(
    whep::build_nitrogen_balance(resolution = "province", data = list()),
    "resolution"
  )
})

testthat::test_that("gwp argument is validated and total_gwp_co2e_kg is non-negative", {
  out <- .nb_run()
  testthat::expect_true(all(out$total_gwp_co2e_kg >= 0))
  testthat::expect_error(
    whep::build_nitrogen_balance(gwp = "ar99", data = list())
  )
})

testthat::test_that("total_gwp_co2e_kg matches the 44/28 x GWP x 1000 formula", {
  # .nb_gwp() sums the three N2O-N terms (kg... actually tonnes N), converts
  # N2O-N -> N2O via the 44/28 molecular-mass ratio (whep:::.soil_n2o_factors()
  # $n_to_n2o), applies the N2O GWP factor from whep:::.ghg_gwp_factors(gwp),
  # then scales tonnes -> kilograms (x1000). Pulling both factors from their
  # actual source (rather than hardcoding guessed numbers) means this test
  # fails if either constant, or the x1000 scaling, silently drifts.
  n_to_n2o <- whep:::.soil_n2o_factors()$n_to_n2o
  gwp_n2o_ar6 <- whep:::.ghg_gwp_factors("ar6")[["n2o"]]
  gwp_n2o_ar5 <- whep:::.ghg_gwp_factors("ar5")[["n2o"]]

  x <- tibble::tibble(
    n2o_direct_n_t = 2,
    n2o_indirect_nh3_n_t = 0.5,
    n2o_indirect_no3_n_t = 0.3
  )
  total_n2o_n_t <- 2 + 0.5 + 0.3

  out_ar6 <- whep:::.nb_gwp(x, gwp = "ar6")
  expected_ar6 <- total_n2o_n_t * n_to_n2o * gwp_n2o_ar6 * 1000
  testthat::expect_equal(
    out_ar6$total_gwp_co2e_kg,
    expected_ar6,
    tolerance = 1e-9
  )

  out_ar5 <- whep:::.nb_gwp(x, gwp = "ar5")
  expected_ar5 <- total_n2o_n_t * n_to_n2o * gwp_n2o_ar5 * 1000
  testthat::expect_equal(
    out_ar5$total_gwp_co2e_kg,
    expected_ar5,
    tolerance = 1e-9
  )
  testthat::expect_false(isTRUE(all.equal(expected_ar6, expected_ar5)))
})

testthat::test_that("SOM sequestration is kept when no NA-item input row exists", {
  # A cell in net carbon GAIN (son_change_kgn_ha < 0) emits no
  # som_mineralization input row; if it also lacks deposition/human N, x has
  # no NA-item row. A left join would drop the sequestration output entirely;
  # the full-join merge must keep it (as its own NA-item row).
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  x <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2511L, # a real crop row only; NO NA-item row present
    year = 2010L,
    prod_n_t = 40,
    used_residue_n_t = 5,
    burnt_residue_n_t = 2,
    grazed_weeds_n_t = 0,
    n_input_full_t = 100
  )
  cb <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    land_use = "Cropland",
    year = 2010L,
    area_ha = 1000,
    son_change_kgn_ha = -0.4 # negative => sequestration = 0.4 * 1000 / 1000
  )
  out <- whep:::.nb_add_som_sequestration(x, list(carbon_balance = cb), key)
  testthat::expect_equal(sum(out$som_sequestration_n_t), 0.4)
  # The sequestration lands on its own NA-item row, not the crop row.
  na_row <- out[is.na(out$item_cbs_code), ]
  testthat::expect_equal(nrow(na_row), 1L)
  testthat::expect_equal(na_row$som_sequestration_n_t, 0.4)
  # Input aggregates carried onto the output-only row default to 0, not NA.
  testthat::expect_false(anyNA(out$n_input_full_t))
  testthat::expect_false(anyNA(out$prod_n_t))
})

testthat::test_that("grazed weeds key the grass sentinel (3000L), joining grass rows", {
  # build_n_inputs()'s manure engine keys grass rows to item_cbs_code 3000L;
  # grazed weeds must use the SAME sentinel so they attach to the grass row
  # rather than an NA code that never matches it.
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")
  x <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "AUS-1901-2025",
    item_cbs_code = 3000L, # grass row from the manure engine; NO NA-item row
    year = 2010L,
    prod_n_t = 0,
    used_residue_n_t = 0,
    burnt_residue_n_t = 0,
    n_input_full_t = 20
  )
  intake <- tibble::tibble(
    year = 2010L,
    territory = "10",
    sub_territory = "0.25_50.25",
    feed_quality = "grass",
    intake_dm_t = 600
  )
  weed_coef <- whep::whep_coef_table("weed_coefs")$residue_n_kgdm_weed
  out <- whep:::.nb_add_grazed_weeds(x, list(livestock_intake = intake), key)
  # 600 * weed_coef of grazed-weeds N, attached to the single grass row
  # (no phantom NA row created).
  testthat::expect_equal(nrow(out), 1L)
  testthat::expect_equal(out$item_cbs_code, 3000L)
  testthat::expect_equal(out$grazed_weeds_n_t, 600 * weed_coef)
})

testthat::test_that("duplicate n_balance_leaching_drivers keys abort the join", {
  # A caller-supplied leaching-drivers table with a duplicate balance key
  # would fan x out and misalign the balance-key-aligned drainage_mm vector;
  # the many-to-one join must abort at the source instead.
  key <- c("area_code", "item_cbs_code", "year")
  x <- tibble::tibble(
    area_code = c(10L, 10L),
    item_cbs_code = c(2511L, 2513L),
    year = 2010L
  )
  drivers_dup <- tibble::tibble(
    area_code = 10L,
    item_cbs_code = c(2511L, 2511L, 2513L), # 2511 duplicated
    year = 2010L,
    climate = "MED"
  )
  testthat::expect_error(
    whep:::.nb_leaching_join(x, drivers_dup, key),
    "match at most 1 row"
  )
  # A unique table joins without error (one row per balance key).
  drivers_ok <- tibble::tibble(
    area_code = 10L,
    item_cbs_code = c(2511L, 2513L),
    year = 2010L,
    climate = "MED"
  )
  testthat::expect_equal(nrow(whep:::.nb_leaching_join(x, drivers_ok, key)), 2L)
})

# ---- C3b: the deposition scope reaches the published balance ------------

# whep#532: nitrogen that reached agricultural land but no single crop is a
# real mass, and a balance that spread it over cropland, over all agricultural
# land, or dropped it, is three different numbers with no way to tell them
# apart unless the choice travels with the rows.
testthat::test_that("the balance names the unattributed policy it used", {
  out <- .nb_run()

  testthat::expect_true(rlang::has_name(out, "method_unattributed"))
  testthat::expect_setequal(
    stats::na.omit(out$method_unattributed),
    "cropland_area"
  )
})

testthat::test_that("C3b: the balance names the deposition scope it used", {
  # DA-14 makes deposition scope a choice, and the two choices differ by
  # about 1.4% of the deposition term on real input. A balance that does not
  # carry the stamp is indistinguishable from one built under the other
  # scope, which is exactly how two conventions coexist unnoticed -- the
  # defect EA4 documents for the crosswalks.
  out <- .nb_run()

  testthat::expect_true(rlang::has_name(out, "method_deposition_scope"))
  testthat::expect_setequal(
    stats::na.omit(out$method_deposition_scope),
    "territory"
  )
})

testthat::test_that("C3b: the land scope reaches the balance and moves it", {
  data <- .nb_data_with_drivers()
  data$cell_polity <- dplyr::mutate(
    nb_fixture_cell_polity(),
    polity_area_ha = 2000,
    land_area_ha = 1200,
    inland_water_ha = 500,
    ice_area_ha = 300
  )
  territory <- .nb_run(data)
  data$deposition_scope <- "land"
  land <- .nb_run(data)

  testthat::expect_setequal(
    stats::na.omit(land$method_deposition_scope),
    "land"
  )
  # The stamp is not decorative: the terrestrial scope really does charge
  # less nitrogen, so a balance carrying "land" is a different number from
  # one carrying "territory".
  testthat::expect_true(
    sum(land$n_input_full_t) < sum(territory$n_input_full_t)
  )
  # And decomposing the support without asking for the land scope moves
  # nothing at all, which is what DA-14's "keep whole" decision means.
  testthat::expect_equal(
    sum(territory$n_input_full_t),
    sum(.nb_run()$n_input_full_t)
  )
})

testthat::test_that("the balance names the deposition product it used", {
  # whep#1105, the other half of the deposition provenance. The scope stamp
  # says which territory the term was credited with; this one says which
  # FIELD it came from. HaNi reproduces only a fraction of Europe's observed
  # decline (whep#1097/#1121), so a corrected field is exactly what a caller
  # is expected to inject -- and a balance built on one has to be tellable
  # apart from a balance built on raw HaNi.
  out <- .nb_run()
  testthat::expect_true(rlang::has_name(out, "method_deposition"))
  # The fixture's nhx/noy carry no tag, so build_n_deposition() records
  # "supplied" rather than relabelling them "hani".
  testthat::expect_setequal(stats::na.omit(out$method_deposition), "supplied")

  data <- .nb_data_with_drivers()
  data$nhx <- dplyr::mutate(nb_fixture_nhx(), method_deposition = "hani_emep")
  data$noy <- dplyr::mutate(nb_fixture_noy(), method_deposition = "hani_emep")
  corrected <- .nb_run(data)

  testthat::expect_setequal(
    stats::na.omit(corrected$method_deposition),
    "hani_emep"
  )
  # Renaming the field moves no number: this is provenance, not a method.
  testthat::expect_equal(
    sum(corrected$n_input_full_t),
    sum(out$n_input_full_t)
  )
})

# polity_validity threading (whep#727) ----------------------------------------

testthat::test_that("build_nitrogen_balance forwards polity_validity down", {
  testthat::skip_if_not_installed("pointblank")
  # Prepared before mocking, so the shared fixture is never built under it.
  data <- .nb_data_with_drivers()
  seen <- new.env(parent = emptyenv())
  real_n_inputs <- whep::build_n_inputs
  testthat::local_mocked_bindings(
    build_n_inputs = function(...) {
      args <- list(...)
      seen$n_inputs <- args$polity_validity
      do.call(real_n_inputs, args)
    }
  )
  out <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    polity_validity = "flag",
    data = data
  )
  testthat::expect_equal(seen$n_inputs, "flag")
  pointblank::expect_col_exists(out, "reporting_polity_out_of_span")
  testthat::expect_type(out$reporting_polity_out_of_span, "logical")
})

testthat::test_that("the balance keeps every row by default", {
  out <- .nb_run()
  testthat::expect_false(
    "reporting_polity_out_of_span" %in% names(out)
  )
})

testthat::test_that("the balance example honours polity_validity", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::build_nitrogen_balance(example = TRUE, polity_validity = "flag")
  pointblank::expect_col_exists(out, "reporting_polity_out_of_span")
})

testthat::test_that("build_nitrogen_balance validates polity_validity", {
  testthat::expect_error(
    whep::build_nitrogen_balance(
      polity_validity = "discard",
      data = list()
    ),
    "polity_validity"
  )
})

testthat::test_that("the fert_type bridge covers the whole input vocabulary", {
  # Invariant, not a transcription of the mapping: every fert_type the wide
  # balance schema guarantees must have a Title-case counterpart, or
  # .nb_loss_rows() would join NA against data$n_balance_drivers and lose the
  # driver columns. Pinned here because whep#850 rewrote the bridge off the
  # deprecated dplyr::case_match().
  vocabulary <- names(whep:::.nb_ensure_fert_cols(tibble::tibble()))
  bridged <- whep:::.nb_loss_fert_type(vocabulary)

  testthat::expect_false(anyNA(bridged))
  testthat::expect_equal(length(unique(bridged)), length(vocabulary))
  # Anything outside the vocabulary falls through to NA rather than to a wrong
  # label: an unmatched value must stay visible.
  testthat::expect_true(is.na(whep:::.nb_loss_fert_type("bogus")))
  testthat::expect_true(is.na(whep:::.nb_loss_fert_type(NA_character_)))
  testthat::expect_equal(whep:::.nb_loss_fert_type(character()), character())
})

testthat::test_that("a manufactured crop-less row carries no pressure", {
  # .nb_merge_output_term()'s full join CREATES a balance row when an output
  # term has no input row to attach to, and .nb_add_som_sequestration() books
  # its term at item_cbs_code = NA. Those rows are real, and one hop
  # downstream build_n_boundary_exceedance() filters them out -- a join that
  # manufactures rows a later filter removes. This pins the reason that round
  # trip costs nothing: every numeric column on such a row is the join's zero
  # fill except the sequestration itself, and .nb_cap_som() caps that to
  # pmax(0, inputs - other outputs) = 0. If any of those three mechanisms
  # changes, the exceedance filter starts deleting real nitrogen (#1173).
  carbon <- .nb_carbon_balance()
  booked <- sum(pmax(0, -carbon$son_change_kgn_ha) * carbon$area_ha / 1000)
  # Not vacuous: the fixture really does book sequestration at the NA item.
  testthat::expect_gt(booked, 0)

  out <- .nb_run()
  crop_less <- dplyr::filter(out, is.na(.data$item_cbs_code))
  testthat::expect_gt(nrow(crop_less), 0)
  testthat::expect_equal(sum(crop_less$som_sequestration_n_t), 0)
  testthat::expect_equal(sum(crop_less$n_input_full_t), 0)
  testthat::expect_equal(sum(crop_less$n_balance_t), 0)

  surplus <- whep::calculate_n_surplus(out)
  crop_less_surplus <- dplyr::filter(surplus, is.na(.data$item_cbs_code))
  testthat::expect_equal(sum(crop_less_surplus$surplus_n_t), 0)
  testthat::expect_equal(sum(crop_less_surplus$n_input_std_t), 0)
})

testthat::test_that("a grid balance refuses an incomplete input key", {
  # The other half of the same guarantee: crop-less rows cannot arrive from
  # the INPUT side of a gridded balance, so the manufactured rows above are
  # the only ones there are.
  data <- .nb_data_with_drivers()
  inputs <- .nb_inputs_with_drivers()
  data$n_inputs <- dplyr::bind_rows(
    inputs,
    dplyr::mutate(
      inputs[1, ],
      item_cbs_code = NA_integer_,
      n_input_t = 1000
    )
  )
  testthat::expect_error(.nb_run(data = data), "complete grid and item keys")
})

# ---- whep#1034: removals that go absent must not become zero ---------------
#
# Each output term below is merged onto the balance by a full join and
# zero-filled, and the balance is then input minus output. So a term that
# silently lands as zero leaves n_balance_t == n_input_full_t -
# n_output_full_t holding exactly: the identity cannot see it, and the surplus
# absorbs the whole lost removal. These tests assert the identity HOLDS on the
# zero-filled row and that the guard fires anyway.

.nb_zero_removal_row <- function() {
  tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 3000L,
    year = 2010L,
    n_input_full_t = 20,
    prod_n_t = 0,
    used_residue_n_t = 0,
    bedding_residue_n_t = 0,
    burnt_residue_n_t = 0,
    grazed_weeds_n_t = 0,
    nh3_n_t = 0,
    som_sequestration_n_t = 0
  )
}

# The balance key alone, before any output term is merged onto it.
.nb_bare_key_row <- function(item_cbs_code = 3000L) {
  dplyr::mutate(
    dplyr::select(.nb_zero_removal_row(), lon:n_input_full_t),
    item_cbs_code = item_cbs_code
  )
}

.nb_balance_closes <- function(row) {
  out <- whep:::.nb_indicators_pass1(row)
  isTRUE(all.equal(out$n_balance_t, out$n_input_full_t - out$n_output_full_t))
}

.nb_grass_intake <- function(feed_quality = "grass", intake_dm_t = 600) {
  tibble::tibble(
    year = 2010L,
    territory = "10",
    sub_territory = "0.25_50.25",
    feed_quality = feed_quality,
    intake_dm_t = intake_dm_t
  )
}

testthat::test_that("a moved feed_quality label cannot pass as no grazing", {
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")
  bare <- dplyr::mutate(.nb_bare_key_row(), polity_code = "AUS-1901-2025") |>
    dplyr::select(-"area_code")
  expect_supplied_guard(
    identity = .nb_balance_closes(.nb_zero_removal_row()),
    guard = whep:::.nb_add_grazed_weeds(
      bare,
      list(livestock_intake = .nb_grass_intake(feed_quality = "Grass")),
      key
    ),
    class = "whep_absent_label"
  )
})

testthat::test_that("grass rows that carry no dry matter are refused", {
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")
  bare <- dplyr::mutate(.nb_bare_key_row(), polity_code = "AUS-1901-2025") |>
    dplyr::select(-"area_code")
  expect_supplied_guard(
    identity = .nb_balance_closes(.nb_zero_removal_row()),
    guard = whep:::.nb_add_grazed_weeds(
      bare,
      list(livestock_intake = .nb_grass_intake(intake_dm_t = NA_real_)),
      key
    )
  )
})

testthat::test_that("residue destinies no N coefficient joins are refused", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  destiny <- dplyr::mutate(
    .nb_residue_destiny_input(),
    item_prod_code = "0015"
  )
  expect_supplied_guard(
    identity = .nb_balance_closes(.nb_zero_removal_row()) &&
      sum(destiny$residue_dm_t) > 0,
    guard = whep:::.nb_add_residue_destiny(
      .nb_bare_key_row(2511L),
      list(residue_destiny_input = destiny),
      key
    )
  )
})

# ---- Rainfed/irrigated split -----------------------------------------------

.nb_run_regime <- function(regime, data = .nb_data_with_drivers()) {
  whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = regime
    ),
    data = data
  )
}

# Shares for every grid key of the unsplit balance, so the split is offline.
.nb_regime_share_fixture <- function(unsplit, area = 0.3, yield = 0.6) {
  unsplit |>
    dplyr::distinct(
      .data$lon,
      .data$lat,
      .data$area_code,
      .data$item_cbs_code,
      .data$year
    ) |>
    dplyr::mutate(
      irrigated_area_share = area,
      irrigated_yield_share = yield
    )
}

# The unsplit balance, the share fixture built on it, and the yield split it
# feeds are the same in every regime test, so each is built once per run.
# regime = "none" on the default data is exactly the call .nb_run() makes.
.nb_regime_unsplit <- function() {
  .nb_run()
}

.nb_regime_split_data <- function() {
  memo_n_fixture("nb_regime_split_data", function() {
    data <- .nb_data_with_drivers()
    data$regime_shares <- .nb_regime_share_fixture(.nb_regime_unsplit())
    data
  })
}

.nb_regime_yield_split <- function() {
  memo_n_fixture(
    "nb_regime_yield_split",
    function() .nb_run_regime("yield_split", data = .nb_regime_split_data())
  )
}

testthat::test_that("the regime split conserves the unsplit balance", {
  testthat::skip_if_not_installed("pointblank")
  unsplit <- .nb_regime_unsplit()
  split <- .nb_regime_yield_split()
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  additive <- c(
    "n_input_full_t",
    "n_input_std_t",
    "prod_n_t",
    "used_residue_n_t",
    "area_ha",
    "grazed_weeds_n_t",
    "som_sequestration_n_t",
    "n_output_full_t",
    "n_balance_t",
    "nh3_n_t",
    "n2o_direct_n_t"
  )
  summed <- split |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(additive), sum),
      .by = dplyr::all_of(key)
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(key)))
  base <- unsplit |>
    dplyr::select(dplyr::all_of(c(key, additive))) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(key)))
  testthat::expect_equal(nrow(split), 2L * nrow(unsplit))
  for (col in additive) {
    testthat::expect_equal(summed[[col]], base[[col]], tolerance = 1e-9)
  }
  pointblank::expect_col_vals_in_set(
    split,
    "water_regime",
    c("rainfed", "irrigated")
  )
  testthat::expect_true(all(split$method_regime == "yield_split"))
  testthat::expect_true(all(split$method_regime_split == "regime_shares"))
})

testthat::test_that("the regime split weights production by the yield share", {
  unsplit <- .nb_regime_unsplit()
  split <- .nb_regime_yield_split()
  irrigated <- dplyr::filter(split, .data$water_regime == "irrigated")
  base <- unsplit |>
    dplyr::select("lon", "lat", "item_cbs_code", "prod_n_t", "area_ha") |>
    dplyr::rename(prod_base = "prod_n_t", area_base = "area_ha")
  joined <- dplyr::inner_join(
    irrigated,
    base,
    by = c("lon", "lat", "item_cbs_code")
  )
  testthat::expect_equal(joined$prod_n_t, 0.6 * joined$prod_base)
  testthat::expect_equal(joined$area_ha, 0.3 * joined$area_base)
})

testthat::test_that("area_split replaces the yield share by the area share", {
  unsplit <- .nb_regime_unsplit()
  split <- .nb_run_regime("area_split", data = .nb_regime_split_data())
  irrigated <- dplyr::filter(split, .data$water_regime == "irrigated")
  total <- sum(unsplit$prod_n_t)
  testthat::expect_equal(sum(irrigated$prod_n_t), 0.3 * total)
  testthat::expect_true(all(split$method_regime == "area_split"))
})

testthat::test_that("the regime split aborts when no shares can be built", {
  # A regime layer that covers none of the balance's cells: the real share
  # path runs and builds nothing. The layer is supplied, so the default
  # readers (the gridded crop areas and the country grid, both pins) are
  # never reached; the pin reader is stubbed to abort under its own class
  # so that a regression reaching one fails here instead of going online.
  testthat::local_mocked_bindings(
    whep_read_file = function(file_alias, ...) {
      cli::cli_abort("Pin {.val {file_alias}} read.", class = "t_pin_read")
    },
    .download_input = function(file_alias, ...) {
      cli::cli_abort("Pin {.val {file_alias}} read.", class = "t_pin_read")
    },
    .package = "whep"
  )
  data <- .nb_data_with_drivers()
  data$regime_areas <- tibble::tibble(
    lon = 100.25,
    lat = -10.25,
    area_code = 10L,
    item_prod_code = 56L,
    year = 2010L,
    rainfed_ha = 50,
    irrigated_ha = 50
  )
  testthat::expect_error(
    .nb_run_regime("yield_split", data = data),
    class = "whep_regime_shares_missing"
  )
})

testthat::test_that("build_nitrogen_balance validates methods$regime", {
  testthat::expect_error(.nb_run_regime("tiled"), "regime")
})
testthat::test_that("the balance names the human-N population basis it used", {
  out <- .nb_run()
  testthat::expect_setequal(
    stats::na.omit(out$method_human_population),
    "urban_population"
  )
  testthat::expect_setequal(
    stats::na.omit(out$method_human_kgn_cap),
    "kg_n_per_urban_inhabitant"
  )

  data <- .nb_data_with_drivers()
  data$urban_population <- NULL
  data$total_population <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    year = 2010L,
    population = 30898536
  )
  data$human_n_population_basis <- "total"
  total <- .nb_run(data)
  testthat::expect_setequal(
    stats::na.omit(total$method_human_population),
    "total_population"
  )
  testthat::expect_setequal(
    stats::na.omit(total$method_human_kgn_cap),
    "kg_n_per_total_inhabitant"
  )
  # The default basis is the total population.
  data$human_n_population_basis <- NULL
  testthat::expect_identical(.nb_run(data), total)
})

testthat::test_that("inputs and drivers keyed by the former urban names balance the same", {
  # A table built before the rename says "urban" / "Urban" / method_urban_*.
  # Unrecognised, "urban" would get a pivot column outside every sum and be
  # skipped by the loss filter, so its nitrogen would leave the balance
  # silently; it is translated instead, with a deprecation warning.
  data <- .nb_data_with_drivers()
  current <- .nb_run()
  inputs <- .nb_inputs_with_drivers()
  legacy <- data
  legacy$n_inputs <- inputs |>
    dplyr::mutate(
      fert_type = dplyr::if_else(
        .data$fert_type == "human",
        "urban",
        .data$fert_type
      )
    ) |>
    dplyr::rename(
      method_urban_population = "method_human_population",
      method_urban_kgn_cap = "method_human_kgn_cap"
    )
  legacy$n_balance_drivers <- legacy$n_balance_drivers |>
    dplyr::mutate(
      fert_type = dplyr::if_else(
        .data$fert_type == "Human",
        "Urban",
        .data$fert_type
      )
    )
  testthat::expect_gt(sum(inputs$fert_type == "human"), 0L)
  suppressWarnings(testthat::expect_warning(
    out <- .nb_run(legacy),
    class = "whep_urban_fert_type_deprecated"
  ))
  testthat::expect_equal(out, current)
})

testthat::test_that("the default manure source reproduces the pre-option balance", {
  # Written by the code before the manure-source option existed (whep main at
  # 5421973b), relabelled for the human-N rename; see test_n_balance_inputs.R.
  # That code recycled the gross residue N; the recycling default is now the
  # soil-returned residue, so the gross basis is asked for to keep this
  # test's subject the manure source. Held at the as-shipped EF3 it was
  # written under (whep#601), and at the legacy residue feed share, which it
  # predates (whep#1398).
  golden <- readRDS(testthat::test_path(
    "fixtures",
    "n_inputs_default_golden.rds"
  ))
  # The golden predates the wet/dry methods: its N2O columns are the ATL/MED
  # option on this fixture's MED climate, and its FracLEACH is the 0.24 that
  # today's wet rows take. Built with those options, every number must still
  # match; only the stamps name the options more precisely now. It also
  # predates the sourced bedding share (whep#1005), so it is reproduced under
  # the rule it was written with: no bedding.
  data <- .nb_data_with_drivers()
  data$recycling_residue_basis <- "total_residue"
  data$methods <- list(losses = list(ef3_source = "as_shipped"))
  data$residue_feed_share <- "legacy"
  data$residue_bedding <- "fraction"
  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019_atl_med",
      n2o_indirect = "ipcc2019_atl_med",
      # The golden predates FracLEACH on the N added (whep#1535).
      leaching = "fracleach_surplus",
      regime = "none"
    ),
    data = data
  ))
  # Rows with no N2O-relevant input carry the method and the reason.
  atl_med <- c("ipcc2019_atl_med", "ipcc2019_atl_med_no_loss_row")
  testthat::expect_true(all(out$method_soil_n2o %in% atl_med))
  testthat::expect_true(all(out$method_n2o_indirect_nh3 %in% atl_med))
  testthat::expect_true(all(out$method_leaching == "fracleach_surplus_wet"))
  # Added after the golden: the retained-in-profile term (zero on wet rows),
  # the drivers' provenance and the class the leaching drivers carry.
  testthat::expect_true(all(out$retained_profile_n_t == 0))
  testthat::expect_true(all(out$method_drivers == "supplied"))
  testthat::expect_true(all(out$moisture_regime == "wet"))
  testthat::expect_identical(
    out |>
      dplyr::select(
        -"method_manure",
        -"method_n2o_indirect_nh3",
        -"retained_profile_n_t",
        -"method_drivers",
        -"moisture_regime"
      ) |>
      dplyr::mutate(
        method_soil_n2o = "ipcc2019",
        method_leaching = "ipcc_fracleach"
      ),
    golden$balance_grid
  )
  # Keys with no manure row carry no manure stamp.
  testthat::expect_identical(
    unique(stats::na.omit(out$method_manure)),
    "livestock_intake"
  )
})

testthat::test_that("the residue feed share moves only the residue split", {
  # whep#1398: switching the feed share moves recovered residue N between the
  # fed and the burned destinies. Everything else in the balance, the
  # surplus included, is identical.
  data <- .nb_data_with_drivers()
  data$residue_feed_share <- "legacy"
  legacy <- suppressMessages(.nb_build(data, "grid"))
  current <- suppressMessages(.nb_run())
  split <- c(
    "used_residue_n_t",
    "burnt_residue_n_t",
    "n_output_residues_t",
    "n_output_useful_t",
    "nue_residues",
    "nue_useful"
  )
  testthat::expect_identical(
    dplyr::select(current, -dplyr::all_of(split)),
    dplyr::select(legacy, -dplyr::all_of(split))
  )
  testthat::expect_false(identical(
    current$used_residue_n_t,
    legacy$used_residue_n_t
  ))
  testthat::expect_equal(
    current$used_residue_n_t + current$burnt_residue_n_t,
    legacy$used_residue_n_t + legacy$burnt_residue_n_t
  )
})

# whep#1078: the default ammonia method (MANNER) needs per-row driver columns
# that no reader in the package produces (only windspeed_ms has one,
# read_lpjml_wind()). Without them the balance used to assemble every input --
# the NPP chain, build_n_inputs() -- and only then abort inside calculate_nh3().
# The stub below stands for that expensive work: reaching it means the refusal
# came too late.
.nb_stub_assembly <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    .n_balance_npp = function(...) {
      cli::cli_abort("assembly reached", class = "nb_test_assembly_reached")
    },
    .package = "whep",
    .env = env
  )
}

testthat::test_that("the default bedding share returns its N as manure", {
  # whep#1005: the Wirsenius bedding share carves bedding out of the burnt
  # residue, so the residue leaving the field only changes term. Since
  # whep#1445 the bedded straw comes back in the housed manure, so the N input
  # rises by exactly the bedded N and nothing else enters.
  data <- .nb_data_with_drivers()
  data$residue_bedding <- "fraction"
  bare <- suppressMessages(.nb_run(data))
  bedded <- suppressMessages(.nb_run())
  testthat::expect_gt(sum(bedded$bedding_residue_n_t), 0)
  testthat::expect_equal(sum(bare$bedding_residue_n_t), 0)
  testthat::expect_equal(
    bedded$bedding_residue_n_t + bedded$burnt_residue_n_t,
    bare$burnt_residue_n_t
  )
  testthat::expect_equal(bedded$used_residue_n_t, bare$used_residue_n_t)
  testthat::expect_equal(
    sum(bedded$n_input_full_t) - sum(bare$n_input_full_t),
    sum(bedded$bedding_residue_n_t),
    tolerance = 1e-9
  )
})

testthat::test_that("default MANNER ammonia without drivers is refused before any assembly", {
  .nb_stub_assembly()
  testthat::expect_error(
    whep::build_nitrogen_balance(data = list()),
    class = "whep_error_nh3_drivers_absent"
  )
  testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = list(nh3 = "manner_default"),
      data = list()
    ),
    class = "whep_error_nh3_drivers_absent"
  )
})

testthat::test_that("the refusal names the IPCC alternative and the wind reader", {
  .nb_stub_assembly()
  err <- rlang::catch_cnd(
    whep::build_nitrogen_balance(data = list()),
    classes = "whep_error_nh3_drivers_absent"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  testthat::expect_match(msg, "ipcc", fixed = TRUE)
  testthat::expect_match(msg, "read_lpjml_wind", fixed = TRUE)
})

testthat::test_that("MANNER drivers lacking windspeed_ms are refused before any assembly", {
  .nb_stub_assembly()
  drivers <- tibble::tribble(
    ~fert_type, ~manner_fertiliser, ~rainfall_mm, ~irrigated, ~technique,
    ~system, ~temp_c, ~incorporation_delay_h, ~species,
    "Liquid", "cattle_slurry", 40, FALSE, "Broadcast",
    "Arable", 15, 24, "Cattle"
  )
  err <- rlang::catch_cnd(
    whep::build_nitrogen_balance(data = list(n_balance_drivers = drivers)),
    classes = c("whep_error_nh3_missing_driver", "nb_test_assembly_reached")
  )
  testthat::expect_s3_class(err, "whep_error_nh3_missing_driver")
  testthat::expect_match(conditionMessage(err), "windspeed_ms", fixed = TRUE)
})

testthat::test_that("the entry check lets complete drivers and the IPCC method through", {
  .nb_stub_assembly()
  # Recycling/SOM never reach calculate_nh3() (.nb_losses() zeroes them), so an
  # NA manner_fertiliser there must not demand the organic driver set.
  drivers <- tibble::tribble(
    ~fert_type, ~manner_fertiliser, ~soil_ph, ~rate_kg_ha, ~rainfall_mm,
    ~irrigated, ~temp_c, ~temp_c_annual_mean,
    "Synthetic", "Urea", 6, 50, 0, FALSE, 8.6, 8.6,
    "Recycling", NA, NA, NA, NA, NA, NA, NA
  )
  # The default Meisinger leaching reads its own driver table, which the
  # caller supplies too: build_n_loss_drivers() has no Meisinger drivers yet.
  testthat::expect_error(
    whep::build_nitrogen_balance(
      data = list(
        n_balance_drivers = drivers,
        n_balance_leaching_drivers = tibble::tibble(fert_type = "Synthetic")
      )
    ),
    class = "nb_test_assembly_reached"
  )
  testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = list(nh3 = "ipcc", leaching = "ipcc_fracleach"),
      data = list()
    ),
    class = "nb_test_assembly_reached"
  )
})

# ---- IPCC 2019 wet/dry loss methods ---------------------------------------

.nb_run_methods <- function(data = .nb_data_with_drivers(), ...) {
  whep::build_nitrogen_balance(
    methods = utils::modifyList(
      list(nh3 = "ipcc", leaching = "ipcc_fracleach", regime = "none"),
      list(...)
    ),
    data = data
  )
}

testthat::test_that("the indirect N2O method is a validated methods entry", {
  m <- whep:::.nb_methods(list())
  testthat::expect_identical(m$n2o, "ipcc2019")
  testthat::expect_identical(m$n2o_indirect, "ipcc2019")
  testthat::expect_identical(
    whep:::.nb_methods(list(n2o_indirect = "ipcc2019_atl_med"))$n2o_indirect,
    "ipcc2019_atl_med"
  )
  testthat::expect_identical(
    whep:::.nb_methods(list(n2o = "ipcc2019_atl_med"))$n2o,
    "ipcc2019_atl_med"
  )
  testthat::expect_error(
    whep:::.nb_methods(list(n2o_indirect = "aguilera")),
    class = "rlang_error"
  )
})

testthat::test_that("the loss rows carry the N-weighted excreta share", {
  # 10 t at a CPP share of 0.2 and 30 t at 0.6 on one key: 0.5 by N.
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  n_inputs <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~fert_type, ~n_input_t,
    ~excreta_cpp_share, ~method_excreta_species,
    0.25, 50.25, 10L, 3000L, 2010L, "excreta", 10, 0.2,
    "engine_livestock_category",
    0.25, 50.25, 10L, 3000L, 2010L, "excreta", 30, 0.6,
    "engine_livestock_category",
    0.25, 50.25, 10L, 3000L, 2010L, "synthetic", 5, NA, NA
  )
  rows <- whep:::.nb_loss_rows(n_inputs, key, list())
  excreta <- dplyr::filter(rows, .data$fert_type == "Excreta")
  testthat::expect_equal(excreta$n_input_t, 40)
  testthat::expect_equal(excreta$excreta_cpp_share, 0.5, tolerance = 1e-12)
  testthat::expect_identical(
    excreta$method_excreta_species,
    "engine_livestock_category"
  )
  testthat::expect_true(is.na(rows$excreta_cpp_share[
    rows$fert_type != "Excreta"
  ]))
  # One excreta row of unknown mix leaves the whole key without a share.
  n_inputs$excreta_cpp_share[2] <- NA
  n_inputs$method_excreta_species[2] <- NA
  unknown <- whep:::.nb_loss_rows(n_inputs, key, list())
  testthat::expect_true(is.na(
    unknown$excreta_cpp_share[unknown$fert_type == "Excreta"]
  ))
})

testthat::test_that("fallback-labelled excreta is pooled apart from grazing excreta", {
  # Collected manure labelled excreta only as a fallback is priced as
  # applied manure, so it must not pool with (and erase the mix of) the
  # grazing excreta of the same key.
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  n_inputs <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~year, ~fert_type, ~n_input_t,
    ~excreta_cpp_share, ~method_excreta_species,
    0.25, 50.25, 10L, 3000L, 2010L, "excreta", 10, 0.2,
    "engine_livestock_category",
    0.25, 50.25, 10L, 3000L, 2010L, "excreta", 30, NA,
    "fallback_label_no_species",
    0.25, 50.25, 10L, 3000L, 2010L, "excreta", 5, NA,
    "fallback_label_no_species"
  )
  rows <- whep:::.nb_loss_rows(n_inputs, key, list())
  testthat::expect_identical(nrow(rows), 2L)
  grazing <- rows[
    rows$method_excreta_species %in% "engine_livestock_category",
  ]
  fallback <- rows[
    rows$method_excreta_species %in% "fallback_label_no_species",
  ]
  testthat::expect_equal(grazing$n_input_t, 10)
  testthat::expect_equal(grazing$excreta_cpp_share, 0.2)
  testthat::expect_equal(fallback$n_input_t, 35)
  testthat::expect_true(is.na(fallback$excreta_cpp_share))
  # Priced in the cascade: the grazing part at the wet EF3PRP blend, the
  # fallback part at wet EF1 for other N inputs (0.006).
  priced <- rows |>
    dplyr::mutate(moisture_regime = "wet") |>
    whep::calculate_soil_n2o(method = "ipcc2019")
  testthat::expect_equal(
    sum(priced$n2o_direct_n_t),
    10 * (0.2 * 0.006 + 0.8 * 0.003) + 35 * 0.006,
    tolerance = 1e-12
  )
})

testthat::test_that("the default balance prices its loss rows with the wet IPCC factors", {
  testthat::skip_if_not_installed("pointblank")
  out <- .nb_run_methods()
  inputs <- .nb_inputs_with_drivers()
  n_of <- function(type) sum(inputs$n_input_t[inputs$fert_type == type])
  synthetic <- n_of("synthetic")
  others <- sum(purrr::map_dbl(
    c(
      "manure_liquid",
      "manure_solid",
      "som_mineralization",
      "human",
      "recycling"
    ),
    n_of
  ))
  excreta <- inputs[inputs$fert_type == "excreta", ]
  # Table 11.1: wet EF1 0.016 synthetic, 0.006 other; the grass excreta take
  # the EF3PRP blend of their CPP share (0.006 wet CPP, 0.003 SO).
  excreta_ef <- excreta$excreta_cpp_share *
    0.006 +
    (1 - excreta$excreta_cpp_share) * 0.003
  expected <- 0.016 *
    synthetic +
    0.006 * others +
    sum(excreta$n_input_t * excreta_ef)
  testthat::expect_gt(nrow(excreta), 0L)
  testthat::expect_equal(sum(out$n2o_direct_n_t), expected, tolerance = 1e-12)
  # Table 11.3: wet EF4 0.014 on every tonne volatilised.
  testthat::expect_equal(
    sum(out$n2o_indirect_nh3_n_t),
    0.014 * sum(out$nh3_n_t),
    tolerance = 1e-12
  )
  stamps <- unlist(strsplit(stats::na.omit(out$method_soil_n2o), "|", TRUE))
  testthat::expect_true(all(
    stamps %in%
      c("ipcc2019_no_loss_row", "ipcc2019_wet_dry", "ipcc2019_ef3prp_blend")
  ))
  grass <- out[out$item_cbs_code %in% 3000L, ]
  testthat::expect_identical(grass$method_soil_n2o, "ipcc2019_ef3prp_blend")
  pointblank::expect_col_vals_in_set(
    out,
    "method_n2o_indirect_nh3",
    c("ipcc2019_no_loss_row", "ipcc2019_wet_dry")
  )
})

testthat::test_that("the ATL/MED options reproduce the former balance", {
  # Golden totals of this fixture at commit bb604f8b, before the wet/dry
  # method took the `ipcc2019` name (MED, so EF1 0.005 and the Rainfed ef on
  # NH3). FracLEACH 0.24 on every row then equals today's wet rows. The
  # golden also predates the sourced bedding share (whep#1005), so it is
  # reproduced under the rule it was written with: no bedding, and it
  # recycled the gross residue N.
  data <- .nb_data_with_drivers()
  data$methods <- list(losses = list(ef3_source = "as_shipped"))
  data$residue_feed_share <- "legacy"
  data$residue_bedding <- "fraction"
  data$recycling_residue_basis <- "total_residue"
  # It also predates FracLEACH on the N added (whep#1535).
  out <- .nb_run_methods(
    data = data,
    n2o = "ipcc2019_atl_med",
    n2o_indirect = "ipcc2019_atl_med",
    leaching = "fracleach_surplus"
  )
  testthat::expect_equal(
    sum(out$n2o_direct_n_t),
    195.67972956176624,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(out$n2o_indirect_nh3_n_t),
    22.162198946713094,
    tolerance = 1e-12
  )
  testthat::expect_equal(sum(out$no3_n_t), 8139.995079404959, tolerance = 1e-12)
  # Rows with no N2O-relevant input carry the method and the reason.
  atl_med <- c("ipcc2019_atl_med", "ipcc2019_atl_med_no_loss_row")
  testthat::expect_true(all(out$method_soil_n2o %in% atl_med))
  testthat::expect_true(all(out$method_n2o_indirect_nh3 %in% atl_med))
})

testthat::test_that("ipcc_fracleach leaches 0.24 of the N added, capped at the surplus", {
  out <- .nb_run_methods()
  expected <- pmin(out$n_input_for_n2o_t * 0.24, out$surplus_t)
  testthat::expect_equal(out$no3_n_t, expected, tolerance = 1e-9)
  testthat::expect_true(any(out$no3_n_t > 0))
  testthat::expect_true(any(out$no3_n_t < 0.24 * out$surplus_t))
  testthat::expect_true(any(out$no3_n_t > 0.24 * out$surplus_t))
  testthat::expect_equal(
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    out$surplus_t,
    tolerance = 1e-9
  )
})

testthat::test_that("the balance refuses loss drivers without a moisture regime", {
  data <- .nb_data_with_drivers()
  data$n_balance_drivers$moisture_regime <- NULL
  testthat::expect_error(
    .nb_run_methods(data),
    class = "whep_missing_moisture_regime"
  )
})

testthat::test_that("a driver table keyed on the former excreta label is refused", {
  # build_n_inputs()'s excreta now reaches the losses as "Excreta"; drivers
  # still keyed on "Excreta_other" leave those rows without a moisture regime.
  data <- .nb_data_with_drivers()
  data$n_balance_drivers <- dplyr::mutate(
    data$n_balance_drivers,
    fert_type = dplyr::if_else(
      .data$fert_type == "Excreta",
      "Excreta_other",
      .data$fert_type
    )
  )
  err <- testthat::expect_error(
    .nb_run_methods(data),
    class = "whep_moisture_regime_na"
  )
  testthat::expect_match(cli::ansi_strip(conditionMessage(err)), "1 row")
})

testthat::test_that("dry irrigated parts leach and dry rainfed parts do not", {
  data <- .nb_regime_split_data()
  data$n_balance_leaching_drivers$moisture_regime <- "dry"
  out <- .nb_run_methods(data, regime = "yield_split")
  irrigated <- out$water_regime == "irrigated"
  # 0.24 of the N added (Eq. 11.10), capped at the surplus (whep#1535).
  testthat::expect_equal(
    out$no3_n_t[irrigated],
    pmin(0.24 * out$n_input_for_n2o_t, out$surplus_t)[irrigated],
    tolerance = 1e-12
  )
  testthat::expect_true(all(out$no3_n_t[!irrigated] == 0))
  testthat::expect_true(all(
    out$method_leaching[irrigated] %in%
      c(
        "ipcc_fracleach_dry_irrigated",
        "ipcc_fracleach_dry_irrigated_capped_surplus"
      )
  ))
  testthat::expect_true(all(
    out$method_leaching[!irrigated] == "ipcc_fracleach_dry_rainfed_retained"
  ))
  testthat::expect_gt(sum(out$surplus_t[irrigated]), 0)
})

testthat::test_that("an unsplit dry balance cannot choose a leaching fraction", {
  data <- .nb_data_with_drivers()
  data$n_balance_leaching_drivers$moisture_regime <- "dry"
  testthat::expect_error(
    .nb_run_methods(data),
    class = "whep_missing_water_regime"
  )
})

testthat::test_that("aguilera blends the grass excreta modifier in the balance", {
  out <- .nb_run_methods(
    n2o = "aguilera",
    n2o_indirect = "ipcc2019_atl_med"
  )
  grass <- out[out$item_cbs_code %in% 3000L, ]
  testthat::expect_identical(grass$method_soil_n2o, "aguilera_excreta_blend")
  excreta <- .nb_inputs_with_drivers() |>
    dplyr::filter(.data$fert_type == "excreta")
  # MED / Rainfed: ef 0.0027; mf 0.20 (cattle/monogastric), 0.30 (other).
  mf <- excreta$excreta_cpp_share *
    0.20 +
    (1 - excreta$excreta_cpp_share) * 0.30
  testthat::expect_equal(
    grass$n2o_direct_n_t,
    sum(excreta$n_input_t * 0.0027 * mf),
    tolerance = 1e-12
  )
})

testthat::test_that("the balance example carries the method columns a build returns", {
  example <- whep::build_nitrogen_balance(example = TRUE)
  built <- .nb_run_methods()
  method_cols <- grep("^method_", names(example), value = TRUE)
  testthat::expect_true(all(method_cols %in% names(built)))
  testthat::expect_true("method_n2o_indirect_nh3" %in% method_cols)
  testthat::expect_identical(example$method_soil_n2o, "ipcc2019_wet_dry")
})

# ---- WHEP-built loss drivers ------------------------------------------------

.nb_ipcc_methods <- function(...) {
  utils::modifyList(
    list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "yield_split"
    ),
    list(...)
  )
}

# The split fixture without its driver tables, and the layers the builder
# reads in their place: the fixture cell's own wet/dry classes for its crop
# (2511 wet irrigated, dry rainfed) and a dry 30-year climate for the cell,
# which classes every row without a crop of its own.
.nb_built_driver_data <- function() {
  data <- .nb_regime_split_data()
  # The shares and the classes describe one land use: only 2511 holds
  # irrigated land, so no other item carries irrigated N (an irrigated row
  # with N and no class of its own is refused).
  data$regime_shares <- dplyr::mutate(
    data$regime_shares,
    irrigated_area_share = dplyr::if_else(
      .data$item_cbs_code %in% 2511L,
      .data$irrigated_area_share,
      0
    ),
    irrigated_yield_share = dplyr::if_else(
      .data$item_cbs_code %in% 2511L,
      .data$irrigated_yield_share,
      0
    )
  )
  data$n_balance_drivers <- NULL
  data$n_balance_leaching_drivers <- NULL
  data$drainage_mm <- NULL
  classes <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~item_cbs_code, ~water_regime, ~year,
    ~moisture_regime, ~method_moisture_regime,
    0.25, 50.25, 10L, 2511L, "irrigated", 2010L, "wet",
    "ipcc2019_wet_dry;trailing_30;precip_irrig",
    0.25, 50.25, 10L, 2511L, "rainfed", 2010L, "dry",
    "ipcc2019_wet_dry;trailing_30;precip_irrig"
  ) |>
    dplyr::mutate(climate_fill_km = NA_real_)
  climate <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    year = 1981:2010,
    mean_annual_temp_c = 10,
    annual_precip_mm = 500,
    annual_pet_mm = 900,
    annual_frost_days = 60
  )
  data$n_loss_driver_inputs <- list(
    moisture_regime = classes,
    climate = climate
  )
  data
}

.nb_built_balance <- function() {
  memo_n_fixture("nb_built_balance", function() {
    suppressMessages(whep::build_nitrogen_balance(
      methods = .nb_ipcc_methods(),
      data = .nb_built_driver_data()
    ))
  })
}

testthat::test_that("a grid balance without drivers builds them and says so", {
  testthat::skip_if_not_installed("pointblank")
  out <- .nb_built_balance()
  out |>
    pointblank::expect_col_vals_in_set("method_drivers", "whep_built") |>
    pointblank::expect_col_vals_in_set("moisture_regime", c("wet", "dry")) |>
    pointblank::expect_col_vals_not_null("method_moisture_regime")
  crop <- out[out$item_cbs_code %in% 2511L, ]
  testthat::expect_identical(
    crop$moisture_regime[crop$water_regime == "irrigated"],
    "wet"
  )
  no_item <- out[is.na(out$item_cbs_code), ]
  testthat::expect_gt(nrow(no_item), 0L)
  testthat::expect_true(all(stringr::str_detect(
    no_item$method_moisture_regime,
    "cell_rainfed_class=no_crop_item"
  )))
  # The soil N2O of the irrigated (wet) crop part is priced on wet factors.
  testthat::expect_true(all(
    crop$method_leaching[crop$water_regime == "irrigated"] ==
      "ipcc_fracleach_wet"
  ))
})

testthat::test_that("built surplus drivers preserve the surplus basis", {
  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nb_ipcc_methods(leaching = "fracleach_surplus"),
    data = .nb_built_driver_data()
  ))
  ipcc <- .nb_built_balance()
  wet <- out$moisture_regime == "wet"
  testthat::expect_true(any(wet & out$surplus_t > 0))
  testthat::expect_true(all(out$method_drivers == "whep_built"))
  testthat::expect_identical(
    out$method_leaching[wet],
    rep("fracleach_surplus_wet", sum(wet))
  )
  # IPCC 2019 Table 11.1's wet fraction is 0.24. This alternative applies
  # it to the surplus, not the N-added basis of ipcc_fracleach.
  testthat::expect_equal(out$no3_n_t[wet], 0.24 * out$surplus_t[wet])
  testthat::expect_true(any(ipcc$no3_n_t[wet] > out$no3_n_t[wet]))
  testthat::expect_identical(out$surplus_t, ipcc$surplus_t)
  testthat::expect_identical(out$moisture_regime, ipcc$moisture_regime)
  testthat::expect_equal(
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    out$surplus_t
  )
})

testthat::test_that("built drivers give the balance the supplied drivers' result", {
  # The tables the build makes, supplied back, give the same balance.
  data <- .nb_built_driver_data()
  real <- whep::build_n_loss_drivers
  tables <- NULL
  built <- testthat::with_mocked_bindings(
    suppressMessages(whep::build_nitrogen_balance(
      methods = .nb_ipcc_methods(),
      data = data
    )),
    build_n_loss_drivers = function(...) {
      tables <<- real(...)
      tables
    },
    .package = "whep"
  )
  testthat::expect_named(
    tables,
    c("n_balance_drivers", "n_balance_leaching_drivers")
  )
  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nb_ipcc_methods(),
    data = c(data, tables)
  ))
  testthat::expect_true(all(out$method_drivers == "supplied"))
  testthat::expect_true(all(built$method_drivers == "whep_built"))
  testthat::expect_identical(
    dplyr::select(out, -"method_drivers"),
    dplyr::select(built, -"method_drivers")
  )
})

testthat::test_that("one supplied driver table is kept and the other built", {
  data <- .nb_built_driver_data()
  data$n_balance_drivers <- .nb_data_with_drivers()$n_balance_drivers
  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nb_ipcc_methods(),
    data = data
  ))
  testthat::expect_true(all(out$method_drivers == "supplied|whep_built"))
})

testthat::test_that("dry rainfed surplus is retained, and the partition holds", {
  out <- .nb_built_balance()
  testthat::expect_equal(
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    out$surplus_t,
    tolerance = 1e-9
  )
  dry_rainfed <- out$moisture_regime == "dry" & out$water_regime == "rainfed"
  testthat::expect_true(any(dry_rainfed & out$surplus_t > 0))
  testthat::expect_true(all(out$denitrification_n_t[dry_rainfed] == 0))
  testthat::expect_equal(
    out$retained_profile_n_t[dry_rainfed],
    out$surplus_t[dry_rainfed],
    tolerance = 1e-12
  )
  testthat::expect_true(all(
    out$method_leaching[dry_rainfed] == "ipcc_fracleach_dry_rainfed_retained"
  ))
  testthat::expect_true(all(out$retained_profile_n_t[!dry_rainfed] == 0))
})

testthat::test_that("a polity balance without drivers is refused before assembly", {
  .nb_stub_assembly()
  err <- testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = .nb_ipcc_methods(),
      resolution = "polity",
      data = list()
    ),
    class = "whep_n_loss_drivers_polity"
  )
  testthat::expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "n_balance_leaching_drivers",
    fixed = TRUE
  )
})

testthat::test_that("an unsplit grid balance cannot build its drivers", {
  .nb_stub_assembly()
  testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = .nb_ipcc_methods(regime = "none"),
      data = list()
    ),
    class = "whep_n_loss_drivers_regime"
  )
})

testthat::test_that("Meisinger drivers are built, MANNER's still refused", {
  .nb_stub_assembly()
  # Meisinger and IMAGE-GNM reach the assembly: their drivers are built.
  for (leaching in c("meisinger_drainage", "image_gnm")) {
    testthat::expect_error(
      whep::build_nitrogen_balance(
        methods = .nb_ipcc_methods(leaching = leaching),
        data = list()
      ),
      class = "nb_test_assembly_reached"
    )
  }
  err <- testthat::expect_error(
    whep::build_nitrogen_balance(data = list()),
    class = "whep_error_nh3_drivers_absent"
  )
  testthat::expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "build_n_loss_drivers",
    fixed = TRUE
  )
})

# Runs last: every fixture the tests above shared must still be exactly what
# a fresh build produces, so no test's edits leaked into another's input.
# The default fixture spread over three years, with Meisinger leaching
# drivers: 2010 and 2012 drain (600 and 300 mm), 2011 does not.
.nb_spread_years <- function(table) {
  if (!is.data.frame(table) || !rlang::has_name(table, "year")) {
    return(table)
  }
  purrr::map(2010:2012, \(y) dplyr::mutate(table, year = y)) |>
    dplyr::bind_rows()
}

.nb_three_year_data <- function() {
  spread <- .nb_spread_years
  base <- .nb_data_with_drivers()
  data <- purrr::map(.nb_full_data(), spread)
  data$n_balance_drivers <- spread(base$n_balance_drivers)
  drainage <- c(`2010` = 600, `2011` = 0, `2012` = 300)
  data$n_balance_leaching_drivers <- spread(base$n_balance_leaching_drivers) |>
    dplyr::mutate(
      tillage = "Tillage",
      root_depth_cm = 100,
      soil_porosity = 0.45,
      drainage_mm = unname(drainage[as.character(.data$year)])
    )
  data
}

testthat::test_that("Meisinger leaching carries retained nitrate across the balance years", {
  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    data = .nb_three_year_data()
  )) |>
    dplyr::arrange(.data$item_cbs_code, .data$year)
  testthat::expect_setequal(unique(out$year), 2010:2012)
  # Every year closes its partition with the nitrate carried in.
  testthat::expect_equal(
    out$surplus_t + out$retained_carried_in_n_t,
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    tolerance = 1e-9
  )
  key <- c("lon", "lat", "area_code", "item_cbs_code")
  carried <- out |>
    dplyr::mutate(
      previous_retained = dplyr::lag(.data$retained_profile_n_t),
      previous_year = dplyr::lag(.data$year),
      .by = dplyr::all_of(key)
    ) |>
    dplyr::filter(!is.na(.data$previous_year))
  testthat::expect_gt(nrow(carried), 0L)
  testthat::expect_equal(
    carried$retained_carried_in_n_t,
    carried$previous_retained,
    tolerance = 1e-12
  )
  # 2011 does not drain: nothing leaches and the carried pool stays stored.
  dry <- out[out$year == 2011L, ]
  testthat::expect_true(all(dry$no3_n_t == 0))
  testthat::expect_true(all(
    dry$retained_profile_n_t >= dry$retained_carried_in_n_t
  ))
  # Rows with no input part (the item-less sequestration rows) leach
  # nothing by construction and carry their own stamp.
  parted <- dry$method_leaching != "meisinger_drainage_no_input"
  testthat::expect_true(any(parted))
  testthat::expect_true(all(grepl(
    ";vadose_storage",
    dry$method_leaching[parted]
  )))
  testthat::expect_gt(sum(dry$retained_carried_in_n_t), 0)
  # Over the run the surplus is the leached and denitrified nitrogen plus the
  # final pools minus the initial ones.
  first <- dplyr::slice_min(out, .data$year, by = dplyr::all_of(key))
  last <- dplyr::slice_max(out, .data$year, by = dplyr::all_of(key))
  first_parted <- first$method_leaching != "meisinger_drainage_no_input"
  testthat::expect_true(all(grepl(
    "initial_pool_steady_state",
    first$method_leaching[first_parted]
  )))
  testthat::expect_equal(
    sum(out$surplus_t),
    sum(out$no3_n_t) +
      sum(out$denitrification_n_t) +
      sum(last$retained_profile_n_t) -
      sum(first$retained_carried_in_n_t),
    tolerance = 1e-9
  )
  # A key missing from a later year of the run keeps its pool, stamped.
  ends_early <- last$year < 2012L
  testthat::expect_equal(
    grepl("pool_held_absent_key", last$method_leaching),
    ends_early
  )
})

testthat::test_that("a methods name is read exactly, never by its prefix", {
  # `$` on a list partial-matches: methods$n2o read n2o_indirect's value
  # when n2o was not given, and methods$leaching read leaching_transport's.
  only_indirect <- whep:::.nb_methods(list(n2o_indirect = "ipcc2019_atl_med"))
  testthat::expect_identical(only_indirect$n2o, "ipcc2019")
  testthat::expect_identical(only_indirect$n2o_indirect, "ipcc2019_atl_med")
  only_transport <- whep:::.nb_methods(list(leaching_transport = "burns"))
  testthat::expect_identical(only_transport$leaching, "meisinger_drainage")
  testthat::expect_identical(only_transport$leaching_transport, "burns")
  only_none <- whep:::.nb_methods(list(leaching_none_class = "waterlogged"))
  testthat::expect_identical(only_none$leaching, "meisinger_drainage")
  testthat::expect_identical(only_none$leaching_none_class, "waterlogged")
})

testthat::test_that("the leaching transport and None class are validated methods", {
  m <- whep:::.nb_methods(list(
    leaching_transport = "burns",
    leaching_none_class = "waterlogged"
  ))
  testthat::expect_identical(m$leaching_transport, "burns")
  testthat::expect_identical(m$leaching_none_class, "waterlogged")
  defaults <- whep:::.nb_methods(list())
  testthat::expect_identical(defaults$leaching_transport, "swat_mixing")
  testthat::expect_identical(defaults$leaching_none_class, "retention")
  testthat::expect_identical(defaults$leaching_initial_pool, "steady_state")
  alternatives <- whep:::.nb_methods(list(
    leaching_transport = "swat_uniform",
    leaching_initial_pool = "zero"
  ))
  testthat::expect_identical(alternatives$leaching_transport, "swat_uniform")
  testthat::expect_identical(alternatives$leaching_initial_pool, "zero")
  testthat::expect_identical(
    whep:::.nb_methods(list(
      leaching_transport = "unlimited"
    ))$leaching_transport,
    "unlimited"
  )
  testthat::expect_error(
    whep:::.nb_methods(list(leaching_initial_pool = "spun_up")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.nb_methods(list(leaching_transport = "piston")),
    class = "rlang_error"
  )
  # The residence-time transport is gone; IMAGE-GNM is its own method.
  testthat::expect_error(
    whep:::.nb_methods(list(leaching_transport = "residence_time")),
    class = "rlang_error"
  )
  testthat::expect_identical(
    whep:::.nb_methods(list(leaching = "image_gnm"))$leaching,
    "image_gnm"
  )
})

testthat::test_that("rice_ef_regime is validated and wired through build_nitrogen_balance", {
  defaults <- whep:::.nb_methods(list())
  testthat::expect_identical(defaults$rice_ef_regime, "all_flooded")

  only_rice <- whep:::.nb_methods(list(rice_ef_regime = "irrigated_flooded"))
  testthat::expect_identical(only_rice$rice_ef_regime, "irrigated_flooded")
  testthat::expect_identical(only_rice$n2o, "ipcc2019")
  testthat::expect_identical(only_rice$regime, "yield_split")

  testthat::expect_error(
    whep:::.nb_methods(list(rice_ef_regime = "upland_only")),
    class = "rlang_error"
  )

  # Minimal split-regime balance carrying rice (2807) and wheat (2511).
  n_inputs <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~fert_type, ~n_input_t,
    0.25, 50.25, "ESP-1975-2025", 2807L, 2010L, "synthetic", 10,
    0.25, 50.25, "ESP-1975-2025", 2807L, 2010L, "manure_solid", 10,
    0.25, 50.25, "ESP-1975-2025", 2511L, 2010L, "synthetic", 10
  )
  npp <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~item_prod_code, ~item_cbs_code,
    ~area_ha, ~product_dm_t, ~residue_dm_t, ~root_dm_t, ~residue_soil_dm_t,
    0.25, 50.25, "ESP-1975-2025", 2010L, "27", 2807L, 10, 40, 20, 10, 10,
    0.25, 50.25, "ESP-1975-2025", 2010L, "15", 2511L, 10, 40, 20, 10, 10
  )
  res_dest <- tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    item_prod_code = character(),
    residue_dm_t = double(),
    region_krausmann = character(),
    region_un_sub = character()
  )
  shares <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year,
    ~irrigated_area_share, ~irrigated_yield_share,
    0.25, 50.25, "ESP-1975-2025", 2807L, 2010L, 0.4, 0.4,
    0.25, 50.25, "ESP-1975-2025", 2511L, 2010L, 0.4, 0.4
  )
  drivers <- tidyr::expand_grid(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1975-2025",
    item_cbs_code = c(2807L, 2511L),
    year = 2010L,
    water_regime = c("rainfed", "irrigated"),
    fert_type = c("Synthetic", "Solid")
  ) |>
    dplyr::mutate(moisture_regime = "wet")
  leaching_drivers <- tidyr::expand_grid(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1975-2025",
    item_cbs_code = c(2807L, 2511L),
    year = 2010L,
    water_regime = c("rainfed", "irrigated")
  ) |>
    dplyr::mutate(moisture_regime = "wet")
  data <- list(
    n_inputs = n_inputs,
    npp_n_input = npp,
    ag_land_support = tibble::tribble(
      ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~land_use, ~area_ha,
      0.25, 50.25, "ESP-1975-2025", 2807L, 2010L, "cropland", 10,
      0.25, 50.25, "ESP-1975-2025", 2511L, 2010L, "cropland", 10
    ),
    residue_destiny_input = res_dest,
    regime_shares = shares,
    n_balance_drivers = drivers,
    n_balance_leaching_drivers = leaching_drivers
  )
  base_methods <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "ipcc_fracleach",
    regime = "area_split"
  )
  all_flooded <- suppressMessages(whep::build_nitrogen_balance(
    methods = base_methods,
    data = data
  ))
  irrig_only <- suppressMessages(whep::build_nitrogen_balance(
    methods = c(base_methods, list(rice_ef_regime = "irrigated_flooded")),
    data = data
  ))

  rf_rice_base <- dplyr::filter(
    all_flooded,
    .data$item_cbs_code == 2807L,
    .data$water_regime == "rainfed"
  )
  rf_rice_opt <- dplyr::filter(
    irrig_only,
    .data$item_cbs_code == 2807L,
    .data$water_regime == "rainfed"
  )
  ir_rice_opt <- dplyr::filter(
    irrig_only,
    .data$item_cbs_code == 2807L,
    .data$water_regime == "irrigated"
  )
  # Rainfed share is 0.6 -> 6 t synthetic + 6 t solid.
  # all_flooded: (6 + 6) * 0.004 = 0.048.
  # irrigated_flooded: 6 * 0.016 + 6 * 0.006 = 0.132.
  testthat::expect_equal(
    rf_rice_base$n2o_direct_n_t,
    12 * 0.004,
    tolerance = 1e-12
  )
  testthat::expect_identical(rf_rice_base$method_soil_n2o, "ipcc2019_ef1fr")
  testthat::expect_equal(
    rf_rice_opt$n2o_direct_n_t,
    6 * 0.016 + 6 * 0.006,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    rf_rice_opt$method_soil_n2o,
    "ipcc2019_ef1_rainfed_rice"
  )
  # Irrigated rice (4 t synthetic + 4 t solid) keeps EF1FR = 0.004.
  testthat::expect_equal(
    ir_rice_opt$n2o_direct_n_t,
    8 * 0.004,
    tolerance = 1e-12
  )
  testthat::expect_identical(ir_rice_opt$method_soil_n2o, "ipcc2019_ef1fr")
  # Non-rice rows are unchanged.
  testthat::expect_identical(
    dplyr::filter(irrig_only, .data$item_cbs_code == 2511L),
    dplyr::filter(all_flooded, .data$item_cbs_code == 2511L)
  )

  # Unsplit balance without water_regime aborts loudly under irrigated_flooded.
  unsplit_data <- data
  unsplit_data$regime_shares <- NULL
  unsplit_data$n_balance_drivers <- dplyr::distinct(
    dplyr::select(drivers, -"water_regime")
  )
  unsplit_data$n_balance_leaching_drivers <- dplyr::distinct(
    dplyr::select(leaching_drivers, -"water_regime")
  )
  testthat::expect_error(
    suppressMessages(whep::build_nitrogen_balance(
      methods = list(
        nh3 = "ipcc",
        n2o = "ipcc2019",
        n2o_indirect = "ipcc2019",
        leaching = "ipcc_fracleach",
        regime = "none",
        rice_ef_regime = "irrigated_flooded"
      ),
      data = unsplit_data
    )),
    class = "whep_missing_water_regime"
  )
})

testthat::test_that("aguilera_excreta is validated and wired through build_nitrogen_balance", {
  defaults <- whep:::.nb_methods(list())
  testthat::expect_identical(defaults$aguilera_excreta, "species_blend")

  opt <- whep:::.nb_methods(list(aguilera_excreta = "excreta_other"))
  testthat::expect_identical(opt$aguilera_excreta, "excreta_other")
  testthat::expect_identical(opt$n2o, "ipcc2019")

  testthat::expect_error(
    whep:::.nb_methods(list(aguilera_excreta = "legacy")),
    class = "rlang_error"
  )

  # Two cells (wet/ATL and dry/MED) carrying grassland excreta (CPP share 0.8)
  # plus a synthetic cropland row: tests both ATL (+35.7 kt direction) and
  # MED (-5.0 kt direction) deltas from whep#1533.
  n_inputs <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type, ~n_input_t, ~excreta_cpp_share, ~method_excreta_species,
    0.25, 50.25, "ESP-1975-2025", 3000L,          2010L, "excreta",   10,        0.8,                "engine_livestock_category",
    0.75, 50.25, "ESP-1975-2025", 3000L,          2010L, "excreta",   10,        0.8,                "engine_livestock_category",
    0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "synthetic", 10,        NA,                 NA
  )
  npp <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~year, ~item_prod_code, ~item_cbs_code, ~area_ha, ~product_dm_t, ~residue_dm_t, ~root_dm_t, ~residue_soil_dm_t,
    0.25, 50.25, "ESP-1975-2025", 2010L, "15",            2511L,          10,       40,            20,            10,         10
  )
  res_dest <- tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    item_prod_code = character(),
    residue_dm_t = double(),
    region_krausmann = character(),
    region_un_sub = character()
  )
  drivers <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,  ~climate, ~irrig_type, ~moisture_regime,
    0.25, 50.25, "ESP-1975-2025", 3000L,          2010L, "Excreta",   "ATL",    "Tier_1",    "wet",
    0.75, 50.25, "ESP-1975-2025", 3000L,          2010L, "Excreta",   "MED",    "Rainfed",   "dry",
    0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "Synthetic", "ATL",    "Tier_1",    "wet"
  )
  leaching_drivers <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~moisture_regime, ~water_regime,
    0.25, 50.25, "ESP-1975-2025", 3000L,          2010L, "wet",            "rainfed",
    0.75, 50.25, "ESP-1975-2025", 3000L,          2010L, "dry",            "rainfed",
    0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "wet",            "rainfed"
  )
  data <- list(
    n_inputs = n_inputs,
    npp_n_input = npp,
    ag_land_support = tibble::tribble(
      ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~land_use,   ~area_ha,
      0.25, 50.25, "ESP-1975-2025", 3000L,          2010L, "grassland", 10,
      0.75, 50.25, "ESP-1975-2025", 3000L,          2010L, "grassland", 10,
      0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "cropland",  10
    ),
    residue_destiny_input = res_dest,
    n_balance_drivers = drivers,
    n_balance_leaching_drivers = leaching_drivers
  )
  base_methods <- list(
    nh3 = "ipcc",
    n2o = "aguilera",
    n2o_indirect = "ipcc2019_atl_med",
    leaching = "ipcc_fracleach",
    regime = "none"
  )
  blended <- suppressMessages(whep::build_nitrogen_balance(
    methods = base_methods,
    data = data
  ))
  blended_explicit <- suppressMessages(whep::build_nitrogen_balance(
    methods = c(base_methods, list(aguilera_excreta = "species_blend")),
    data = data
  ))
  legacy <- suppressMessages(whep::build_nitrogen_balance(
    methods = c(base_methods, list(aguilera_excreta = "excreta_other")),
    data = data
  ))
  testthat::expect_identical(blended, blended_explicit)

  atl_b <- dplyr::filter(
    blended,
    .data$lon == 0.25,
    .data$item_cbs_code == 3000L
  )
  atl_l <- dplyr::filter(
    legacy,
    .data$lon == 0.25,
    .data$item_cbs_code == 3000L
  )
  med_b <- dplyr::filter(
    blended,
    .data$lon == 0.75,
    .data$item_cbs_code == 3000L
  )
  med_l <- dplyr::filter(
    legacy,
    .data$lon == 0.75,
    .data$item_cbs_code == 3000L
  )

  # ATL Tier_1 (ef = 0.010): blend = 0.8 * 0.60 + 0.2 * 0.30 = 0.54 vs 0.30.
  testthat::expect_equal(
    atl_b$n2o_direct_n_t,
    10 * 0.010 * 0.54,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    atl_l$n2o_direct_n_t,
    10 * 0.010 * 0.30,
    tolerance = 1e-12
  )
  testthat::expect_identical(atl_b$method_soil_n2o, "aguilera_excreta_blend")
  testthat::expect_identical(atl_l$method_soil_n2o, "aguilera_excreta_other")

  # MED Rainfed (ef = 0.0027): blend = 0.8 * 0.20 + 0.2 * 0.30 = 0.22 vs 0.30.
  testthat::expect_equal(
    med_b$n2o_direct_n_t,
    10 * 0.0027 * 0.22,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    med_l$n2o_direct_n_t,
    10 * 0.0027 * 0.30,
    tolerance = 1e-12
  )
  testthat::expect_identical(med_b$method_soil_n2o, "aguilera_excreta_blend")
  testthat::expect_identical(med_l$method_soil_n2o, "aguilera_excreta_other")

  # Non-excreta cropland row is bit-for-bit identical across modes.
  testthat::expect_identical(
    dplyr::filter(blended, .data$item_cbs_code == 2511L),
    dplyr::filter(legacy, .data$item_cbs_code == 2511L)
  )
})

testthat::test_that("n_loss_driver_methods dry_climate = 'NA' forwards through build_nitrogen_balance", {
  data <- .nb_built_driver_data()
  data$n_loss_driver_methods <- list(dry_climate = "NA")

  # Default IPCC 2019 wet/dry ignores climate and matches dry_climate = "MED".
  ipcc_unmapped <- suppressMessages(whep::build_nitrogen_balance(
    methods = .nb_ipcc_methods(),
    data = data
  ))
  testthat::expect_identical(ipcc_unmapped, .nb_built_balance())

  # Aguilera aborts cleanly on the unmapped dry rows rather than assigning MED.
  testthat::expect_error(
    suppressMessages(whep::build_nitrogen_balance(
      methods = .nb_ipcc_methods(
        n2o = "aguilera",
        n2o_indirect = "ipcc2019_atl_med"
      ),
      data = data
    ))
  )
})

testthat::test_that("image_gnm leaching runs through the balance and closes", {
  data <- .nb_three_year_data()
  # Total runoff of 750, 0 and 375 mm: eq. 5 leaves (1 - 1 x 0.2) of it,
  # 600, 0 and 300 mm, as the root zone's excess water on cropland.
  runoff <- c(`2010` = 750, `2011` = 0, `2012` = 375)
  data$n_balance_leaching_drivers <- data$n_balance_leaching_drivers |>
    dplyr::mutate(
      runoff_mm = unname(runoff[as.character(.data$year)]),
      surface_runoff_fraction = 0.2,
      slope_m_per_km = 15,
      land_use = "Cropland",
      temp_c_annual_mean = 15,
      soil_field_capacity = 0.29,
      soil_wilting_point = 0.14,
      soil_texture_class = "medium",
      soil_drainage_class = "moderately_well_drained",
      soil_organic_carbon_pct = 2
    )
  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "image_gnm",
      regime = "none"
    ),
    data = data
  ))
  testthat::expect_gt(sum(out$surplus_t), 0)
  # eq. 9 on every row: cropland runs off 0.3 x 1 x 0.2 of its input net of
  # ammonia, read from the balance's own n_input_std_t and nh3_n_t.
  testthat::expect_gt(sum(out$surface_runoff_n_t), 0)
  testthat::expect_equal(
    out$surface_runoff_n_t,
    0.3 * 0.2 * pmax(0, out$n_input_std_t - out$nh3_n_t),
    tolerance = 1e-9
  )
  # eq. 10 and 11 on every row: no pool, the budget left after runoff
  # leaches or denitrifies; a runoff above the surplus leaves no budget.
  testthat::expect_equal(
    pmax(out$surplus_t, out$surface_runoff_n_t),
    out$surface_runoff_n_t + out$no3_n_t + out$denitrification_n_t,
    tolerance = 1e-9
  )
  testthat::expect_true(all(out$retained_profile_n_t == 0))
  testthat::expect_true(all(out$retained_carried_in_n_t == 0))
  # 600 and 300 mm of excess water pass a 150 mm tawc in under a year; 0 mm
  # takes the authors' 100-year residence, capped at 1 yr on cropland.
  f_k <- 7.94e12 * exp(-74830 / (8.3144 * 288.15))
  t_r <- c(`2010` = 0.25, `2011` = 1, `2012` = 0.5)
  f_leach <- 1 - (f_k * t_r[as.character(out$year)] + 0.3)
  testthat::expect_equal(
    out$no3_n_t,
    unname(pmax(0, out$surplus_t - out$surface_runoff_n_t) * f_leach),
    tolerance = 1e-9
  )
  # Erosion N is reported on every row with an area, and taken from no
  # budget.
  testthat::expect_true(rlang::has_name(out, "erosion_n_t"))
  testthat::expect_true(all(out$erosion_n_t >= 0))
  testthat::expect_true(all(startsWith(out$method_leaching, "image_gnm;")))
})

testthat::test_that("image_gnm holds a dry grassland year's surplus in the balance's retained N", {
  # 2011's total runoff of 2 mm/yr is below the authors' 3 mm/yr
  # (n_nowater.py): the grassland surplus is held as inactive N in
  # retained_profile_n_t, nothing leaches or denitrifies, and the balance's
  # partition no3 + denitrification + retained = surplus still closes. The
  # wet years leach and denitrify their budget and retain nothing.
  data <- .nb_three_year_data()
  runoff <- c(`2010` = 750, `2011` = 2, `2012` = 375)
  data$n_balance_leaching_drivers <- data$n_balance_leaching_drivers |>
    dplyr::mutate(
      runoff_mm = unname(runoff[as.character(.data$year)]),
      surface_runoff_fraction = 0.2,
      slope_m_per_km = 15,
      land_use = "Grassland",
      temp_c_annual_mean = 15,
      soil_field_capacity = 0.29,
      soil_wilting_point = 0.14,
      soil_texture_class = "medium",
      soil_drainage_class = "moderately_well_drained",
      soil_organic_carbon_pct = 2
    )
  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      leaching = "image_gnm",
      regime = "none"
    ),
    data = data
  ))
  dry <- out$year == 2011
  testthat::expect_true(any(dry) && any(out$surplus_t[dry] > 0))
  testthat::expect_equal(out$retained_profile_n_t[dry], out$surplus_t[dry])
  testthat::expect_true(all(out$no3_n_t[dry] == 0))
  testthat::expect_true(all(out$denitrification_n_t[dry] == 0))
  testthat::expect_true(all(out$retained_profile_n_t[!dry] == 0))
  testthat::expect_true(all(grepl(
    "nowater_inactive_n",
    out$method_leaching[dry],
    fixed = TRUE
  )))
  # Grassland in a dry year runs off a share of its uptake, the input net of
  # ammonia less the surplus (n_surface_runoff.py line 96 on a zeroed
  # balance): 0.3 x 0.25 x 0.2 of it.
  testthat::expect_equal(
    out$surface_runoff_n_t[dry],
    0.3 *
      0.25 *
      0.2 *
      pmax(0, out$n_input_std_t[dry] - out$nh3_n_t[dry] - out$surplus_t[dry]),
    tolerance = 1e-9
  )
  testthat::expect_equal(
    (out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t)[dry],
    out$surplus_t[dry],
    tolerance = 1e-9
  )
  testthat::expect_equal(
    (out$surface_runoff_n_t + out$no3_n_t + out$denitrification_n_t)[!dry],
    pmax(out$surplus_t, out$surface_runoff_n_t)[!dry],
    tolerance = 1e-9
  )
})

# ---- Meisinger per input part (the ported source's surplus split) -----------

# One key whose input is 60 t synthetic and 40 t excreta N and whose surplus
# is 50 t, with Meisinger drivers on the key.
.nb_part_key <- function() {
  tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    area_code = 10L,
    item_cbs_code = 2511L,
    year = 2010L,
    n_surplus_t = 50,
    n_input_full_t = 100,
    bnf = 0,
    excreta = 40,
    manure_liquid = 0,
    manure_solid = 0,
    synthetic = 60,
    human = 0,
    deposition = 0,
    som_mineralization = 0,
    climate = "ATL",
    irrig_cat = "Rainfed",
    land_use = "Cropland",
    cn_input = 20,
    tillage = "Tillage",
    som_share = 0.03,
    drainage_mm = 300,
    root_depth_cm = 120,
    soil_porosity = 0.45
  )
}

testthat::test_that("Meisinger leaches each input part of a key's surplus", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  m <- whep:::.nb_methods(list(leaching = "meisinger_drainage"))
  x <- .nb_part_key()
  out <- whep:::.nb_meisinger_parts(x, m, key)
  # The source's split: each part's surplus is the key's in proportion to
  # its input N, 30 t synthetic and 20 t excreta, each priced on its own row.
  part <- \(fert_type, surplus) {
    x |>
      dplyr::mutate(fert_type = fert_type, n_surplus_t = surplus) |>
      whep::calculate_n_leaching(drainage_mm = "drainage_mm")
  }
  synthetic <- part("Synthetic", 30)
  excreta <- part("Excreta", 20)
  testthat::expect_equal(out$no3_n_t, synthetic$no3_n_t + excreta$no3_n_t)
  testthat::expect_equal(
    out$denitrification_n_t,
    synthetic$denitrification_n_t + excreta$denitrification_n_t
  )
  # Manure denitrifies twice the synthetic share in Meisinger's table, so the
  # split leaches less than the key priced as synthetic alone.
  all_synthetic <- part("Synthetic", 50)
  testthat::expect_lt(out$no3_n_t, all_synthetic$no3_n_t)
  testthat::expect_equal(
    out$n_surplus_t + out$retained_carried_in_n_t,
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    tolerance = 1e-12
  )
  testthat::expect_identical(nrow(out), 1L)
})

testthat::test_that("a key without input leaches nothing, stamped", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  m <- whep:::.nb_methods(list(leaching = "meisinger_drainage"))
  x <- dplyr::bind_rows(
    .nb_part_key(),
    dplyr::mutate(
      .nb_part_key(),
      item_cbs_code = NA_integer_,
      n_surplus_t = 0,
      n_input_full_t = 0,
      excreta = 0,
      synthetic = 0
    )
  )
  out <- whep:::.nb_meisinger_parts(x, m, key)
  testthat::expect_identical(nrow(out), 2L)
  empty <- out[is.na(out$item_cbs_code), ]
  testthat::expect_equal(empty$no3_n_t, 0)
  testthat::expect_identical(
    empty$method_leaching,
    "meisinger_drainage_no_input"
  )
})

testthat::test_that("a fert_type in the supplied leaching drivers is refused", {
  key <- c("lon", "lat", "area_code", "item_cbs_code", "year")
  m <- whep:::.nb_methods(list(leaching = "meisinger_drainage"))
  x <- dplyr::mutate(.nb_part_key(), fert_type = "Synthetic")
  testthat::expect_error(
    whep:::.nb_meisinger_parts(x, m, key),
    class = "whep_leaching_fert_type_supplied"
  )
})

testthat::test_that("the input C:N divides the item's C by its whole non-SOM N", {
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year", "water_regime")
  x <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~water_regime,
    ~n_input_full_nosom_t, ~c_input_t, ~method_c_input,
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, "rainfed",
    6,                     100,        "soil_carbon_inputs_per_crop",
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, "irrigated",
    4,                     100,        "soil_carbon_inputs_per_crop",
    0.25, 50.25, "AUS-1901-2025", 2514L,          2010L, "rainfed",
    0,                     50,         "soil_carbon_inputs_per_crop"
  )
  out <- whep:::.nb_derive_cn_input(x, key)
  testthat::expect_equal(out$cn_input, c(10, 10, NA))
  # Both regime rows carry the item's C:N, not their own part's, and say so.
  testthat::expect_identical(
    out$method_c_input[1:2],
    rep("soil_carbon_inputs_per_crop;item_level_cn", 2)
  )
  testthat::expect_identical(
    out$method_c_input[3],
    "soil_carbon_inputs_per_crop;no_non_som_n"
  )
  # A supplied cn_input is kept.
  kept <- whep:::.nb_derive_cn_input(dplyr::mutate(x, cn_input = 30), key)
  testthat::expect_true(all(kept$cn_input == 30))
})

# Keys of item 2511 in three polities: polity 10 has one key with C (C:N 10)
# and one without; polity 20 has none with C; polity 30 one with C (C:N 30).
.nb_cn_fallback_rows <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~water_regime,
    ~area_ha, ~n_input_full_nosom_t, ~c_input_t, ~c_input_mgc_ha,
    ~method_c_input,
    0.25, 50.25, "AUS-1901-2025", 2511L,          2010L, "rainfed",
    20,       10,                    100,        NA,
    "soil_carbon_inputs_per_crop",
    0.75, 50.25, "AUS-1901-2025", 2511L,          2010L, "rainfed",
    10,       5,                     NA,         NA,
    "no_carbon_input",
    1.25, 50.25, "BWA-1966-2025", 2511L,          2010L, "rainfed",
    10,       4,                     NA,         NA,
    "no_carbon_input",
    1.75, 50.25, "LBR-1847-2025", 2511L,          2010L, "rainfed",
    10,       2,                     60,         NA,
    "soil_carbon_inputs_per_crop",
    2.25, 50.25, "LBR-1847-2025", 3000L,          2010L, "rainfed",
    50,       6,                     NA,         3,
    "carbon_balance_grassland;nearest_cell_same_land_use=55.6km"
  )
}

testthat::test_that("a key without C takes its item's polity, else global, C:N", {
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year", "water_regime")
  out <- whep:::.nb_derive_cn_input(.nb_cn_fallback_rows(), key)
  # Polity 10: its covered key's 100 t C over 10 t N.
  testthat::expect_equal(out$cn_input[2], 10)
  testthat::expect_identical(
    out$method_c_input[2],
    "no_carbon_input;polity_item_cn"
  )
  # Polity 20 holds no C of the item: the item's global (100 + 60) / (10 + 2).
  testthat::expect_equal(out$cn_input[3], 160 / 12)
  testthat::expect_identical(
    out$method_c_input[3],
    "no_carbon_input;global_item_cn"
  )
  # The covered keys keep their own C:N.
  testthat::expect_equal(out$cn_input[c(1, 4)], c(10, 30))
  testthat::expect_false(rlang::has_name(out, "c_input_mgc_ha"))
})

testthat::test_that("a nearest-cell grassland C density is put on the key's area", {
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year", "water_regime")
  out <- whep:::.nb_derive_cn_input(.nb_cn_fallback_rows(), key)
  # 3 Mg C/ha on 50 ha over 6 t non-SOM N.
  testthat::expect_equal(out$c_input_t[5], 150)
  testthat::expect_equal(out$cn_input[5], 150 / 6)
  testthat::expect_identical(
    out$method_c_input[5],
    "carbon_balance_grassland;nearest_cell_same_land_use=55.6km;item_level_cn"
  )
})

testthat::test_that("an item with N and no C anywhere is refused", {
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year", "water_regime")
  x <- .nb_cn_fallback_rows() |>
    dplyr::filter(.data$item_cbs_code == 2511L) |>
    dplyr::mutate(
      c_input_t = NA_real_,
      method_c_input = "no_carbon_input"
    )
  testthat::expect_error(
    whep:::.nb_derive_cn_input(x, key),
    class = "whep_n_balance_c_input"
  )
})

# The built-driver fixture with the layers the Meisinger and IMAGE-GNM
# drivers read, for the fixture's one cell (0.25, 50.25), polity 10.
.nb_leaching_layers <- function() {
  cell <- \(...) tibble::tibble(lon = 0.25, lat = 50.25, ...)
  list(
    lpjml_drainage = cell(year = 2010L, value = 250),
    lpjml_runoff = cell(year = 2010L, value = 400),
    soil_hydraulic = cell(t_field = 0.29, t_wilt = 0.14, porosity = 0.43),
    soil_mass = cell(
      soil_mass_mg_ha = 3900,
      soc_obs_mgc_ha = 45,
      method_soil_mass = "measured"
    ),
    carbon_balance = tibble::tribble(
      ~lon, ~lat,  ~area_code, ~land_use,   ~year, ~stock_mgc_ha,
      ~c_input_mgc_ha, ~area_ha,
      0.25, 50.25, 10L,        "cropland",  2010L, 41,
      2.2,             1000,
      0.25, 50.25, 10L,        "grassland", 2010L, 61,
      2.8,             2000
    ),
    # Wheat (15), and the barley (44) and beans (176) the fixture's manure
    # reaches.
    carbon_inputs = cell(
      area_code = 10L,
      item_prod_code = c(15L, 44L, 176L),
      year = 2010L,
      total_c_input_mgc_ha_yr = c(2.4, 2.0, 1.1),
      crop_area_ha = c(700, 50, 20)
    ),
    regime_areas = cell(
      area_code = 10L,
      item_prod_code = 15L,
      year = 2010L,
      rainfed_ha = 500,
      irrigated_ha = 200
    ),
    soil_texture_fao = cell(
      soil_texture_fao = "medium",
      method_soil_texture_fao = "hwsd_v1.2_fao3_clay_sand"
    ),
    soil_drainage = cell(
      soil_drainage_class = "well_drained",
      method_soil_drainage = "hwsd_v1.2_drainage_code"
    ),
    image_gnm_runoff = cell(surface_runoff_fraction = 0.2, slope_m_per_km = 15)
  )
}

.nb_built_leaching_balance <- function(leaching) {
  data <- .nb_built_driver_data()
  data$n_loss_driver_inputs <- c(
    data$n_loss_driver_inputs,
    .nb_leaching_layers()
  )
  suppressMessages(whep::build_nitrogen_balance(
    methods = .nb_ipcc_methods(leaching = leaching),
    data = data
  ))
}

testthat::test_that("a grid balance builds its Meisinger drivers and closes", {
  testthat::skip_if_not_installed("pointblank")
  out <- .nb_built_leaching_balance("meisinger_drainage")
  testthat::expect_gt(sum(out$surplus_t), 0)
  testthat::expect_gt(sum(out$no3_n_t), 0)
  out |>
    pointblank::expect_col_vals_in_set("method_drivers", "whep_built") |>
    pointblank::expect_col_vals_not_null(c(
      "method_som",
      "method_c_input",
      "method_drainage",
      "method_root_depth",
      "method_tillage",
      "method_soil_hydraulic"
    ))
  testthat::expect_equal(
    out$surplus_t + out$retained_carried_in_n_t,
    out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
    tolerance = 1e-9
  )
  testthat::expect_true(all(startsWith(
    out$method_leaching,
    "meisinger_drainage"
  )))
})

testthat::test_that("a grid balance builds its IMAGE-GNM drivers and closes", {
  out <- .nb_built_leaching_balance("image_gnm")
  testthat::expect_gt(sum(out$surplus_t), 0)
  testthat::expect_true(all(out$method_drivers == "whep_built"))
  testthat::expect_equal(
    pmax(out$surplus_t, out$surface_runoff_n_t),
    out$surface_runoff_n_t +
      out$no3_n_t +
      out$denitrification_n_t +
      out$retained_profile_n_t,
    tolerance = 1e-9
  )
  testthat::expect_true(all(startsWith(out$method_leaching, "image_gnm;")))
  testthat::expect_true(all(!is.na(out$method_runoff)))
})


testthat::test_that("the shared balance fixtures were never mutated", {
  expect_n_fixtures_untouched("nb_")
})

test_that("the balance's residue recovery default is the package's", {
  default <- eval(formals(whep::calculate_residue_destinies)$recovery)[[1]]
  args <- whep:::.nb_residue_destiny_args(list())
  expect_identical(args$recovery, default)
})

testthat::test_that("build_n_inputs, build_human_n, and build_nitrogen_balance run natively on polity_code", {
  # Build a pure polity_code-keyed nitrogen fixture (zero area_code column)
  # alongside an identical area_code-keyed twin and verify exact mass balance
  # and numerical parity.
  code_map <- c("203" = "ESP-1978-2025")
  to_polity <- function(df) {
    if (!is.data.frame(df) || !"area_code" %in% names(df)) {
      return(df)
    }
    df |>
      dplyr::mutate(
        polity_code = unname(code_map[as.character(.data$area_code)])
      ) |>
      dplyr::select(-"area_code")
  }

  cell_polity_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    polity_frac = 1,
    cell_area_ha = 250000
  )
  cropland_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    year = 2010L,
    cropland_ha = 50000
  )
  pop_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    year = 2010L,
    population = 100000
  )
  human_area <- whep::build_human_n(
    data = list(
      cell_polity = cell_polity_area,
      cropland_ha = cropland_area,
      total_population = pop_area
    )
  )
  human_pol <- whep::build_human_n(
    data = list(
      cell_polity = to_polity(cell_polity_area),
      cropland_ha = to_polity(cropland_area),
      total_population = to_polity(pop_area)
    )
  )
  testthat::expect_true("polity_code" %in% names(human_pol))
  testthat::expect_false("area_code" %in% names(human_pol))
  testthat::expect_equal(human_pol$human_n_t, human_area$human_n_t)

  # Full N inputs + balance on pure polity_code inputs (BNF + SOM + human +
  # synthetic + agricultural land support + drivers).
  bnf_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    item_prod_code = 176L,
    year = 2010L,
    crop_npp_n_t = 30,
    product_n_t = 12,
    weed_npp_n_t = 0,
    land_use = "cropland",
    legumes_seeded = FALSE,
    seeded_cover_crop_share = 0,
    area_ha = 500
  )
  ag_support_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    item_cbs_code = 2549L,
    year = 2010L,
    land_use = "cropland",
    area_ha = 500
  )
  cb_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    land_use = "cropland",
    year = 2010L,
    area_ha = 500,
    son_change_kgn_ha = 20
  )
  fert_pol <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1978-2025",
    synthetic_n_t = 50
  )
  prod_pol <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1978-2025",
    item_cbs_code = 2549L,
    area_share = 1
  )
  fert_area <- tibble::tibble(
    Year = 2010L,
    `Area Code` = 203L,
    Element = "Agricultural Use",
    Item = "Nutrient nitrogen N (total)",
    Value = 50
  )
  prod_area <- tibble::tibble(
    year = 2010L,
    area_code = 203L,
    item_prod_code = 176L,
    item_cbs_code = 2549L,
    unit = "ha",
    value = 500
  )

  # Build inputs at polity resolution (no cell_polity needed for synthetic)
  inputs_pol <- suppressMessages(whep::build_n_inputs(
    resolution = "polity",
    synthetic_method = "area_share",
    data = list(
      bnf_input = to_polity(bnf_area),
      carbon_balance = to_polity(cb_area),
      ag_land_support = to_polity(ag_support_area),
      fertilizer = fert_pol,
      primary_prod = prod_pol
    )
  ))
  inputs_area <- suppressMessages(whep::build_n_inputs(
    resolution = "polity",
    synthetic_method = "area_share",
    data = list(
      bnf_input = bnf_area,
      carbon_balance = cb_area,
      ag_land_support = ag_support_area,
      fertilizer = fert_area,
      primary_prod = prod_area
    )
  ))
  testthat::expect_true("polity_code" %in% names(inputs_pol))
  testthat::expect_false("area_code" %in% names(inputs_pol))
  testthat::expect_equal(
    sum(inputs_pol$n_input_t),
    sum(inputs_area$n_input_t),
    tolerance = 1e-12
  )

  # Full build_nitrogen_balance() on pure polity_code inputs (grid & polity)
  n_inputs_grid_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~item_cbs_code, ~year, ~fert_type,         ~n_input_t,
    -3.75, 40.25, 203L,       2511L,          2010L, "synthetic",        80,
    -3.75, 40.25, 203L,       2511L,          2010L, "manure_solid",     20,
    -3.75, 40.25, 203L,       2511L,          2010L, "deposition",       10
  )
  drivers_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~item_cbs_code, ~year, ~fert_type,  ~climate_zone, ~moisture_regime,
    -3.75, 40.25, 203L,       2511L,          2010L, "Synthetic", "MED",         "wet",
    -3.75, 40.25, 203L,       2511L,          2010L, "Solid",     "MED",         "wet",
    -3.75, 40.25, 203L,       2511L,          2010L, "Deposition","MED",         "wet"
  )
  leach_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    item_cbs_code = 2511L,
    year = 2010L,
    moisture_regime = "wet"
  )
  npp_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    item_prod_code = 15L,
    item_cbs_code = 2511L,
    year = 2010L,
    area_ha = 100,
    product_dm_t = 200,
    residue_dm_t = 150,
    root_dm_t = 50,
    weed_ag_dm_t = 0,
    weed_bg_dm_t = 0,
    region_krausmann = "Western Europe",
    region_un_sub = "Southern Europe"
  )
  methods <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    leaching = "ipcc_fracleach",
    regime = "none"
  )
  bal_area <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = list(
      n_inputs = n_inputs_grid_area,
      npp_n_input = npp_area,
      n_balance_drivers = drivers_area,
      n_balance_leaching_drivers = leach_area
    )
  ))
  bal_pol <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    polity_validity = "flag",
    data = list(
      n_inputs = to_polity(n_inputs_grid_area),
      npp_n_input = to_polity(npp_area),
      n_balance_drivers = to_polity(drivers_area),
      n_balance_leaching_drivers = to_polity(leach_area)
    )
  ))

  testthat::expect_true("polity_code" %in% names(bal_pol))
  testthat::expect_false("area_code" %in% names(bal_pol))
  testthat::expect_true("reporting_polity_out_of_span" %in% names(bal_pol))
  testthat::expect_false(any(bal_pol$reporting_polity_out_of_span))

  # Mass conservation invariants on polity-native nitrogen balance
  testthat::expect_equal(
    bal_pol$n_input_full_t,
    bal_pol$n_output_full_t + bal_pol$n_balance_t,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    bal_pol$no3_n_t +
      bal_pol$denitrification_n_t +
      bal_pol$retained_profile_n_t,
    bal_pol$surplus_t,
    tolerance = 1e-10
  )

  # Exact numerical parity with area_code-keyed balance
  num_cols <- c(
    "n_input_full_t",
    "n_input_std_t",
    "prod_n_t",
    "n_output_full_t",
    "n_balance_t",
    "nh3_n_t",
    "n2o_direct_n_t",
    "n2o_indirect_nh3_n_t",
    "surplus_t",
    "no3_n_t",
    "denitrification_n_t"
  )
  testthat::expect_equal(
    bal_pol[num_cols],
    bal_area[num_cols],
    tolerance = 1e-12
  )
})

testthat::test_that("build_nitrogen_balance runs polity_code-only with residues, grazing, and SOM", {
  # Verify Policy 11 internal paths in R/n_balance.R:
  # - .nb_with_residue_regions() via add_polity_region() (no region cols given)
  # - .nb_add_grazed_weeds() / .nb_grazed_coords() on native polity_code
  # - .nb_add_som_sequestration() on native polity_code
  # Zero area_code column anywhere in inputs or outputs, exact parity vs legacy.
  n_inputs_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~item_cbs_code, ~year, ~fert_type,  ~n_input_t, ~excreta_cpp_share,
    -3.75, 40.25, 203L,       2511L,          2010L, "synthetic", 80,         NA_real_,
    -3.75, 40.25, 203L,       3000L,          2010L, "excreta",   25,         0.7
  )
  drivers_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~item_cbs_code, ~year, ~fert_type,  ~moisture_regime,
    -3.75, 40.25, 203L,       2511L,          2010L, "Synthetic", "wet",
    -3.75, 40.25, 203L,       3000L,          2010L, "Excreta",   "wet"
  )
  leach_area <- tibble::tribble(
    ~lon,  ~lat,  ~area_code, ~item_cbs_code, ~year, ~moisture_regime,
    -3.75, 40.25, 203L,       2511L,          2010L, "wet",
    -3.75, 40.25, 203L,       3000L,          2010L, "wet",
    -3.75, 40.25, 203L,       NA_integer_,    2010L, "wet"
  )
  res_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    item_prod_code = 15L,
    item_cbs_code = 2511L,
    year = 2010L,
    residue_dm_t = 120
  )
  intake_area <- tibble::tibble(
    year = 2010L,
    territory = "203",
    sub_territory = "-3.75_40.25",
    livestock_category = "Cattle_milk",
    item_cbs_code = NA_integer_,
    feed_quality = "grass",
    intake_dm_t = 400
  )
  cb_area <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    area_code = 203L,
    land_use = "cropland",
    year = 2010L,
    area_ha = 100,
    son_change_kgn_ha = -15
  )
  to_pol <- function(df) {
    df |>
      dplyr::mutate(polity_code = "ESP-1800-2025") |>
      dplyr::select(-"area_code")
  }
  intake_pol <- intake_area |>
    dplyr::mutate(polity_code = "ESP-1800-2025") |>
    dplyr::select(-"territory")

  methods <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    leaching = "ipcc_fracleach",
    regime = "none"
  )
  bal_area <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = list(
      n_inputs = n_inputs_area,
      residue_destiny_input = res_area,
      livestock_intake = intake_area,
      carbon_balance = cb_area,
      n_balance_drivers = drivers_area,
      n_balance_leaching_drivers = leach_area
    )
  ))
  bal_pol <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    resolution = "grid",
    data = list(
      n_inputs = to_pol(n_inputs_area),
      residue_destiny_input = to_pol(res_area),
      livestock_intake = intake_pol,
      carbon_balance = to_pol(cb_area),
      n_balance_drivers = to_pol(drivers_area),
      n_balance_leaching_drivers = to_pol(leach_area)
    )
  ))

  testthat::expect_true("polity_code" %in% names(bal_pol))
  testthat::expect_false("area_code" %in% names(bal_pol))
  testthat::expect_gt(sum(bal_pol$used_residue_n_t), 0)
  testthat::expect_gt(sum(bal_pol$grazed_weeds_n_t), 0)
  som_pol <- whep:::.nb_add_som_sequestration(
    tibble::tibble(
      lon = -3.75,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_cbs_code = NA_integer_,
      year = 2010L
    ),
    list(carbon_balance = to_pol(cb_area)),
    whep:::.nb_key("grid")
  )
  testthat::expect_equal(som_pol$som_sequestration_n_t, 1.5, tolerance = 1e-12)
  testthat::expect_equal(
    bal_pol$n_input_full_t,
    bal_pol$n_output_full_t + bal_pol$n_balance_t,
    tolerance = 1e-10
  )

  cmp_cols <- c(
    "n_input_full_t",
    "used_residue_n_t",
    "bedding_residue_n_t",
    "burnt_residue_n_t",
    "grazed_weeds_n_t",
    "som_sequestration_n_t",
    "n_output_full_t",
    "n_balance_t",
    "surplus_t",
    "total_gwp_co2e_kg"
  )
  testthat::expect_equal(
    dplyr::arrange(bal_pol, .data$item_cbs_code)[cmp_cols],
    dplyr::arrange(bal_area, .data$item_cbs_code)[cmp_cols],
    tolerance = 1e-10
  )
  testthat::expect_equal(
    whep:::.nb_key("grid"),
    c("lon", "lat", "polity_code", "item_cbs_code", "year")
  )
  testthat::expect_error(
    whep:::.nb_enter_polity(tibble::tibble(year = 2010L, value = 1)),
    class = "whep_missing_polity_key"
  )
})

testthat::test_that(".nb_inputs and .nb_input_methods preserve exact sums and method stamps", {
  # Covers constant method columns, mixed method stamps within a group,
  # all-NA / empty-string groups, single-row groups, duplicate fert_types,
  # missing fert_types, NA keys, and grid + polity resolutions.
  inputs <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~fert_type, ~n_input_t,
    ~method_recycling_n, ~method_synthetic, ~method_deposition,
    ~method_deposition_scope, ~method_human_population, ~method_manure,
    ~method_unattributed,
    0.25, 50.25, "ESP-1846-2025", 2511L, 2010L, "synthetic", 1.5,
    NA_character_, "zeta", NA_character_, NA_character_, NA_character_,
    NA_character_, NA_character_,
    0.25, 50.25, "ESP-1846-2025", 2511L, 2010L, "synthetic", 2.5,
    NA_character_, "alpha", NA_character_, NA_character_, NA_character_,
    NA_character_, NA_character_,
    0.25, 50.25, "ESP-1846-2025", 2511L, 2010L, "deposition", 0.5,
    NA_character_, "", "hani_raw", "land", NA_character_,
    NA_character_, "b_rule",
    0.25, 50.25, "ESP-1846-2025", 2511L, 2010L, "som_mineralization", 2.0,
    NA_character_, NA_character_, NA_character_, NA_character_, NA_character_,
    NA_character_, "a_rule",
    0.75, 50.25, "ESP-1846-2025", 2511L, 2010L, "recycling", 3.0,
    "residue_soil_returned", NA_character_, NA_character_, NA_character_,
    NA_character_, NA_character_, NA_character_,
    1.25, 50.25, "FRA-1945-2025", NA_integer_, 2010L, "deposition", 0.4,
    NA_character_, NA_character_, "hani_corrected", "land", NA_character_,
    NA_character_, "c_rule",
    1.25, 50.25, "FRA-1945-2025", NA_integer_, 2010L, "human", 0.6,
    NA_character_, NA_character_, NA_character_, NA_character_, NA_character_,
    NA_character_, "a_rule",
    2.25, 50.25, "DEU-1990-2025", 3000L, 2010L, "excreta", 5.0,
    NA_character_, NA_character_, NA_character_, NA_character_, NA_character_,
    "gleam_manure", NA_character_
  )
  snapshot <- inputs

  for (res in c("grid", "polity")) {
    key <- whep:::.nb_key(res)
    got <- whep:::.nb_inputs(inputs, key)
    got_m <- whep:::.nb_input_methods(inputs, key)

    testthat::expect_s3_class(got, "tbl_df")
    testthat::expect_s3_class(got_m, "tbl_df")
    testthat::expect_false(inherits(got, "data.table"))
    testthat::expect_false(inherits(got_m, "data.table"))

    method_cols <- intersect(whep:::.nb_input_method_cols(), names(inputs))
    ref_m <- dplyr::summarise(
      inputs,
      dplyr::across(dplyr::all_of(method_cols), whep:::.nb_method_stamp),
      .by = dplyr::all_of(key)
    )
    ref_wide <- inputs |>
      dplyr::summarise(
        n_input_t = sum(.data$n_input_t, na.rm = TRUE),
        .by = dplyr::all_of(c(key, "fert_type"))
      ) |>
      tidyr::pivot_wider(
        names_from = "fert_type",
        values_from = "n_input_t",
        values_fill = 0
      ) |>
      whep:::.nb_ensure_fert_cols() |>
      whep:::.nb_input_totals() |>
      dplyr::left_join(ref_m, by = key)

    testthat::expect_identical(got_m, ref_m)
    testthat::expect_equal(got, ref_wide, tolerance = 1e-14)
    testthat::expect_identical(names(got), names(ref_wide))
  }

  # Explicit spot checks on grid output: mixed, constant, sparse, all-NA, missing
  grid_out <- whep:::.nb_inputs(inputs, whep:::.nb_key("grid"))
  testthat::expect_identical(
    grid_out$method_synthetic,
    c("alpha|zeta", NA_character_, NA_character_, NA_character_)
  )
  testthat::expect_identical(
    grid_out$method_deposition_scope,
    c("land", NA_character_, "land", NA_character_)
  )
  testthat::expect_identical(
    grid_out$method_human_population,
    rep(NA_character_, 4L)
  )
  testthat::expect_identical(
    grid_out$method_unattributed,
    c("a_rule|b_rule", NA_character_, "a_rule|c_rule", NA_character_)
  )
  testthat::expect_equal(grid_out$synthetic, c(4, 0, 0, 0))
  testthat::expect_equal(grid_out$bnf, rep(0, 4L))
  testthat::expect_equal(grid_out$n_input_full_t, c(6.5, 0, 1.0, 5.0))
  testthat::expect_equal(grid_out$n_input_for_n2o_t, c(6.0, 3.0, 0.6, 5.0))
  testthat::expect_identical(inputs, snapshot)
})

testthat::test_that(".nb_inputs handles empty inputs, no method cols, and >30 unique stamps", {
  key <- whep:::.nb_key("polity")
  empty <- tibble::tibble(
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    fert_type = character(),
    n_input_t = numeric(),
    method_synthetic = character()
  )
  got_empty <- whep:::.nb_inputs(empty, key)
  testthat::expect_equal(nrow(got_empty), 0L)
  testthat::expect_true(all(
    c(
      names(whep:::.nb_fert_type_map),
      "n_input_full_t",
      "method_synthetic"
    ) %in%
      names(got_empty)
  ))
  testthat::expect_equal(nrow(whep:::.nb_input_methods(empty, key)), 0L)

  bare <- tibble::tibble(
    polity_code = "ESP-1846-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    fert_type = "synthetic",
    n_input_t = 12
  )
  testthat::expect_null(whep:::.nb_input_methods(bare, key))
  got_bare <- whep:::.nb_inputs(bare, key)
  testthat::expect_equal(got_bare$synthetic, 12)
  testthat::expect_equal(got_bare$n_input_full_t, 12)

  # >30 distinct values in one group exercises the non-bitmask fallback branch
  stamps <- paste0("m_", sprintf("%02d", seq_len(35L)))
  many <- tibble::tibble(
    polity_code = rep(c("ESP-1846-2025", "FRA-1945-2025"), c(35L, 3L)),
    item_cbs_code = 2511L,
    year = 2010L,
    fert_type = "synthetic",
    n_input_t = 1,
    method_synthetic = c(rev(stamps), "m_02", NA_character_, "m_01")
  )
  got_many <- whep:::.nb_inputs(many, key)
  testthat::expect_identical(
    got_many$method_synthetic,
    c(paste(sort(stamps), collapse = "|"), "m_01|m_02")
  )
  testthat::expect_equal(got_many$synthetic, c(35, 3))
})

testthat::test_that(".nb_pool_loss_rows matches excreta weighting and fallback separation", {
  key <- whep:::.nb_key("grid")
  rows <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~fert_type, ~n_input_t,
    ~excreta_cpp_share, ~method_excreta_species,
    0.25, 50.25, "ESP-1846-2025", 3000L, 2010L, "excreta", 2, 0.2,
    "engine_livestock_category",
    0.25, 50.25, "ESP-1846-2025", 3000L, 2010L, "excreta", 3, 0.7,
    "faostat_species_group",
    0.25, 50.25, "ESP-1846-2025", 3000L, 2010L, "excreta", 5, NA_real_,
    "fallback_label_no_species",
    0.25, 50.25, "FRA-1945-2025", 3000L, 2010L, "excreta", 4, 0.5,
    "engine_livestock_category",
    0.25, 50.25, "FRA-1945-2025", 3000L, 2010L, "excreta", 2, NA_real_,
    "unknown_src",
    0.25, 50.25, "DEU-1990-2025", 3000L, 2010L, "excreta", 0, NA_real_,
    "engine_livestock_category",
    0.25, 50.25, "ESP-1846-2025", 2511L, 2010L, "synthetic", 1, NA_real_,
    NA_character_,
    0.25, 50.25, "ESP-1846-2025", 2511L, 2010L, "synthetic", 2, NA_real_,
    NA_character_
  )
  got <- whep:::.nb_pool_loss_rows(rows, key)

  testthat::expect_equal(nrow(got), 5L)
  testthat::expect_equal(got$n_input_t, c(5, 5, 6, 0, 3))
  testthat::expect_equal(
    got$excreta_cpp_share,
    c((2 * 0.2 + 3 * 0.7) / 5, NA_real_, NA_real_, NA_real_, NA_real_),
    tolerance = 1e-14
  )
  testthat::expect_identical(
    got$method_excreta_species,
    c(
      "engine_livestock_category|faostat_species_group",
      "fallback_label_no_species",
      "unknown_src",
      "no_excreta_n",
      NA_character_
    )
  )

  # Without excreta_cpp_share column
  bare <- dplyr::select(rows, -"excreta_cpp_share", -"method_excreta_species")
  got_bare <- whep:::.nb_pool_loss_rows(bare, key)
  testthat::expect_equal(nrow(got_bare), 4L)
  testthat::expect_equal(got_bare$n_input_t, c(10, 6, 0, 3))
})

testthat::test_that("build_nitrogen_balance() year-by-year with initial_retained_pool matches multi-year Meisinger call (#1532)", {
  # Three-year native polity_code fixture covering:
  # - wheat (2511): multi-fert_type key where synthetic drops to 0 in 2011 and
  #   manure_liquid newly appears in 2011, with zero drainage in 2011 followed
  #   by drainage in 2012;
  # - barley (2513): newly appearing key in 2011 (absent in 2010), continuing in
  #   2012;
  # - maize (2514): present in 2010, absent in 2011, reappearing in 2012.
  n_inputs <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_cbs_code, ~year, ~fert_type,      ~n_input_t,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "synthetic",     60,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2010L, "manure_solid",  40,
    0.25, 50.25, "ESP-1975-2025", 2514L,          2010L, "synthetic",     50,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2011L, "manure_solid",  35,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2011L, "manure_liquid", 25,
    0.25, 50.25, "ESP-1975-2025", 2513L,          2011L, "synthetic",     70,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2012L, "synthetic",     45,
    0.25, 50.25, "ESP-1975-2025", 2511L,          2012L, "manure_solid",  30,
    0.25, 50.25, "ESP-1975-2025", 2513L,          2012L, "synthetic",     55,
    0.25, 50.25, "ESP-1975-2025", 2514L,          2012L, "synthetic",     40
  )
  npp <- tibble::tribble(
    ~lon, ~lat,  ~polity_code,    ~item_prod_code, ~item_cbs_code, ~year,
    ~area_ha, ~product_dm_t, ~residue_dm_t, ~root_dm_t, ~residue_soil_dm_t,
    0.25, 50.25, "ESP-1975-2025", "15",            2511L,          2010L,
    100,      400,           200,           100,        100,
    0.25, 50.25, "ESP-1975-2025", "56",            2514L,          2010L,
    80,       300,           150,            80,         80,
    0.25, 50.25, "ESP-1975-2025", "15",            2511L,          2011L,
    100,      350,           180,            90,         90,
    0.25, 50.25, "ESP-1975-2025", "44",            2513L,          2011L,
    90,       320,           160,            80,         80,
    0.25, 50.25, "ESP-1975-2025", "15",            2511L,          2012L,
    100,      380,           190,            95,         95,
    0.25, 50.25, "ESP-1975-2025", "44",            2513L,          2012L,
    90,       310,           155,            75,         75,
    0.25, 50.25, "ESP-1975-2025", "56",            2514L,          2012L,
    80,       260,           130,            65,         65
  )
  keys <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year
  )
  n_balance_drivers <- dplyr::distinct(
    n_inputs,
    .data$lon,
    .data$lat,
    .data$polity_code,
    .data$item_cbs_code,
    .data$year,
    .data$fert_type
  ) |>
    dplyr::mutate(
      fert_type = whep:::.nb_loss_fert_type(.data$fert_type),
      moisture_regime = "wet"
    )
  drainage_by_year <- c(`2010` = 600, `2011` = 0, `2012` = 300)
  n_balance_leaching_drivers <- keys |>
    dplyr::mutate(
      moisture_regime = "wet",
      climate = "ATL",
      irrig_cat = "Rainfed",
      land_use = "Cropland",
      cn_input = 15,
      tillage = "Tillage",
      som_share = 0.03,
      root_depth_cm = 100,
      soil_porosity = 0.45,
      drainage_mm = unname(drainage_by_year[as.character(.data$year)])
    )
  full_data <- list(
    n_inputs = n_inputs,
    npp_n_input = npp,
    n_balance_drivers = n_balance_drivers,
    n_balance_leaching_drivers = n_balance_leaching_drivers
  )
  slice_year <- function(yr) {
    purrr::map(full_data, \(tbl) dplyr::filter(tbl, .data$year == yr))
  }
  methods <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    leaching = "meisinger_drainage",
    regime = "none"
  )

  multi <- whep::build_nitrogen_balance(methods = methods, data = full_data) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)

  b2010 <- whep::build_nitrogen_balance(
    methods = methods,
    data = slice_year(2010L)
  )
  p2010 <- attr(b2010, "retained_pool")
  testthat::expect_s3_class(p2010, "tbl_df")
  testthat::expect_true("fert_type" %in% names(p2010))

  d2011 <- slice_year(2011L)
  d2011$initial_retained_pool <- p2010
  b2011 <- whep::build_nitrogen_balance(methods = methods, data = d2011)
  p2011 <- attr(b2011, "retained_pool")
  # Maize (2514) was absent in 2011, so its 2010 pool must carry untouched.
  testthat::expect_true(2514L %in% p2011$item_cbs_code)

  d2012 <- slice_year(2012L)
  d2012$initial_retained_pool <- p2011
  b2012 <- whep::build_nitrogen_balance(methods = methods, data = d2012)

  stepped <- dplyr::bind_rows(b2010, b2011, b2012) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)

  for (col in c(
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    "retained_carried_in_n_t",
    "n2o_indirect_no3_n_t",
    "total_gwp_co2e_kg"
  )) {
    testthat::expect_equal(
      stepped[[col]],
      multi[[col]],
      tolerance = 1e-12,
      info = col
    )
  }
  testthat::expect_equal(
    stepped$surplus_t + stepped$retained_carried_in_n_t,
    stepped$no3_n_t +
      stepped$denitrification_n_t +
      stepped$retained_profile_n_t,
    tolerance = 1e-12
  )
  # Year 2011 and 2012 provenance stamps match the multi-year run verbatim.
  testthat::expect_identical(
    stepped$method_leaching[stepped$year >= 2011L],
    multi$method_leaching[multi$year >= 2011L]
  )

  # Also works with split water regimes (water_regime in carry_over_by).
  regime_shares <- keys |>
    dplyr::mutate(irrigated_area_share = 0.25, irrigated_yield_share = 0.3)
  split_data <- c(full_data, list(regime_shares = regime_shares))
  split_methods <- utils::modifyList(methods, list(regime = "area_split"))
  multi_split <- whep::build_nitrogen_balance(
    methods = split_methods,
    data = split_data
  ) |>
    dplyr::arrange(.data$year, .data$item_cbs_code, .data$water_regime)

  slice_split <- function(yr) {
    purrr::map(split_data, \(tbl) dplyr::filter(tbl, .data$year == yr))
  }
  s10 <- whep::build_nitrogen_balance(
    methods = split_methods,
    data = slice_split(2010L)
  )
  d11 <- slice_split(2011L)
  d11$initial_retained_pool <- attr(s10, "retained_pool")
  s11 <- whep::build_nitrogen_balance(methods = split_methods, data = d11)
  d12 <- slice_split(2012L)
  d12$initial_retained_pool <- attr(s11, "retained_pool")
  s12 <- whep::build_nitrogen_balance(methods = split_methods, data = d12)
  stepped_split <- dplyr::bind_rows(s10, s11, s12) |>
    dplyr::arrange(.data$year, .data$item_cbs_code, .data$water_regime)

  for (col in c(
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    "retained_carried_in_n_t"
  )) {
    testthat::expect_equal(
      stepped_split[[col]],
      multi_split[[col]],
      tolerance = 1e-12,
      info = paste("split", col)
    )
  }

  # Also works on legacy area_code callers, including an area absent in year 2.
  to_area <- function(tbl) {
    tbl |>
      dplyr::mutate(
        area_code = dplyr::if_else(.data$item_cbs_code == 2514L, 68L, 203L)
      ) |>
      dplyr::select(-"polity_code")
  }
  legacy_full <- purrr::map(full_data, to_area)
  legacy_multi <- whep::build_nitrogen_balance(
    methods = methods,
    data = legacy_full
  ) |>
    dplyr::arrange(.data$year, .data$area_code, .data$item_cbs_code)
  slice_legacy <- function(yr) {
    purrr::map(legacy_full, \(tbl) dplyr::filter(tbl, .data$year == yr))
  }
  l10 <- whep::build_nitrogen_balance(
    methods = methods,
    data = slice_legacy(2010L)
  )
  ld11 <- slice_legacy(2011L)
  ld11$initial_retained_pool <- attr(l10, "retained_pool")
  testthat::expect_true("area_code" %in% names(ld11$initial_retained_pool))
  l11 <- whep::build_nitrogen_balance(methods = methods, data = ld11)
  ld12 <- slice_legacy(2012L)
  ld12$initial_retained_pool <- attr(l11, "retained_pool")
  l12 <- whep::build_nitrogen_balance(methods = methods, data = ld12)
  legacy_stepped <- dplyr::bind_rows(l10, l11, l12) |>
    dplyr::arrange(.data$year, .data$area_code, .data$item_cbs_code)
  for (col in c(
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    "retained_carried_in_n_t"
  )) {
    testthat::expect_equal(
      legacy_stepped[[col]],
      legacy_multi[[col]],
      tolerance = 1e-12,
      info = paste("legacy", col)
    )
  }

  # Also works at polity resolution (no lon/lat/water_regime in key).
  polity_full <- purrr::map(
    full_data,
    \(tbl) dplyr::select(tbl, -dplyr::any_of(c("lon", "lat")))
  )
  polity_multi <- whep::build_nitrogen_balance(
    methods = methods,
    resolution = "polity",
    data = polity_full
  ) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)
  slice_polity <- function(yr) {
    purrr::map(polity_full, \(tbl) dplyr::filter(tbl, .data$year == yr))
  }
  q10 <- whep::build_nitrogen_balance(
    methods = methods,
    resolution = "polity",
    data = slice_polity(2010L)
  )
  qd11 <- slice_polity(2011L)
  qd11$initial_retained_pool <- attr(q10, "retained_pool")
  q11 <- whep::build_nitrogen_balance(
    methods = methods,
    resolution = "polity",
    data = qd11
  )
  qd12 <- slice_polity(2012L)
  qd12$initial_retained_pool <- attr(q11, "retained_pool")
  q12 <- whep::build_nitrogen_balance(
    methods = methods,
    resolution = "polity",
    data = qd12
  )
  polity_stepped <- dplyr::bind_rows(q10, q11, q12) |>
    dplyr::arrange(.data$year, .data$item_cbs_code)
  for (col in c(
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    "retained_carried_in_n_t"
  )) {
    testthat::expect_equal(
      polity_stepped[[col]],
      polity_multi[[col]],
      tolerance = 1e-12,
      info = paste("polity", col)
    )
  }

  # Under ipcc_fracleach no retained_pool attribute is attached and output is
  # untouched.
  fl_methods <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    leaching = "ipcc_fracleach",
    regime = "none"
  )
  fl_out <- whep::build_nitrogen_balance(
    methods = fl_methods,
    data = slice_year(2010L)
  )
  testthat::expect_null(attr(fl_out, "retained_pool"))
})

testthat::test_that("build_nitrogen_balance() aborts on invalid data$initial_retained_pool (#1532)", {
  d <- list(
    n_inputs = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = "ESP-1975-2025",
      item_cbs_code = 2511L,
      year = 2011L,
      fert_type = "synthetic",
      n_input_t = 60
    ),
    npp_n_input = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = "ESP-1975-2025",
      item_prod_code = "15",
      item_cbs_code = 2511L,
      year = 2011L,
      area_ha = 100,
      product_dm_t = 350,
      residue_dm_t = 180,
      root_dm_t = 90,
      residue_soil_dm_t = 90
    ),
    n_balance_drivers = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = "ESP-1975-2025",
      item_cbs_code = 2511L,
      year = 2011L,
      fert_type = "Synthetic",
      moisture_regime = "wet"
    ),
    n_balance_leaching_drivers = tibble::tibble(
      lon = 0.25,
      lat = 50.25,
      polity_code = "ESP-1975-2025",
      item_cbs_code = 2511L,
      year = 2011L,
      moisture_regime = "wet",
      climate = "ATL",
      irrig_cat = "Rainfed",
      land_use = "Cropland",
      cn_input = 15,
      tillage = "Tillage",
      som_share = 0.03,
      root_depth_cm = 100,
      soil_porosity = 0.45,
      drainage_mm = 600
    )
  )
  methods <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    leaching = "meisinger_drainage",
    regime = "none"
  )

  # Missing fert_type column.
  d_missing_ft <- d
  d_missing_ft$initial_retained_pool <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1975-2025",
    item_cbs_code = 2511L,
    retained_profile_n_t = 10
  )
  testthat::expect_error(
    whep::build_nitrogen_balance(methods = methods, data = d_missing_ft),
    class = "whep_leaching_initial_pool"
  )

  # Unknown fert_type value.
  d_bad_ft <- d
  d_bad_ft$initial_retained_pool <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1975-2025",
    item_cbs_code = 2511L,
    fert_type = "Bogus",
    retained_profile_n_t = 10
  )
  testthat::expect_error(
    whep::build_nitrogen_balance(methods = methods, data = d_bad_ft),
    class = "whep_leaching_initial_pool"
  )

  # Negative pool value.
  d_neg <- d
  d_neg$initial_retained_pool <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1975-2025",
    item_cbs_code = 2511L,
    fert_type = "Synthetic",
    retained_profile_n_t = -5
  )
  testthat::expect_error(
    whep::build_nitrogen_balance(methods = methods, data = d_neg),
    class = "whep_leaching_initial_pool"
  )
})

testthat::test_that("gridded multi-year Meisinger closes balance, carries pool, rejects duplicate drivers, and keeps restricted provenance", {
  base_grid <- tidyr::expand_grid(
    lon = c(0.25, 0.75),
    lat = 50.25,
    polity_code = "ESP-1975-2025",
    item_cbs_code = c(2511L, 3000L),
    year = 2010:2011
  )
  n_inputs <- tidyr::expand_grid(
    base_grid,
    fert_type = c("synthetic", "manure_solid", "recycling")
  ) |>
    dplyr::mutate(
      n_input_t = dplyr::case_when(
        .data$fert_type == "synthetic" ~ 40,
        .data$fert_type == "manure_solid" ~ 20,
        TRUE ~ 10
      )
    )
  npp <- base_grid |>
    dplyr::mutate(
      item_prod_code = dplyr::if_else(
        .data$item_cbs_code == 2511L,
        "15",
        "3000"
      ),
      area_ha = 25,
      product_dm_t = 30,
      residue_dm_t = 15,
      root_dm_t = 8,
      residue_soil_dm_t = 5
    )
  ag_land <- base_grid |>
    dplyr::mutate(
      land_use = dplyr::if_else(
        .data$item_cbs_code == 3000L,
        "grassland",
        "cropland"
      ),
      area_ha = 25
    )
  res_dest <- tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    item_prod_code = character(),
    residue_dm_t = double(),
    region_krausmann = character(),
    region_un_sub = character()
  )
  drivers <- tidyr::expand_grid(
    base_grid,
    fert_type = c("Synthetic", "Solid", "Recycling")
  ) |>
    dplyr::mutate(moisture_regime = "wet")
  leach_drv <- base_grid |>
    dplyr::mutate(
      moisture_regime = "wet",
      climate = "ATL",
      irrig_cat = "Rainfed",
      land_use = dplyr::if_else(
        .data$item_cbs_code == 3000L,
        "Grassland",
        "Cropland"
      ),
      c_input_t = dplyr::if_else(.data$lon == 0.25, 1000, NA_real_),
      c_input_mgc_ha = dplyr::if_else(
        .data$lon == 0.75 & .data$item_cbs_code == 3000L,
        20,
        NA_real_
      ),
      method_c_input = dplyr::if_else(
        .data$lon == 0.25,
        "soil_carbon_inputs",
        dplyr::if_else(
          .data$item_cbs_code == 3000L,
          "nearest_grassland",
          NA_character_
        )
      ),
      tillage = "Tillage",
      som_share = 0.03,
      root_depth_cm = 100,
      soil_porosity = 0.45,
      drainage_mm = 400
    )
  d <- list(
    n_inputs = n_inputs,
    npp_n_input = npp,
    ag_land_support = ag_land,
    residue_destiny_input = res_dest,
    n_balance_drivers = drivers,
    n_balance_leaching_drivers = leach_drv
  )
  methods <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "meisinger_drainage",
    regime = "none"
  )

  both <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    data = d
  ))
  testthat::expect_equal(
    both$n_balance_t,
    both$n_input_full_t - both$n_output_full_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    both$surplus_t,
    pmax(0, both$n_balance_t),
    tolerance = 1e-12
  )
  testthat::expect_true(is.data.frame(attr(both, "retained_pool")))

  # Splitting 2010 then 2011 via initial_retained_pool matches the 2-year run.
  filter_year <- function(lst, yr) {
    lapply(lst, \(df) {
      if (is.data.frame(df) && "year" %in% names(df)) {
        dplyr::filter(df, .data$year == yr)
      } else {
        df
      }
    })
  }
  y1 <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    data = filter_year(d, 2010L)
  ))
  d2 <- filter_year(d, 2011L)
  d2$initial_retained_pool <- attr(y1, "retained_pool")
  y2 <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    data = d2
  ))
  both_2011 <- dplyr::filter(both, .data$year == 2011L) |>
    dplyr::arrange(.data$lon, .data$lat, .data$item_cbs_code)
  y2_ord <- dplyr::arrange(y2, .data$lon, .data$lat, .data$item_cbs_code)
  testthat::expect_equal(
    y2_ord$no3_n_t,
    both_2011$no3_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    y2_ord$retained_profile_n_t,
    both_2011$retained_profile_n_t,
    tolerance = 1e-12
  )

  # Duplicate key in n_balance_leaching_drivers aborts as many-to-one violation.
  d_dup <- d
  d_dup$n_balance_leaching_drivers <- dplyr::bind_rows(
    leach_drv,
    leach_drv[1L, ]
  )
  testthat::expect_error(
    suppressMessages(whep::build_nitrogen_balance(
      methods = methods,
      data = d_dup
    ))
  )

  # Restricted provenance propagates from either n_inputs or data elements.
  tag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  d_r_in <- d
  d_r_in$n_inputs <- whep::whep_carry_access(d$n_inputs, tag)
  out_r_in <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    data = d_r_in
  ))
  testthat::expect_identical(whep::whep_data_access(out_r_in), "restricted")

  d_r_drv <- d
  d_r_drv$n_balance_leaching_drivers <- whep::whep_carry_access(
    d$n_balance_leaching_drivers,
    tag
  )
  out_r_drv <- suppressMessages(whep::build_nitrogen_balance(
    methods = methods,
    data = d_r_drv
  ))
  testthat::expect_identical(whep::whep_data_access(out_r_drv), "restricted")
})

# Offline invariants and edge-case hardening ----------------------------------

.nb_inv_base_data <- function(scale = 1, years = c(2010L, 2011L)) {
  grid <- tidyr::expand_grid(
    lon = c(0.25, 0.75),
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = c(2511L, 3000L),
    year = years
  )
  fert_weights <- tibble::tribble(
    ~fert_type,           ~amt,
    "bnf",                4,
    "deposition",         2,
    "human",              1,
    "manure_liquid",      3,
    "manure_solid",       8,
    "som_mineralization", 5,
    "synthetic",          30,
    "recycling",          6
  )
  n_inputs <- tidyr::crossing(grid, fert_weights) |>
    dplyr::mutate(
      n_input_t = dplyr::if_else(
        .data$item_cbs_code == 3000L & .data$fert_type == "synthetic",
        0,
        .data$amt *
          dplyr::if_else(.data$lon == 0.25, 1, 1.4) *
          dplyr::if_else(.data$year == min(years), 1, 0.8) *
          scale
      )
    ) |>
    dplyr::select(-"amt")
  npp <- grid |>
    dplyr::filter(.data$item_cbs_code == 2511L) |>
    dplyr::mutate(
      item_prod_code = "15",
      area_ha = 25,
      product_dm_t = 35 * scale,
      residue_dm_t = 18 * scale,
      root_dm_t = 9 * scale,
      residue_soil_dm_t = 6 * scale
    )
  ag_land <- grid |>
    dplyr::mutate(
      land_use = dplyr::if_else(
        .data$item_cbs_code == 3000L,
        "grassland",
        "cropland"
      ),
      area_ha = 25
    )
  res_dest <- grid |>
    dplyr::filter(.data$item_cbs_code == 2511L) |>
    dplyr::mutate(
      item_prod_code = "15",
      residue_dm_t = 18 * scale,
      region_krausmann = "Western Europe",
      region_un_sub = "Southern Europe"
    )
  intake <- tibble::tibble(
    year = years,
    territory = "ESP-1800-2025",
    sub_territory = "0.25_40.25",
    livestock_category = "Cattle_milk",
    item_cbs_code = NA_integer_,
    feed_quality = "grass",
    intake_dm_t = 40 * scale
  )
  carbon_bal <- tidyr::expand_grid(
    lon = c(0.25, 0.75),
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = years
  ) |>
    dplyr::mutate(
      land_use = "Cropland",
      area_ha = 25,
      son_change_kgn_ha = -2 * scale
    )
  drivers <- tidyr::crossing(
    grid,
    fert_type = c(
      "Excreta",
      "Liquid",
      "Solid",
      "SOM",
      "Synthetic",
      "Human",
      "Recycling"
    )
  ) |>
    dplyr::mutate(moisture_regime = "wet")
  leach_drv <- grid |>
    dplyr::mutate(
      moisture_regime = "wet",
      climate = "ATL",
      irrig_cat = "Rainfed",
      land_use = dplyr::if_else(
        .data$item_cbs_code == 3000L,
        "Grassland",
        "Cropland"
      ),
      cn_input = 15,
      tillage = "Tillage",
      som_share = 0.03,
      root_depth_cm = 100,
      soil_porosity = 0.45,
      drainage_mm = 400
    )
  list(
    n_inputs = n_inputs,
    npp_n_input = npp,
    ag_land_support = ag_land,
    residue_destiny_input = res_dest,
    livestock_intake = intake,
    carbon_balance = carbon_bal,
    n_balance_drivers = drivers,
    n_balance_leaching_drivers = leach_drv
  )
}

.nb_inv_gnm_drivers <- function(leach_drv) {
  leach_drv |>
    dplyr::mutate(
      runoff_mm = 250,
      surface_runoff_fraction = 0.2,
      slope_m_per_km = 5,
      temp_c_annual_mean = 12,
      soil_field_capacity = 0.3,
      soil_wilting_point = 0.12,
      soil_texture_class = "medium",
      soil_drainage_class = "well_drained",
      soil_organic_carbon_pct = 2.0
    )
}

.nb_inv_assert_identities <- function(out, leaching_method, gwp = "ar6") {
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_false(inherits(out, "data.table"))
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))

  # Output aggregate identities
  testthat::expect_equal(
    out$n_output_residues_t,
    out$prod_n_t + out$used_residue_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$n_output_som_t,
    out$prod_n_t + out$som_sequestration_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$n_output_useful_t,
    out$prod_n_t +
      out$used_residue_n_t +
      out$grazed_weeds_n_t +
      out$som_sequestration_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$n_output_std_t,
    out$prod_n_t + out$grazed_weeds_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$n_output_full_t,
    out$prod_n_t +
      out$used_residue_n_t +
      out$bedding_residue_n_t +
      out$burnt_residue_n_t +
      out$grazed_weeds_n_t +
      out$nh3_n_t +
      out$som_sequestration_n_t,
    tolerance = 1e-12
  )

  # Balance closure, surplus non-negativity, and post-cap SOM invariant
  testthat::expect_equal(
    out$n_balance_t,
    out$n_input_full_t - out$n_output_full_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$surplus_t,
    pmax(0, out$n_balance_t),
    tolerance = 1e-12
  )
  testthat::expect_true(all(out$surplus_t >= 0))
  testthat::expect_false(any(
    out$som_sequestration_n_t > 0 & out$n_balance_t < -1e-12
  ))

  # Leaching mass-balance conservation
  if (leaching_method == "meisinger_drainage") {
    testthat::expect_equal(
      out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
      out$surplus_t + out$retained_carried_in_n_t,
      tolerance = 1e-11
    )
  } else if (leaching_method %in% c("ipcc_fracleach", "fracleach_surplus")) {
    testthat::expect_equal(
      out$no3_n_t + out$denitrification_n_t + out$retained_profile_n_t,
      out$surplus_t,
      tolerance = 1e-11
    )
  } else if (leaching_method == "image_gnm") {
    testthat::expect_equal(
      out$no3_n_t +
        out$denitrification_n_t +
        out$retained_profile_n_t +
        pmin(out$surface_runoff_n_t, out$surplus_t),
      out$surplus_t,
      tolerance = 1e-11
    )
  }

  # NUE and surplus_share formulas
  ratio <- whep:::.nb_ratio
  testthat::expect_equal(
    out$surplus_share,
    ratio(out$surplus_t, out$n_input_full_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$nue_std,
    ratio(out$prod_n_t, out$n_input_std_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$nue_residues,
    ratio(out$n_output_residues_t, out$n_input_std_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$nue_som,
    ratio(out$n_output_som_t, out$n_input_full_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$nue_useful,
    ratio(out$n_output_useful_t, out$n_input_full_t),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$nue_full,
    ratio(out$n_output_full_t, out$n_input_som_t),
    tolerance = 1e-12
  )

  # GWP formula
  gwp_n2o <- switch(gwp, ar6 = 273, ar5 = 265, ar4 = 298)
  testthat::expect_equal(
    out$total_gwp_co2e_kg,
    (out$n2o_direct_n_t +
      out$n2o_indirect_nh3_n_t +
      out$n2o_indirect_no3_n_t) *
      (44 / 28) *
      gwp_n2o *
      1000,
    tolerance = 1e-9
  )
}

testthat::test_that("mass-balance and conservation invariants hold across all leaching methods and resolutions", {
  base_d <- .nb_inv_base_data(scale = 1, years = c(2010L, 2011L))

  for (lm in c(
    "ipcc_fracleach",
    "fracleach_surplus",
    "meisinger_drainage",
    "image_gnm"
  )) {
    d <- base_d
    if (lm == "image_gnm") {
      d$n_balance_leaching_drivers <- .nb_inv_gnm_drivers(
        d$n_balance_leaching_drivers
      )
    }
    m <- list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = lm,
      regime = "none"
    )
    out <- whep::build_nitrogen_balance(
      methods = m,
      resolution = "grid",
      data = d,
      som_seq_allocation = "mirror_unattributed"
    )
    .nb_inv_assert_identities(out, lm)
    testthat::expect_true(all(out$n_input_std_t == out$n_input_full_nosom_t))
    testthat::expect_true(all(out$n_input_full_t >= out$n_input_full_nosom_t))
  }

  # Polity resolution with pointblank expectations
  pol_d <- list(
    n_inputs = dplyr::summarise(
      base_d$n_inputs,
      n_input_t = sum(.data$n_input_t),
      .by = c("polity_code", "item_cbs_code", "year", "fert_type")
    ),
    npp_n_input = dplyr::summarise(
      base_d$npp_n_input,
      area_ha = sum(.data$area_ha),
      product_dm_t = sum(.data$product_dm_t),
      residue_dm_t = sum(.data$residue_dm_t),
      root_dm_t = sum(.data$root_dm_t),
      residue_soil_dm_t = sum(.data$residue_soil_dm_t),
      .by = c("polity_code", "item_prod_code", "item_cbs_code", "year")
    ),
    ag_land_support = base_d$ag_land_support,
    residue_destiny_input = dplyr::summarise(
      base_d$residue_destiny_input,
      residue_dm_t = sum(.data$residue_dm_t),
      .by = c(
        "polity_code",
        "item_cbs_code",
        "year",
        "item_prod_code",
        "region_krausmann",
        "region_un_sub"
      )
    ),
    livestock_intake = base_d$livestock_intake,
    carbon_balance = dplyr::summarise(
      base_d$carbon_balance,
      area_ha = sum(.data$area_ha),
      son_change_kgn_ha = mean(.data$son_change_kgn_ha),
      .by = c("polity_code", "land_use", "year")
    ),
    n_balance_drivers = dplyr::distinct(
      base_d$n_balance_drivers,
      .data$polity_code,
      .data$item_cbs_code,
      .data$year,
      .data$fert_type,
      .keep_all = TRUE
    ) |>
      dplyr::select(-"lon", -"lat"),
    n_balance_leaching_drivers = dplyr::distinct(
      base_d$n_balance_leaching_drivers,
      .data$polity_code,
      .data$item_cbs_code,
      .data$year,
      .keep_all = TRUE
    ) |>
      dplyr::select(-"lon", -"lat")
  )
  out_pol <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    resolution = "polity",
    data = pol_d,
    gwp = "ar5",
    som_seq_allocation = "mirror_unattributed"
  )
  .nb_inv_assert_identities(out_pol, "meisinger_drainage", gwp = "ar5")

  # GWP standard monotonicity: AR4 (298) > AR6 (273) > AR5 (265)
  out_ar6 <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    resolution = "polity",
    data = pol_d,
    gwp = "ar6",
    som_seq_allocation = "mirror_unattributed"
  )
  out_ar4 <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    resolution = "polity",
    data = pol_d,
    gwp = "ar4",
    som_seq_allocation = "mirror_unattributed"
  )
  testthat::expect_true(all(
    out_ar4$total_gwp_co2e_kg > out_ar6$total_gwp_co2e_kg
  ))
  testthat::expect_true(all(
    out_ar6$total_gwp_co2e_kg > out_pol$total_gwp_co2e_kg
  ))

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(
    out_pol,
    columns = c(
      "polity_code",
      "item_cbs_code",
      "year",
      "n_input_full_t",
      "n_output_full_t",
      "n_balance_t",
      "surplus_t",
      "total_gwp_co2e_kg"
    )
  )
  pointblank::expect_col_vals_not_null(
    out_pol,
    columns = c("n_input_full_t", "n_output_full_t", "n_balance_t", "surplus_t")
  )
  pointblank::expect_col_vals_gte(out_pol, columns = "surplus_t", value = 0)
})

testthat::test_that("linear balance flows scale homogeneously while NUE ratios are scale-invariant", {
  k <- 3.5
  d1 <- .nb_inv_base_data(scale = 1, years = c(2010L, 2011L))
  dk <- .nb_inv_base_data(scale = k, years = c(2010L, 2011L))
  flow_cols <- c(
    "n_input_full_t",
    "n_input_full_nosom_t",
    "n_input_std_t",
    "n_input_som_t",
    "n_input_for_n2o_t",
    "prod_n_t",
    "used_residue_n_t",
    "bedding_residue_n_t",
    "burnt_residue_n_t",
    "grazed_weeds_n_t",
    "som_sequestration_n_t",
    "n_output_full_t",
    "nh3_n_t",
    "n2o_direct_n_t",
    "no3_n_t",
    "denitrification_n_t",
    "retained_profile_n_t",
    "n2o_indirect_no3_n_t",
    "n2o_indirect_nh3_n_t",
    "n_balance_t",
    "surplus_t",
    "total_gwp_co2e_kg"
  )
  ratio_cols <- c(
    "surplus_share",
    "nue_std",
    "nue_residues",
    "nue_som",
    "nue_useful",
    "nue_full"
  )

  for (lm in c("ipcc_fracleach", "fracleach_surplus", "meisinger_drainage")) {
    m <- list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = lm,
      regime = "none"
    )
    b1 <- whep::build_nitrogen_balance(
      methods = m,
      data = d1,
      som_seq_allocation = "mirror_unattributed"
    ) |>
      dplyr::arrange(.data$lon, .data$lat, .data$item_cbs_code, .data$year)
    bk <- whep::build_nitrogen_balance(
      methods = m,
      data = dk,
      som_seq_allocation = "mirror_unattributed"
    ) |>
      dplyr::arrange(.data$lon, .data$lat, .data$item_cbs_code, .data$year)

    for (col in flow_cols) {
      testthat::expect_equal(
        bk[[col]],
        k * b1[[col]],
        tolerance = 1e-9,
        info = paste(lm, col)
      )
    }
    for (col in ratio_cols) {
      testthat::expect_equal(
        bk[[col]],
        b1[[col]],
        tolerance = 1e-12,
        info = paste(lm, col)
      )
    }
  }
})

testthat::test_that("build_nitrogen_balance is permutation-invariant across rows and years", {
  d_asc <- .nb_inv_base_data(scale = 1, years = c(2010L, 2011L, 2012L))
  rev_rows <- function(tbl) {
    if (nrow(tbl) <= 1L) {
      return(tbl)
    }
    tbl[rev(seq_len(nrow(tbl))), , drop = FALSE]
  }
  d_rev <- lapply(d_asc, rev_rows)
  m <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "meisinger_drainage",
    regime = "none"
  )

  out_asc <- whep::build_nitrogen_balance(
    methods = m,
    data = d_asc,
    som_seq_allocation = "mirror_unattributed"
  ) |>
    dplyr::arrange(
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$item_cbs_code,
      .data$year
    )
  out_rev <- whep::build_nitrogen_balance(
    methods = m,
    data = d_rev,
    som_seq_allocation = "mirror_unattributed"
  ) |>
    dplyr::arrange(
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$item_cbs_code,
      .data$year
    )

  pool_asc <- attr(out_asc, "retained_pool") |>
    dplyr::arrange(
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$item_cbs_code,
      .data$fert_type
    )
  pool_rev <- attr(out_rev, "retained_pool") |>
    dplyr::arrange(
      .data$lon,
      .data$lat,
      .data$polity_code,
      .data$item_cbs_code,
      .data$fert_type
    )

  attr(out_asc, "retained_pool") <- NULL
  attr(out_rev, "retained_pool") <- NULL
  testthat::expect_equal(out_rev, out_asc, tolerance = 1e-12)
  testthat::expect_equal(pool_rev, pool_asc, tolerance = 1e-12)
})

testthat::test_that("zero-input identity holds and carried pool still conserves mass at zero input", {
  zero_d <- list(
    n_inputs = tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      year = 2010L,
      fert_type = "synthetic",
      n_input_t = 0
    ),
    n_balance_drivers = tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      year = 2010L,
      fert_type = "Synthetic",
      moisture_regime = "wet"
    ),
    n_balance_leaching_drivers = tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      year = 2010L,
      moisture_regime = "wet",
      climate = "ATL",
      irrig_cat = "Rainfed",
      land_use = "Cropland",
      cn_input = 15,
      tillage = "Tillage",
      som_share = 0.03,
      root_depth_cm = 100,
      soil_porosity = 0.45,
      drainage_mm = 400
    )
  )

  for (lm in c("ipcc_fracleach", "fracleach_surplus", "meisinger_drainage")) {
    out <- whep::build_nitrogen_balance(
      methods = list(
        nh3 = "ipcc",
        n2o = "ipcc2019",
        n2o_indirect = "ipcc2019",
        leaching = lm,
        regime = "none"
      ),
      data = zero_d
    )
    testthat::expect_equal(out$n_input_full_t, 0)
    testthat::expect_equal(out$n_output_full_t, 0)
    testthat::expect_equal(out$n_balance_t, 0)
    testthat::expect_equal(out$surplus_t, 0)
    testthat::expect_equal(out$nh3_n_t, 0)
    testthat::expect_equal(out$n2o_direct_n_t, 0)
    testthat::expect_equal(out$no3_n_t, 0)
    testthat::expect_equal(out$denitrification_n_t, 0)
    testthat::expect_equal(out$retained_profile_n_t, 0)
    testthat::expect_equal(out$total_gwp_co2e_kg, 0)
    ratios <- c(
      out$surplus_share,
      out$nue_std,
      out$nue_residues,
      out$nue_som,
      out$nue_useful,
      out$nue_full
    )
    testthat::expect_true(all(is.na(ratios)))
    testthat::expect_false(any(is.nan(ratios)))
    if (lm == "meisinger_drainage") {
      testthat::expect_identical(
        out$method_leaching,
        "meisinger_drainage_no_input"
      )
    }
  }

  # Zero current-year input with positive initial_retained_pool cascades and
  # conserves the carried pool strictly.
  carry_d <- zero_d
  carry_d$initial_retained_pool <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    fert_type = "Synthetic",
    retained_profile_n_t = 10
  )
  out_carry <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    data = carry_d
  )
  testthat::expect_equal(out_carry$retained_carried_in_n_t, 10)
  testthat::expect_equal(
    out_carry$no3_n_t +
      out_carry$denitrification_n_t +
      out_carry$retained_profile_n_t,
    10,
    tolerance = 1e-12
  )
})

testthat::test_that("0-row inputs return empty schema-complete tibbles across methods and keys", {
  base_d <- .nb_inv_base_data(scale = 1, years = 2010L)
  empty_d <- lapply(base_d, \(tbl) tbl[0L, , drop = FALSE])

  for (lm in c(
    "ipcc_fracleach",
    "fracleach_surplus",
    "meisinger_drainage",
    "image_gnm"
  )) {
    d <- empty_d
    if (lm == "image_gnm") {
      d$n_balance_leaching_drivers <- .nb_inv_gnm_drivers(
        base_d$n_balance_leaching_drivers
      )[0L, , drop = FALSE]
    }
    out <- whep::build_nitrogen_balance(
      methods = list(
        nh3 = "ipcc",
        n2o = "ipcc2019",
        n2o_indirect = "ipcc2019",
        leaching = lm,
        regime = "none"
      ),
      data = d,
      som_seq_allocation = "mirror_unattributed"
    )
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_equal(nrow(out), 0L)
    testthat::expect_true(all(
      c(
        "lon",
        "lat",
        "polity_code",
        "item_cbs_code",
        "year",
        "n_input_full_t",
        "n_output_full_t",
        "n_balance_t",
        "surplus_t",
        "total_gwp_co2e_kg",
        "method_som_seq_allocation"
      ) %in%
        names(out)
    ))
  }

  # 0-row native polity_code balance preserves untouched initial_retained_pool
  pool_keep <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    fert_type = "Synthetic",
    retained_profile_n_t = 7.5
  )
  empty_pool_d <- empty_d
  empty_pool_d$initial_retained_pool <- pool_keep
  out_ep <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    data = empty_pool_d
  )
  testthat::expect_equal(nrow(out_ep), 0L)
  testthat::expect_equal(attr(out_ep, "retained_pool"), pool_keep)

  # 0-row polity resolution (without gridded ag_land_support)
  empty_pol <- list(
    n_inputs = dplyr::select(empty_d$n_inputs, -"lon", -"lat"),
    n_balance_drivers = dplyr::select(
      empty_d$n_balance_drivers,
      -"lon",
      -"lat"
    ),
    n_balance_leaching_drivers = dplyr::select(
      empty_d$n_balance_leaching_drivers,
      -"lon",
      -"lat"
    )
  )
  out_pol0 <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    resolution = "polity",
    data = empty_pol
  )
  testthat::expect_equal(nrow(out_pol0), 0L)
  testthat::expect_false(any(c("lon", "lat") %in% names(out_pol0)))

  # 0-row legacy area_code balance
  to_area0 <- function(tbl) {
    if ("polity_code" %in% names(tbl)) {
      tbl |>
        dplyr::mutate(area_code = integer()) |>
        dplyr::select(-"polity_code")
    } else {
      tbl
    }
  }
  empty_leg <- lapply(empty_d, to_area0)
  out_leg0 <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    data = empty_leg
  )
  testthat::expect_equal(nrow(out_leg0), 0L)
  testthat::expect_true("area_code" %in% names(out_leg0))
})

testthat::test_that("duplicate input rows aggregate identically without double counting", {
  base_d <- .nb_inv_base_data(scale = 1, years = 2010L)
  split_half <- function(tbl, col) {
    a <- dplyr::mutate(tbl, "{col}" := .data[[col]] * 0.4)
    b <- dplyr::mutate(tbl, "{col}" := .data[[col]] * 0.6)
    dplyr::bind_rows(a, b)
  }
  dup_d <- base_d
  dup_d$n_inputs <- split_half(base_d$n_inputs, "n_input_t")
  dup_d$ag_land_support <- split_half(base_d$ag_land_support, "area_ha")
  dup_d$carbon_balance <- split_half(base_d$carbon_balance, "area_ha")

  m <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "meisinger_drainage",
    regime = "none"
  )
  out_one <- whep::build_nitrogen_balance(
    methods = m,
    data = base_d,
    som_seq_allocation = "mirror_unattributed"
  )
  out_dup <- whep::build_nitrogen_balance(
    methods = m,
    data = dup_d,
    som_seq_allocation = "mirror_unattributed"
  )
  testthat::expect_equal(out_dup, out_one, tolerance = 1e-12)
})

testthat::test_that(".nb_cap_som is idempotent and .nb_ratio guards zero, negative, NA, and 0-length denominators", {
  df <- tibble::tribble(
    ~n_input_full_t, ~prod_n_t, ~used_residue_n_t, ~bedding_residue_n_t,
    ~burnt_residue_n_t, ~grazed_weeds_n_t, ~nh3_n_t, ~som_sequestration_n_t,
    10,              8,         0,                 0,
    0,               0,         0,                 5,
    10,              12,        0,                 0,
    0,               0,         0,                 5,
    20,              8,         0,                 0,
    0,               0,         0,                 5,
    10,              NA_real_,  0,                 0,
    0,               0,         0,                 5,
    10,              12,        0,                 0,
    0,               0,         0,                 NA_real_
  )
  pass1 <- whep:::.nb_indicators_pass1(df)
  cap1 <- whep:::.nb_cap_som(pass1)
  testthat::expect_equal(
    cap1$som_sequestration_n_t,
    c(2, 0, 5, 5, NA_real_)
  )
  # Applying pass1 + cap_som a second time is strictly idempotent
  pass1_again <- whep:::.nb_indicators_pass1(cap1)
  cap2 <- whep:::.nb_cap_som(pass1_again)
  testthat::expect_equal(cap2$som_sequestration_n_t, cap1$som_sequestration_n_t)
  testthat::expect_equal(pass1_again$n_balance_t[1:3], c(0, -2, 7))
  testthat::expect_equal(pass1_again$surplus_t[1:3], pass1$surplus_t[1:3])

  # .nb_ratio edge cases
  testthat::expect_equal(
    whep:::.nb_ratio(c(10, 10, 10, 10), c(5, 0, -2, NA_real_)),
    c(2, NA_real_, NA_real_, NA_real_)
  )
  testthat::expect_identical(
    whep:::.nb_ratio(numeric(), numeric()),
    numeric()
  )
})

testthat::test_that("argument, method, wind-source, grain, drainage, and C-density guards validate inputs", {
  # nh3_wind_source = "lpjml" with MANNER at polity resolution aborts
  testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = list(nh3 = "manner", nh3_wind_source = "lpjml"),
      resolution = "polity"
    ),
    class = "whep_error_nh3_wind_resolution"
  )

  # Invalid method values abort
  testthat::expect_error(whep:::.nb_methods(list(nh3_wind_source = "bogus")))
  testthat::expect_error(whep:::.nb_methods(list(uncovered_ratio = "bogus")))
  testthat::expect_error(whep:::.nb_methods(list(residue_anchor = "bogus")))
  testthat::expect_error(whep:::.nb_methods(list(
    leaching_initial_pool = "bogus"
  )))
  testthat::expect_error(
    whep::build_nitrogen_balance(som_seq_allocation = "bogus")
  )

  # nh3_wind_source = "lpjml" at grid resolution stamps method_windspeed on
  # both mixed volatile/non-volatile and 0-loss-row (BNF-only) balances
  drv_manner <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    fert_type = c("Synthetic", "Recycling"),
    moisture_regime = "wet",
    manner_fertiliser = "Urea",
    soil_ph = 7,
    rate_kg_ha = 100,
    rainfall_mm = 10,
    irrigated = FALSE,
    temp_c = 15,
    temp_c_annual_mean = 15,
    technique = "Broadcast",
    system = "arable",
    incorporation_delay_h = 24,
    species = "cattle"
  )
  ldrv_w <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    moisture_regime = "wet"
  )
  wind_tbl <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2010L,
    month = seq_len(12L),
    windspeed_ms = rep(3.0, 12L)
  )
  out_w <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "manner",
      nh3_wind_source = "lpjml",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    data = list(
      n_inputs = tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        item_cbs_code = 2511L,
        year = 2010L,
        fert_type = c("synthetic", "recycling"),
        n_input_t = c(40, 10)
      ),
      n_balance_drivers = drv_manner,
      n_balance_leaching_drivers = ldrv_w,
      wind = wind_tbl
    )
  )
  testthat::expect_true("method_windspeed" %in% names(out_w))
  testthat::expect_gt(out_w$nh3_n_t, 0)

  out_w_bnf <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "manner",
      nh3_wind_source = "lpjml",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    data = list(
      n_inputs = tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        polity_code = "ESP-1800-2025",
        item_cbs_code = 2511L,
        year = 2010L,
        fert_type = "bnf",
        n_input_t = 20
      ),
      n_balance_drivers = drv_manner[0L, , drop = FALSE],
      n_balance_leaching_drivers = ldrv_w
    )
  )
  testthat::expect_identical(out_w_bnf$method_windspeed, "lpjml_no_loss_row")
  testthat::expect_identical(
    out_w_bnf$method_soil_n2o,
    "ipcc2019_no_loss_row"
  )

  # .nb_validate_input_grain missing column and NA key guards
  testthat::expect_error(
    whep:::.nb_validate_input_grain(
      tibble::tibble(lon = 0.25, polity_code = "ESP-1800-2025"),
      "grid"
    )
  )
  testthat::expect_error(
    whep:::.nb_validate_input_grain(
      tibble::tibble(
        lon = 0.25,
        lat = NA_real_,
        polity_code = "ESP-1800-2025",
        item_cbs_code = 2511L,
        year = 2010L
      ),
      "grid"
    )
  )

  # .nb_attach_drainage length recycling and mismatch abort
  j3 <- tibble::tibble(id = seq_len(3L))
  testthat::expect_equal(
    whep:::.nb_attach_drainage(j3, list(drainage_mm = 250))$drainage_mm,
    rep(250, 3L)
  )
  testthat::expect_equal(
    nrow(whep:::.nb_attach_drainage(j3[0L, ], list(drainage_mm = 250))),
    0L
  )
  testthat::expect_error(
    whep:::.nb_attach_drainage(j3, list(drainage_mm = c(100, 200)))
  )

  # .nblp_density_c_input aborts when density is present without area_ha
  no_area <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    c_input_t = NA_real_,
    c_input_mgc_ha = 12,
    method_c_input = "nearest_grassland"
  )
  grp <- whep:::.nb_group_index(
    no_area,
    c("lon", "lat", "polity_code", "item_cbs_code", "year")
  )
  testthat::expect_error(
    whep:::.nblp_density_c_input(no_area, grp),
    class = "whep_n_balance_c_input"
  )
})

testthat::test_that("data.table inputs stay unmutated and return plain tibbles with no .internal.selfref", {
  base_d <- .nb_inv_base_data(scale = 1, years = 2010L)
  ag_dt <- data.table::as.data.table(base_d$ag_land_support)
  npp_dt <- data.table::as.data.table(base_d$npp_n_input)
  cb_dt <- data.table::as.data.table(base_d$carbon_balance)
  int_dt <- data.table::as.data.table(base_d$livestock_intake)

  ag_snap <- data.table::copy(ag_dt)
  npp_snap <- data.table::copy(npp_dt)
  cb_snap <- data.table::copy(cb_dt)
  int_snap <- data.table::copy(int_dt)

  d <- base_d
  d$ag_land_support <- ag_dt
  d$npp_n_input <- npp_dt
  d$carbon_balance <- cb_dt
  d$livestock_intake <- int_dt
  d$n_balance_leaching_drivers <- dplyr::bind_rows(
    base_d$n_balance_leaching_drivers,
    base_d$n_balance_leaching_drivers |>
      dplyr::distinct(
        .data$lon,
        .data$lat,
        .data$polity_code,
        .data$year,
        .keep_all = TRUE
      ) |>
      dplyr::mutate(item_cbs_code = NA_integer_)
  )

  out <- suppressMessages(whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    data = d,
    som_seq_allocation = "legacy_na"
  ))
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_false(inherits(out, "data.table"))
  testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(ag_dt, ag_snap)
  testthat::expect_identical(npp_dt, npp_snap)
  testthat::expect_identical(cb_dt, cb_snap)
  testthat::expect_identical(int_dt, int_snap)

  # .nb_group_index and .nb_sum_by leave non-empty data.table inputs unmutated
  g_dt <- data.table::data.table(
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    year = c(2010L, 2010L),
    val = c(3, 7)
  )
  g_snap <- data.table::copy(g_dt)
  grp <- whep:::.nb_group_index(g_dt, c("polity_code", "year"))
  summed <- whep:::.nb_sum_by(g_dt, "val", c("polity_code", "year"))
  testthat::expect_identical(g_dt, g_snap)
  testthat::expect_null(attr(grp$keys, ".internal.selfref", exact = TRUE))
  testthat::expect_null(attr(summed, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(summed$val, 10)
})

testthat::test_that("whep_restricted_tbl provenance propagates through mocked readers, slots, and join helpers", {
  rtag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  base_d <- .nb_inv_base_data(scale = 1, years = 2010L)
  m_fl <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "ipcc_fracleach",
    regime = "none"
  )

  # Every upstream data slot (even with data_access column absent, S3 mark only)
  # propagates restricted provenance to build_nitrogen_balance() output.
  for (slot in c(
    "n_inputs",
    "npp_n_input",
    "ag_land_support",
    "residue_destiny_input",
    "livestock_intake",
    "carbon_balance",
    "n_balance_drivers",
    "n_balance_leaching_drivers"
  )) {
    d <- base_d
    d[[slot]] <- whep::whep_carry_access(d[[slot]], rtag)
    out <- whep::build_nitrogen_balance(
      methods = m_fl,
      data = d,
      som_seq_allocation = "mirror_unattributed"
    )
    testthat::expect_identical(
      whep::whep_data_access(out),
      "restricted",
      info = slot
    )
    testthat::expect_error(
      whep::whep_assert_publishable(out),
      class = "whep_restricted_publish"
    )
  }

  # Mocked build_n_inputs() returning restricted table (data$n_inputs = NULL)
  r_inputs <- whep::whep_carry_access(base_d$n_inputs, rtag)
  d_no_in <- base_d
  d_no_in$n_inputs <- NULL
  out_mock_in <- testthat::with_mocked_bindings(
    whep::build_nitrogen_balance(
      methods = m_fl,
      data = d_no_in,
      som_seq_allocation = "mirror_unattributed"
    ),
    build_n_inputs = function(resolution, polity_validity, data) r_inputs,
    .package = "whep"
  )
  testthat::expect_identical(whep::whep_data_access(out_mock_in), "restricted")

  # Mocked build_n_loss_drivers() returning restricted driver table
  shares <- base_d$n_balance_leaching_drivers |>
    dplyr::select("lon", "lat", "polity_code", "item_cbs_code", "year") |>
    dplyr::mutate(irrigated_area_share = 0.25, irrigated_yield_share = 0.3)
  drv_split <- tidyr::crossing(
    base_d$n_balance_drivers,
    water_regime = c("rainfed", "irrigated")
  ) |>
    whep::whep_carry_access(rtag)
  ldrv_split <- tidyr::crossing(
    base_d$n_balance_leaching_drivers,
    water_regime = c("rainfed", "irrigated")
  )
  d_mock_drv <- list(
    n_inputs = base_d$n_inputs,
    regime_shares = shares,
    n_balance_leaching_drivers = ldrv_split
  )
  out_mock_drv <- testthat::with_mocked_bindings(
    whep::build_nitrogen_balance(
      methods = list(
        nh3 = "ipcc",
        n2o = "ipcc2019",
        n2o_indirect = "ipcc2019",
        leaching = "ipcc_fracleach",
        regime = "area_split"
      ),
      data = d_mock_drv
    ),
    build_n_loss_drivers = function(rows, data, methods) {
      list(
        n_balance_drivers = drv_split,
        n_balance_leaching_drivers = ldrv_split
      )
    },
    .package = "whep"
  )
  testthat::expect_identical(
    unique(out_mock_drv$method_drivers),
    "supplied|whep_built"
  )
  testthat::expect_identical(whep::whep_data_access(out_mock_drv), "restricted")

  # Helper-level restricted provenance propagation (LHS and RHS, fast and slow)
  pub_x <- tibble::tibble(k = c(1L, 2L), a = c(10, 20))
  pub_y <- tibble::tibble(k = c(2L, 3L), b = c(30, 40))
  res_x <- whep::whep_carry_access(pub_x, rtag)
  res_y <- whep::whep_carry_access(pub_y, rtag)
  res_y_dbl <- whep::whep_carry_access(
    tibble::tibble(k = c(2, 3), b = c(30, 40)),
    rtag
  )

  testthat::expect_identical(
    whep::whep_data_access(whep:::.nblp_nb_merge_term(res_x, pub_y, "k")),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nblp_nb_merge_term(pub_x, res_y, "k")),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nblp_nb_merge_term(pub_x, res_y_dbl, "k")),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nblp_left_join_m2o(res_x, pub_y, "k")),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nblp_left_join_m2o(pub_x, res_y, "k")),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nblp_left_join_m2o(pub_x, res_y_dbl, "k")),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nb_sum_by(res_x, "a", "k")),
    "restricted"
  )

  # Boundary-1 enter/exit polity round-trip preserves restricted provenance
  leg_r <- whep::whep_carry_access(
    tibble::tibble(year = 2010L, area_code = 203L, v = 1),
    rtag
  )
  ent_r <- whep:::.nb_enter_polity(leg_r)
  ex_r <- whep:::.nb_exit_polity(ent_r$data, ent_r)
  testthat::expect_identical(whep::whep_data_access(ent_r$data), "restricted")
  testthat::expect_identical(whep::whep_data_access(ex_r), "restricted")
})

testthat::test_that("Boundary-1 polity helpers, stamp helpers, and fert_type vocabulary bridge satisfy contracts", {
  # Legacy area_code round-trip preserves mapped, unmapped, and column position
  leg <- tibble::tibble(
    val = c(1, 2),
    area_code = c(203L, 99999L),
    year = c(2010L, 2010L)
  )
  ent <- whep:::.nb_enter_polity(leg)
  testthat::expect_true(ent$legacy)
  testthat::expect_identical(names(ent$data), c("val", "polity_code", "year"))
  testthat::expect_identical(ent$data$polity_code[[1L]], "ESP-1800-2025")
  ex <- whep:::.nb_exit_polity(ent$data, ent)
  testthat::expect_identical(ex, leg)

  # Native polity_code table is a no-op through exit_polity
  nat <- tibble::tibble(polity_code = "ESP-1800-2025", year = 2010L, val = 1)
  ent_nat <- whep:::.nb_enter_polity(nat)
  testthat::expect_false(ent_nat$legacy)
  testthat::expect_identical(whep:::.nb_exit_polity(ent_nat$data, ent_nat), nat)

  # .nb_merge_polity_maps deduplicates and handles all-NULL
  testthat::expect_null(whep:::.nb_merge_polity_maps(NULL, NULL))
  m1 <- tibble::tibble(
    year = 2010L,
    polity_code = "ESP-1800-2025",
    area_code = 203L
  )
  m2 <- tibble::tibble(
    year = c(2010L, 2011L),
    polity_code = c("ESP-1800-2025", "FRA-1945-2025"),
    area_code = c(203L, 68L)
  )
  merged <- whep:::.nb_merge_polity_maps(m1, NULL, m2)
  testthat::expect_equal(nrow(merged), 2L)

  # .nb_territory_to_polity handles empty, native, numeric area, and iso3c
  testthat::expect_identical(
    whep:::.nb_territory_to_polity(character(), integer()),
    character()
  )
  testthat::expect_identical(
    whep:::.nb_territory_to_polity(
      c("ESP-1800-2025", "203"),
      c(2010L, 2010L)
    ),
    rep("ESP-1800-2025", 2L)
  )
  testthat::expect_warning(
    iso_res <- whep:::.nb_territory_to_polity("ESP", 2010L),
    "deprecated"
  )
  testthat::expect_identical(iso_res, "ESP-1800-2025")

  # .nb_stamp_by_group covers 0 groups, all-NA, single value, drop_empty,
  # non-character input, and both <=30 bitmask and >30 fallback paths
  testthat::expect_identical(
    whep:::.nb_stamp_by_group(character(), integer(), 0L),
    character()
  )
  testthat::expect_identical(
    whep:::.nb_stamp_by_group(c(NA_character_, ""), c(1L, 2L), 2L),
    c(NA_character_, NA_character_)
  )
  testthat::expect_identical(
    whep:::.nb_stamp_by_group(c("", "a"), c(1L, 1L), 1L, drop_empty = FALSE),
    "|a"
  )
  testthat::expect_identical(
    whep:::.nb_stamp_by_group(c(2L, 1L, 2L), c(1L, 1L, 2L), 2L),
    c("1|2", "2")
  )

  # Vocabulary bridge: bnf and deposition excluded from N2O; all 9 mapped
  n2o_ft <- whep:::.nb_n2o_fert_types()
  testthat::expect_false(any(c("bnf", "deposition") %in% n2o_ft))
  testthat::expect_setequal(
    c(n2o_ft, "bnf", "deposition"),
    names(whep:::.nb_fert_type_map)
  )
  testthat::expect_false(anyNA(whep:::.nb_loss_fert_type(
    names(whep:::.nb_fert_type_map)
  )))

  # Single-polity single-year polity_validity = "keep"/"flag"/"drop"
  one_d <- list(
    n_inputs = tibble::tibble(
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      year = 2010L,
      fert_type = "synthetic",
      n_input_t = 25
    ),
    n_balance_drivers = tibble::tibble(
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      year = 2010L,
      fert_type = "Synthetic",
      moisture_regime = "wet"
    ),
    n_balance_leaching_drivers = tibble::tibble(
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      year = 2010L,
      moisture_regime = "wet"
    )
  )
  m_one <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "ipcc_fracleach",
    regime = "none"
  )
  out_keep <- whep::build_nitrogen_balance(
    methods = m_one,
    resolution = "polity",
    polity_validity = "keep",
    data = one_d
  )
  out_flag <- whep::build_nitrogen_balance(
    methods = m_one,
    resolution = "polity",
    polity_validity = "flag",
    data = one_d
  )
  out_drop <- whep::build_nitrogen_balance(
    methods = m_one,
    resolution = "polity",
    polity_validity = "drop",
    data = one_d
  )
  testthat::expect_equal(nrow(out_keep), 1L)
  testthat::expect_false("reporting_polity_out_of_span" %in% names(out_keep))
  testthat::expect_true("reporting_polity_out_of_span" %in% names(out_flag))
  testthat::expect_false(out_flag$reporting_polity_out_of_span)
  testthat::expect_equal(nrow(out_drop), 1L)
})

# Regression guards for #2181 mechanical bugs ---------------------------------

testthat::test_that("data.table inputs do not crash and never leak .internal.selfref", {
  base_d <- .nb_inv_base_data(scale = 1, years = 2010L)
  pool_tbl <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    fert_type = "Synthetic",
    retained_profile_n_t = 4
  )
  base_d$initial_retained_pool <- pool_tbl
  dt_d <- lapply(base_d, data.table::as.data.table)
  snaps <- lapply(dt_d, data.table::copy)

  m <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "meisinger_drainage",
    regime = "none"
  )
  ref <- whep::build_nitrogen_balance(
    methods = m,
    data = base_d,
    som_seq_allocation = "mirror_unattributed"
  )
  got <- whep::build_nitrogen_balance(
    methods = m,
    data = dt_d,
    som_seq_allocation = "mirror_unattributed"
  )
  testthat::expect_s3_class(got, "tbl_df")
  testthat::expect_false(inherits(got, "data.table"))
  testthat::expect_null(attr(got, ".internal.selfref", exact = TRUE))
  testthat::expect_null(
    attr(attr(got, "retained_pool"), ".internal.selfref", exact = TRUE)
  )
  testthat::expect_equal(got, ref, tolerance = 1e-12)
  for (nm in names(dt_d)) {
    testthat::expect_identical(dt_d[[nm]], snaps[[nm]], info = nm)
  }
})

testthat::test_that("internal n_balance helpers handle data.table inputs without .internal.selfref", {
  base_d <- .nb_inv_base_data(scale = 1, years = 2010L)
  key <- whep:::.nb_key("grid")
  cell_key <- setdiff(key, "item_cbs_code")
  ni_dt <- data.table::as.data.table(base_d$n_inputs)
  testthat::expect_no_error(whep:::.nb_validate_input_grain(ni_dt, "grid"))
  grp0 <- whep:::.nb_group_index(ni_dt[0L], key)
  testthat::expect_null(attr(grp0$keys, ".internal.selfref", exact = TRUE))

  x_dt <- data.table::as.data.table(whep:::.nb_inputs(base_d$n_inputs, key))
  x_dt$area_ha <- 25
  w_dt <- whep:::.nbs_allocation_weights(x_dt, list(), key, "cropland_area")
  testthat::expect_null(attr(w_dt, ".internal.selfref", exact = TRUE))

  seq_dt <- data.table::data.table(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    som_sequestration_n_t = 5
  )
  sp <- whep:::.nblp_nbs_spread(
    seq_dt,
    data.table::as.data.table(w_dt),
    key,
    cell_key
  )
  testthat::expect_null(attr(sp$allocated, ".internal.selfref", exact = TRUE))

  t_dt <- data.table::data.table(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    extra_v = 3
  )
  merged <- whep:::.nblp_nb_merge_term(x_dt, t_dt, key)
  testthat::expect_null(attr(merged, ".internal.selfref", exact = TRUE))
  joined <- whep:::.nblp_left_join_m2o(x_dt, t_dt, key)
  testthat::expect_null(attr(joined, ".internal.selfref", exact = TRUE))

  loss_dt <- data.table::data.table(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    nh3_n_t = 1,
    n2o_direct_n_t = 0.1,
    n2o_indirect_nh3_n_t = 0.01,
    method_nh3 = "ipcc",
    method_soil_n2o = "ipcc2019",
    method_n2o_indirect_nh3 = "ipcc2019"
  )
  att <- whep:::.nblp_nb_attach_losses(
    x_dt,
    loss_dt,
    key,
    "ipcc",
    list(soil = "ipcc2019_no_loss_row", indirect = "ipcc2019_no_loss_row"),
    FALSE
  )
  testthat::expect_null(attr(att, ".internal.selfref", exact = TRUE))

  cn_dt <- data.table::data.table(
    lon = c(0.25, 0.75),
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_full_nosom_t = c(10, 5),
    c_input_t = c(100, NA_real_),
    method_c_input = c("soil_carbon_inputs", "no_carbon_input")
  )
  cn_out <- whep:::.nb_derive_cn_input(cn_dt, key)
  testthat::expect_null(attr(cn_out, ".internal.selfref", exact = TRUE))
  testthat::expect_equal(cn_out$cn_input, c(10, 10))

  pol_dt <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    year = 2010L,
    v = 1
  )
  tail_out <- whep:::.balance_polity_tail(pol_dt, NULL)
  testthat::expect_null(attr(tail_out, ".internal.selfref", exact = TRUE))
  ent_dt <- whep:::.nb_enter_polity(pol_dt)
  testthat::expect_null(attr(ent_dt$data, ".internal.selfref", exact = TRUE))
  tot_out <- whep:::.nb_input_totals(x_dt)
  testthat::expect_null(attr(tot_out, ".internal.selfref", exact = TRUE))
  gw_out <- whep:::.nb_add_grazed_weeds(x_dt, list(), key)
  testthat::expect_null(attr(gw_out, ".internal.selfref", exact = TRUE))
  som_out <- whep:::.nb_add_som_sequestration(x_dt, list(), key)
  testthat::expect_null(attr(som_out, ".internal.selfref", exact = TRUE))
  som_m <- whep:::.nbs_allocate_som_seq(x_dt, list(), key)
  testthat::expect_null(attr(som_m, ".internal.selfref", exact = TRUE))

  leg_pool_dt <- data.table::data.table(
    lon = 0.25,
    lat = 40.25,
    area_code = 203L,
    item_cbs_code = 2511L,
    fert_type = "Synthetic",
    retained_profile_n_t = 3
  )
  ent_pool <- whep:::.nb_enter_initial_pool(leg_pool_dt, 2010L, NULL)
  testthat::expect_null(attr(ent_pool$pool, ".internal.selfref", exact = TRUE))
  ex_pool <- whep:::.nb_exit_retained_pool(
    data.table::as.data.table(ent_pool$pool),
    list(legacy = TRUE, map = ent_pool$map)
  )
  testthat::expect_null(attr(ex_pool, ".internal.selfref", exact = TRUE))
})

testthat::test_that("retained_pool and internal helpers propagate whep_restricted_tbl provenance", {
  rtag <- structure(tibble::tibble(a = 1), whep_access = "restricted")
  key <- whep:::.nb_key("grid")
  cell_key <- setdiff(key, "item_cbs_code")
  base_d <- .nb_inv_base_data(scale = 1, years = 2010L)

  # Bug 3: attr(out, "retained_pool") carries restricted provenance
  d_res <- base_d
  d_res$n_inputs <- whep::whep_carry_access(base_d$n_inputs, rtag)
  out_res <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "ipcc",
      n2o = "ipcc2019",
      n2o_indirect = "ipcc2019",
      leaching = "meisinger_drainage",
      regime = "none"
    ),
    data = d_res,
    som_seq_allocation = "mirror_unattributed"
  )
  pool_res <- attr(out_res, "retained_pool")
  testthat::expect_identical(whep::whep_data_access(pool_res), "restricted")
  testthat::expect_error(
    whep::whep_assert_publishable(pool_res),
    class = "whep_restricted_publish"
  )

  # Bug 4: internal helpers preserve restricted provenance
  r_ni <- d_res$n_inputs
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nb_inputs(r_ni, key)),
    "restricted"
  )
  grp <- whep:::.nb_group_index(r_ni, key)
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nb_pivot_inputs(r_ni, grp)),
    "restricted"
  )
  pub_x <- whep:::.nb_inputs(base_d$n_inputs, key)
  r_sup <- whep::whep_carry_access(base_d$ag_land_support, rtag)
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nb_add_prod_n(
      pub_x,
      list(npp_n_input = base_d$npp_n_input, ag_land_support = r_sup),
      key
    )),
    "restricted"
  )
  r_dest0 <- whep::whep_carry_access(
    base_d$residue_destiny_input[0L, , drop = FALSE],
    rtag
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nb_residue_destiny_n(
      list(residue_destiny_input = r_dest0),
      key
    )),
    "restricted"
  )
  r_cb <- whep::whep_carry_access(base_d$carbon_balance, rtag)
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbs_allocate_som_seq(
      whep::whep_carry_access(pub_x, rtag),
      list(),
      key
    )),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nbs_allocate_som_seq(
      pub_x,
      list(carbon_balance = r_cb, ag_land_support = base_d$ag_land_support),
      key
    )),
    "restricted"
  )
  r_seq <- whep::whep_carry_access(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      year = 2010L,
      som_sequestration_n_t = 5
    ),
    rtag
  )
  pub_w <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    area_ha = 25
  )
  testthat::expect_identical(
    whep::whep_data_access(
      whep:::.nblp_nbs_spread(r_seq, pub_w, key, cell_key)$allocated
    ),
    "restricted"
  )
  r_loss <- whep::whep_carry_access(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      year = 2010L,
      nh3_n_t = 1,
      n2o_direct_n_t = 0.1,
      n2o_indirect_nh3_n_t = 0.01,
      method_soil_n2o = "ipcc2019",
      method_n2o_indirect_nh3 = "ipcc2019"
    ),
    rtag
  )
  sum_loss <- whep:::.nb_summarise_losses(r_loss, key, "ipcc")
  testthat::expect_identical(whep::whep_data_access(sum_loss), "restricted")
  att_loss <- whep:::.nblp_nb_attach_losses(
    pub_x,
    sum_loss,
    key,
    "ipcc",
    list(soil = "ipcc2019_no_loss_row", indirect = "ipcc2019_no_loss_row"),
    FALSE
  )
  testthat::expect_identical(whep::whep_data_access(att_loss), "restricted")

  r_exc <- whep::whep_carry_access(
    tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      polity_code = "ESP-1800-2025",
      item_cbs_code = 3000L,
      year = 2010L,
      fert_type = "excreta",
      n_input_t = 10,
      excreta_cpp_share = 0.7,
      method_excreta_species = "engine_livestock_category"
    ),
    rtag
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nb_pool_loss_rows(r_exc, key)),
    "restricted"
  )
  testthat::expect_identical(
    whep::whep_data_access(whep:::.nb_pool_loss_rows(r_exc[0L, ], key)),
    "restricted"
  )
})

testthat::test_that("legacy polity transitions, 0-row initial pools, and Boundary-1 edge cases hold", {
  # Bug 5: legacy area_code = 79L across 1970 -> 1995 emits unique retained_pool
  mk <- function(yrs) {
    b <- tibble::tibble(
      lon = 10.25,
      lat = 50.25,
      area_code = 79L,
      item_cbs_code = 2511L,
      year = yrs
    )
    list(
      n_inputs = dplyr::mutate(b, fert_type = "synthetic", n_input_t = 50),
      n_balance_drivers = dplyr::mutate(
        b,
        fert_type = "Synthetic",
        moisture_regime = "wet"
      ),
      n_balance_leaching_drivers = dplyr::mutate(
        b,
        moisture_regime = "wet",
        climate = "ATL",
        irrig_cat = "Rainfed",
        land_use = "Cropland",
        cn_input = 15,
        tillage = "Tillage",
        som_share = 0.03,
        root_depth_cm = 100,
        soil_porosity = 0.45,
        drainage_mm = 400
      )
    )
  }
  m <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "meisinger_drainage",
    regime = "none"
  )
  multi <- whep::build_nitrogen_balance(methods = m, data = mk(c(1970L, 1995L)))
  pool_m <- attr(multi, "retained_pool")
  testthat::expect_equal(nrow(pool_m), 1L)
  testthat::expect_identical(pool_m$area_code, 79L)
  d96 <- mk(1996L)
  d96$initial_retained_pool <- pool_m
  out96 <- whep::build_nitrogen_balance(methods = m, data = d96)
  testthat::expect_equal(
    out96$no3_n_t + out96$denitrification_n_t + out96$retained_profile_n_t,
    out96$surplus_t + out96$retained_carried_in_n_t,
    tolerance = 1e-12
  )
})

testthat::test_that(".nb_enter_initial_pool and Boundary-1 helpers handle transitions, 0-row inputs, and NULL maps", {
  # Bug 6a: non-ascending years bind initial_retained_pool to earliest year
  ni_rev <- tibble::tibble(
    lon = 10.25,
    lat = 50.25,
    area_code = 79L,
    item_cbs_code = 2511L,
    year = c(1995L, 1970L),
    fert_type = "synthetic",
    n_input_t = c(50, 50)
  )
  init_p <- tibble::tibble(
    lon = 10.25,
    lat = 50.25,
    area_code = 79L,
    item_cbs_code = 2511L,
    fert_type = "Synthetic",
    retained_profile_n_t = 10
  )
  ent_rev <- whep:::.nb_enter_balance_data(
    ni_rev,
    list(initial_retained_pool = init_p)
  )
  testthat::expect_identical(
    ent_rev$data$initial_retained_pool$polity_code,
    "DEU-1949-1990"
  )

  # Bug 6b: 0-row legacy n_inputs preserves untouched initial_retained_pool
  m <- list(
    nh3 = "ipcc",
    n2o = "ipcc2019",
    n2o_indirect = "ipcc2019",
    leaching = "meisinger_drainage",
    regime = "none"
  )
  b0 <- tibble::tibble(
    lon = double(),
    lat = double(),
    area_code = integer(),
    item_cbs_code = integer(),
    year = integer()
  )
  d0 <- list(
    n_inputs = dplyr::mutate(b0, fert_type = character(), n_input_t = double()),
    n_balance_drivers = dplyr::mutate(
      b0,
      fert_type = character(),
      moisture_regime = character()
    ),
    n_balance_leaching_drivers = dplyr::mutate(
      b0,
      moisture_regime = character(),
      climate = character(),
      irrig_cat = character(),
      land_use = character(),
      cn_input = double(),
      tillage = character(),
      som_share = double(),
      root_depth_cm = double(),
      soil_porosity = double(),
      drainage_mm = double()
    ),
    initial_retained_pool = tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      area_code = 203L,
      item_cbs_code = 2511L,
      fert_type = "Synthetic",
      retained_profile_n_t = 8
    )
  )
  out0 <- whep::build_nitrogen_balance(methods = m, data = d0)
  testthat::expect_identical(attr(out0, "retained_pool")$area_code, 203L)

  # Bug 6c: all-NA year does not emit min(NA) / Inf warnings
  ni_na_yr <- dplyr::mutate(ni_rev[1L, ], year = NA_integer_)
  testthat::expect_no_warning(whep:::.nb_enter_balance_data(
    ni_na_yr,
    list(initial_retained_pool = init_p)
  ))

  # Bug 7: .nb_enter_polity() does not leak sentinel when polity_code exists
  both_cols <- tibble::tibble(
    year = 2010L,
    polity_code = NA_character_,
    area_code = 99999L,
    val = 1
  )
  ent_both <- whep:::.nb_enter_polity(both_cols)
  testthat::expect_false(ent_both$legacy)
  testthat::expect_true(is.na(ent_both$data$polity_code))
  testthat::expect_true(is.na(
    whep:::.nb_exit_polity(ent_both$data, ent_both)$polity_code
  ))

  # Bug 8: .nb_exit_polity() handles legacy = TRUE with map = NULL
  ex_null <- whep:::.nb_exit_polity(
    tibble::tibble(polity_code = "ESP-1800-2025", year = 2010L, val = 1),
    list(legacy = TRUE, map = NULL)
  )
  testthat::expect_identical(ex_null$area_code, NA_integer_)
  testthat::expect_identical(names(ex_null), c("area_code", "year", "val"))
  ex_null0 <- whep:::.nb_exit_polity(
    tibble::tibble(polity_code = character(), year = integer(), val = double()),
    list(legacy = TRUE, map = NULL)
  )
  testthat::expect_identical(ex_null0$area_code, integer())
})

testthat::test_that("C:N derivation, legacy zeroed diagnostic, joins, and excreta pooling handle NA and type edge cases", {
  key <- whep:::.nb_key("grid")

  # Bug 9a: missing method_c_input column
  no_mc_na <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_full_nosom_t = 0,
    c_input_t = NA_real_
  )
  out_9a1 <- whep:::.nb_derive_cn_input(no_mc_na, key)
  testthat::expect_true(is.na(out_9a1$cn_input))
  testthat::expect_true(is.na(out_9a1$method_c_input))

  no_mc_val <- dplyr::mutate(
    no_mc_na,
    n_input_full_nosom_t = 10,
    c_input_t = 50
  )
  out_9a2 <- testthat::expect_no_warning(
    whep:::.nb_derive_cn_input(no_mc_val, key)
  )
  testthat::expect_equal(out_9a2$cn_input, 5)
  testthat::expect_identical(out_9a2$method_c_input, "item_level_cn")

  no_mc_dens <- dplyr::mutate(
    no_mc_na,
    area_ha = 10,
    n_input_full_nosom_t = 5,
    c_input_mgc_ha = 3
  )
  out_9a3 <- whep:::.nb_derive_cn_input(no_mc_dens, key)
  testthat::expect_equal(out_9a3$cn_input, 6)
  testthat::expect_identical(out_9a3$method_c_input, "item_level_cn")

  # Bug 9b & 9c: NA area_ha on density row and NA method_c_input on fallback
  dens_na_ha <- tibble::tibble(
    lon = c(0.25, 0.75, 1.25),
    lat = 50.25,
    polity_code = c("ESP-1800-2025", "ESP-1800-2025", "FRA-1945-2025"),
    item_cbs_code = 3000L,
    year = 2010L,
    area_ha = c(10, NA_real_, 10),
    n_input_full_nosom_t = c(10, 5, 4),
    c_input_t = c(100, NA_real_, NA_real_),
    c_input_mgc_ha = c(NA_real_, 3, NA_real_),
    method_c_input = c("soil_carbon_inputs", "nearest_grassland", NA_character_)
  )
  out_9bc <- whep:::.nb_derive_cn_input(dens_na_ha, key)
  testthat::expect_equal(out_9bc$cn_input, c(10, 10, 10))
  testthat::expect_identical(
    out_9bc$method_c_input[[2L]],
    "nearest_grassland;no_area;polity_item_cn"
  )
  testthat::expect_identical(out_9bc$method_c_input[[3L]], "global_item_cn")
  testthat::expect_false(any(grepl("^NA;", out_9bc$method_c_input)))

  # Bug 9d: NA n_input_full_nosom_t does not crash
  na_n <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_full_nosom_t = NA_real_,
    c_input_t = NA_real_,
    method_c_input = "soil_carbon_inputs"
  )
  out_9d <- whep:::.nb_derive_cn_input(na_n, key)
  testthat::expect_true(is.na(out_9d$cn_input))
})

testthat::test_that(".nbs_inform_legacy_zeroed, .nblp joins, and excreta pooling handle NA and type edge cases", {
  # Bug 10: .nbs_inform_legacy_zeroed() handles NA and NaN
  b_na <- tibble::tibble(
    item_cbs_code = c(NA_integer_, NA_integer_),
    n_input_full_t = c(NA_real_, NaN),
    som_sequestration_n_t = c(5, NA_real_)
  )
  a_na <- tibble::tibble(
    item_cbs_code = c(NA_integer_, NA_integer_),
    n_input_full_t = c(NA_real_, NaN),
    som_sequestration_n_t = c(0, 0)
  )
  testthat::expect_no_error(
    whep:::.nbs_inform_legacy_zeroed(b_na, a_na, "legacy_na")
  )

  # Bug 11: .nblp_left_join_m2o() enforces many-to-one with key-only y
  jx <- tibble::tibble(k = c(1L, 2L), v = c(10, 20))
  jy <- tibble::tibble(k = c(1L, 1L, 2L))
  testthat::expect_error(
    whep:::.nblp_left_join_m2o(jx, jy, "k"),
    class = "dplyr_error_join_relationship_many_to_one"
  )

  # Bug 12: .nblp_nb_merge_term() compares S3 ptypes, not typeof()
  fx <- tibble::tibble(k = factor(c("a", "b")), v1 = c(1, 2))
  fy_lvl <- tibble::tibble(k = factor(c("b", "c")), v2 = c(20, 30))
  m_fac <- whep:::.nblp_nb_merge_term(fx, fy_lvl, "k")
  testthat::expect_equal(nrow(m_fac), 3L)
  testthat::expect_setequal(as.character(m_fac$k), c("a", "b", "c"))
  testthat::expect_error(
    whep:::.nblp_nb_merge_term(
      fx,
      tibble::tibble(k = c(1L, 3L), v2 = c(10, 30)),
      "k"
    ),
    class = "dplyr_error_join_incompatible_type"
  )
  testthat::expect_error(
    whep:::.nblp_nb_merge_term(
      tibble::tibble(k = as.Date("2010-01-01"), v1 = 1),
      tibble::tibble(k = 14610, v2 = 2),
      "k"
    ),
    class = "dplyr_error_join_incompatible_type"
  )

  # Bug 13: .nb_excreta_method_by_group() agrees with share on NA method rows
  pkey <- whep:::.nb_key("polity")
  trig_a <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 3000L,
    year = 2010L,
    fert_type = "excreta",
    n_input_t = c(10, 5),
    excreta_cpp_share = c(0.8, NA_real_),
    method_excreta_species = c("engine_livestock_category", NA_character_)
  )
  res_a <- whep:::.nb_pool_loss_rows(trig_a, pkey)
  testthat::expect_true(is.na(res_a$excreta_cpp_share))
  testthat::expect_true(is.na(res_a$method_excreta_species))

  trig_b <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 3000L,
    year = 2010L,
    fert_type = "excreta",
    n_input_t = c(0, 10),
    excreta_cpp_share = c(NA_real_, 0.8),
    method_excreta_species = c("engine_livestock_category", NA_character_)
  )
  res_b <- whep:::.nb_pool_loss_rows(trig_b, pkey)
  testthat::expect_equal(res_b$n_input_t, 10)
  testthat::expect_equal(res_b$excreta_cpp_share, 0.8)
  testthat::expect_true(is.na(res_b$method_excreta_species))
})

testthat::test_that("input validation, territory, grazed weeds, spread, driver rows, negative fluxes, area_ha, and example invariants hold", {
  key <- whep:::.nb_key("grid")
  pkey <- whep:::.nb_key("polity")
  cell_key <- setdiff(key, "item_cbs_code")

  # Bug 14: unknown / NA / empty / key-colliding fert_type abort loudly
  for (bad_ft in list("Synthetic", "typo", NA_character_, "", "year")) {
    bad_ni <- tibble::tibble(
      polity_code = "ESP-1800-2025",
      item_cbs_code = 2511L,
      year = 2010L,
      fert_type = bad_ft,
      n_input_t = 100
    )
    testthat::expect_error(
      whep:::.nb_inputs(bad_ni, pkey),
      class = "whep_n_balance_fert_type"
    )
  }
})

testthat::test_that(".nb_methods, territory, grazed weeds, spread, and driver rows enforce edge invariants", {
  key <- whep:::.nb_key("grid")
  pkey <- whep:::.nb_key("polity")
  cell_key <- setdiff(key, "item_cbs_code")

  # Bug 15: .nb_methods() rejects unnamed, duplicate-named, and atomic inputs
  testthat::expect_error(
    whep:::.nb_methods(list("ipcc")),
    class = "whep_n_balance_methods"
  )
  testthat::expect_error(
    whep:::.nb_methods(list(nh3 = "ipcc", "aguilera")),
    class = "whep_n_balance_methods"
  )
  testthat::expect_error(
    whep:::.nb_methods("ipcc"),
    class = "whep_n_balance_methods"
  )
  testthat::expect_error(
    whep:::.nb_methods(list(nh3 = "ipcc", nh3 = "manner")),
    class = "whep_n_balance_methods"
  )
  testthat::expect_identical(whep:::.nb_methods(NULL)$nh3, "manner")

  # Bug 16: .nb_territory_to_polity() handles padded iso3c and unmapped area
  testthat::expect_warning(
    padded <- whep:::.nb_territory_to_polity(" ESP ", 2010L),
    "deprecated"
  )
  testthat::expect_identical(padded, "ESP-1800-2025")
  testthat::expect_identical(
    whep:::.nb_territory_to_polity("99999", 2010L),
    ".whep_unmapped_area_99999"
  )

  # Bug 17: .nb_add_grazed_weeds() works without sub_territory at polity res
  xp <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item_cbs_code = 3000L,
    year = 2010L,
    n_input_full_t = 10
  )
  int_no_sub <- tibble::tibble(
    year = 2010L,
    territory = "ESP-1800-2025",
    feed_quality = "grass",
    intake_dm_t = 100
  )
  gw_pol <- whep:::.nb_add_grazed_weeds(
    xp,
    list(livestock_intake = int_no_sub),
    pkey
  )
  testthat::expect_gt(gw_pol$grazed_weeds_n_t, 0)
  xg <- dplyr::mutate(xp, lon = 0.25, lat = 40.25)
  testthat::expect_error(
    whep:::.nb_add_grazed_weeds(xg, list(livestock_intake = int_no_sub), key),
    "sub_territory"
  )

  # Bug 18: .nblp_nbs_spread() treats zero-area cells as unmatched (no NaN)
  seq_n <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    year = 2010L,
    som_sequestration_n_t = 5
  )
  w_zero <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    area_ha = 0
  )
  sp_z <- whep:::.nblp_nbs_spread(seq_n, w_zero, key, cell_key)
  testthat::expect_equal(nrow(sp_z$allocated), 0L)
  testthat::expect_identical(sp_z$unmatched_idx, 1L)

  # Bug 19: .nb_driver_rows() matches .nb_inputs() on duplicate with NA
  ni_dup_na <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    fert_type = c("synthetic", "synthetic"),
    n_input_t = c(10, NA_real_)
  )
  dr <- whep:::.nb_driver_rows(list(
    key = key,
    n_inputs = ni_dup_na,
    x = whep:::.nb_inputs(ni_dup_na, key)
  ))
  testthat::expect_equal(dr$n_input_t, c(10, 10))
})

testthat::test_that("negative fluxes, area_ha consistency, and example conservation invariants hold", {
  key <- whep:::.nb_key("grid")

  # Bug 20: negative n_input_t aborts; NA active part in later year -> 0 surp
  ni_neg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    fert_type = c("synthetic", "manure_solid"),
    n_input_t = c(100, -20)
  )
  testthat::expect_error(
    whep:::.nb_inputs(ni_neg, key),
    class = "whep_n_balance_negative_input"
  )
  types <- whep:::.nb_fert_type_map[
    names(whep:::.nb_fert_type_map) != "recycling"
  ]
  stay <- setdiff(key, "year")
  j_na <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = c(2010L, 2011L),
    bnf = c(0, 0),
    manure_solid = c(0, 0),
    manure_liquid = c(0, 0),
    excreta = c(0, 0),
    deposition = c(0, 0),
    human = c(0, 0),
    som_mineralization = c(0, 0),
    synthetic = c(50, NA_real_),
    n_input_full_t = c(50, 10),
    n_surplus_t = c(20, 5)
  )
  parts_na <- whep:::.nblp_meisinger_parts_tbl(j_na, key, stay, types, NULL)
  testthat::expect_equal(parts_na$n_surplus_t, c(20, 0))
  j_neg <- dplyr::mutate(j_na, manure_solid = c(-5, 0))
  testthat::expect_error(
    whep:::.nblp_meisinger_parts_tbl(j_neg, key, stay, types, NULL),
    class = "whep_n_balance_negative_input"
  )

  # Bug 21: negative carbon_balance area_ha aborts under both modes
  cb_neg <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    land_use = "Cropland",
    year = 2010L,
    area_ha = -10,
    son_change_kgn_ha = -5
  )
  x_one <- tibble::tibble(
    lon = 0.25,
    lat = 50.25,
    polity_code = "ESP-1800-2025",
    item_cbs_code = 2511L,
    year = 2010L,
    n_input_full_t = 50
  )
  testthat::expect_error(
    whep:::.nb_add_som_sequestration(
      x_one,
      list(carbon_balance = cb_neg),
      key,
      "legacy_na"
    ),
    class = "whep_n_balance_negative_area"
  )
  testthat::expect_error(
    whep:::.nb_add_som_sequestration(
      x_one,
      list(carbon_balance = cb_neg),
      key,
      "mirror_unattributed"
    ),
    class = "whep_n_balance_negative_area"
  )

  # Bug 22: .nb_outputs() keeps area_ha consistent with/without downstream term
  cb_pos <- dplyr::mutate(cb_neg, area_ha = 25, son_change_kgn_ha = 0)
  out_no_cb <- whep:::.nb_outputs(x_one, list(), key)
  out_with_cb <- whep:::.nb_outputs(x_one, list(carbon_balance = cb_pos), key)
  testthat::expect_identical(out_no_cb$area_ha, 0)
  testthat::expect_identical(out_with_cb$area_ha, c(0, 0))

  # Bug 23: example fixture satisfies Meisinger leaching mass conservation
  ex <- whep::build_nitrogen_balance(example = TRUE)
  testthat::expect_equal(
    ex$no3_n_t + ex$denitrification_n_t + ex$retained_profile_n_t,
    ex$surplus_t + ex$retained_carried_in_n_t,
    tolerance = 1e-12
  )
  .nb_inv_assert_identities(ex, "meisinger_drainage")
})
