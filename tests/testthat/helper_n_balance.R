# Shared, build-once fixtures for test_n_balance.R, test_n_balance_inputs.R,
# test_n_boundary_exceedance.R and test_build_sjos_nitrogen.R (#1349). Keys
# carry a per-file prefix ("nb_", "nbi_", "nbx_", "sjos_").
#
# Many tests in those files build the SAME balance from the SAME fixture
# inputs and then check one property of it. Building it once per run and
# letting each test read the shared result keeps every check while paying
# for the build once. A test that needs a different input still calls the
# builder itself; only an unchanged default build goes through the memo.
#
# Two rules keep the sharing honest:
#   * Memoise only builds made outside any `local_mocked_bindings()`, so a
#     mocked result can never be cached and served to a later test.
#   * The cached values are tibbles and lists of tibbles, which R copies on
#     modify, so one test editing its copy cannot leak into another. Each
#     file's last test asserts the cache was not edited in place: either by
#     rebuilding its fixtures (`expect_n_fixtures_untouched()`) or by
#     comparing their hashes at build time (`expect_n_fixtures_unchanged()`).
#     Both catch any by-reference mutation.

.n_fixture_cache <- new.env(parent = emptyenv())
.n_fixture_builds <- new.env(parent = emptyenv())

.n_fixture_hashes <- new.env(parent = emptyenv())

memo_n_fixture <- function(key, build) {
  if (!exists(key, envir = .n_fixture_cache, inherits = FALSE)) {
    value <- build()
    assign(key, value, envir = .n_fixture_cache)
    assign(key, build, envir = .n_fixture_builds)
    assign(key, rlang::hash(value), envir = .n_fixture_hashes)
  }
  get(key, envir = .n_fixture_cache, inherits = FALSE)
}

# The cheaper guard: asserts every fixture memoised under `prefix` still
# hashes to what it hashed to when it was built, so no test edited the shared
# value in place (a copy-on-modify edit leaves the cached value untouched; a
# data.table `:=` does not). It does not rebuild, so it costs a hash instead
# of a second build per fixture.
expect_n_fixtures_unchanged <- function(prefix) {
  keys <- ls(.n_fixture_cache, all.names = TRUE)
  keys <- keys[startsWith(keys, prefix)]
  testthat::expect_gt(length(keys), 0L)
  for (key in keys) {
    testthat::expect_identical(
      rlang::hash(get(key, envir = .n_fixture_cache, inherits = FALSE)),
      get(key, envir = .n_fixture_hashes, inherits = FALSE),
      label = paste("hash of cached fixture", key)
    )
  }
}

# Rebuilds every fixture memoised under `prefix` and asserts the cached copy
# is still identical to a fresh build: nothing a test did to its copy reached
# the shared value. Also asserts the memo was really used, so the check is
# not vacuous.
expect_n_fixtures_untouched <- function(prefix) {
  keys <- ls(.n_fixture_cache, all.names = TRUE)
  keys <- keys[startsWith(keys, prefix)]
  testthat::expect_gt(length(keys), 0L)
  for (key in keys) {
    fresh <- suppressMessages(
      get(key, envir = .n_fixture_builds, inherits = FALSE)()
    )
    testthat::expect_identical(
      get(key, envir = .n_fixture_cache, inherits = FALSE),
      fresh,
      label = paste("cached fixture", key)
    )
  }
}

# Shared minimal fixture tables for test_n_balance.R and
# test_n_balance_inputs.R (#1678).

nb_fixture_bnf_input <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~area_code, ~year, ~item_prod_code, ~crop_npp_n_t,
    ~product_n_t, ~weed_npp_n_t, ~land_use, ~legumes_seeded,
    ~seeded_cover_crop_share, ~area_ha,
    0.25, 50.25, 10L,        2010L, "176",           10,
    5,            4,             "Cropland", 0,
    0,                        40
  )
}

nb_fixture_npp_input <- function(area_ha = NULL) {
  out <- tibble::tribble(
    ~lon, ~lat,  ~area_code, ~year, ~item_prod_code, ~item_cbs_code,
    ~product_dm_t, ~residue_dm_t, ~root_dm_t,
    0.25, 50.25, 10L,        2010L, "15",            2511L,
    87.9,          135.75,        30
  )
  if (!is.null(area_ha)) {
    out <- dplyr::mutate(out, area_ha = area_ha, .after = "item_cbs_code")
  }
  out
}

nb_fixture_livestock_intake <- function() {
  tibble::tribble(
    ~year, ~territory, ~sub_territory, ~livestock_category, ~item_cbs_code,
    ~feed_quality,  ~intake_dm_t,
    2010L, "10",       "0.25_50.25",   "Cattle_milk",       2513L,
    "high_quality", 200,
    2010L, "10",       "0.25_50.25",   "Cattle_milk",       NA,
    "grass",        600
  )
}

# `crop` defaults to the canonical `as.character(item_prod_code)` key ("44" =
# Barley, item_cbs_code 2513); `test_n_balance.R` passes "barley" to keep its
# historical fixture unchanged.
nb_fixture_gridded <- function(crop = "44") {
  list(
    crops = tibble::tribble(
      ~year, ~territory, ~sub_territory, ~crop, ~manure_n_receptivity,
      ~crop_n_cap,
      2010L, "10",       "0.25_50.25",   crop,  6,
      200
    ),
    grass = tibble::tribble(
      ~year, ~territory, ~sub_territory, ~grass_n_cap,
      2010L, "10",       "0.25_50.25",   50
    )
  )
}

nb_fixture_nhx <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~year, ~value_g,
    0.25, 50.25, 2010L, 2000000000
  )
}

nb_fixture_noy <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~year, ~value_g,
    0.25, 50.25, 2010L, 1000000000
  )
}

nb_fixture_urban_population <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~year, ~urban_pop,
    0.25, 50.25, 2010L, 30898536
  )
}

nb_fixture_cropland_ha <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~area_code, ~year, ~cropland_ha,
    0.25, 50.25, 10L,        2010L, 1000
  )
}

nb_fixture_cell_polity <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 50.25, 10L,        1,            3000
  )
}

nb_fixture_fertilizer <- function() {
  tibble::tribble(
    ~Year, ~`Area Code`, ~Element,           ~Item,                         ~Value,
    2010L, 10L,          "Agricultural Use", "Nutrient nitrogen N (total)", 100
  )
}

nb_fixture_type_cropland <- function() {
  tibble::tribble(
    ~lon, ~lat,  ~year, ~luh2_type, ~type_ha,
    0.25, 50.25, 2010L, "c3ann",    1000
  )
}
