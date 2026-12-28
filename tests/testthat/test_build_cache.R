# test_build_cache.R — tests for R/build_cache.R

# The cache is session-level, so anything already in it is put back afterwards
# rather than being wiped out from under the rest of the suite.
local_isolated_build_cache <- function(envir = parent.frame()) {
  cache <- whep:::.build_cache
  saved <- as.list(cache, all.names = TRUE)
  rm(list = ls(cache, all.names = TRUE), envir = cache)
  withr::defer(
    {
      rm(list = ls(cache, all.names = TRUE), envir = cache)
      list2env(saved, envir = cache)
    },
    envir = envir
  )
  cache
}

test_that(".cache_get evaluates the expression only on a miss", {
  local_isolated_build_cache()

  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  build <- function() {
    counter$n <- counter$n + 1L
    tibble::tibble(value = 1)
  }

  first <- whep:::.cache_get("coverage_probe", build())
  second <- suppressMessages(whep:::.cache_get("coverage_probe", build()))

  expect_equal(first, tibble::tibble(value = 1))
  expect_equal(second, first)
  # `expr` is a promise: on a hit it is returned from before it is forced, so
  # the expensive build never runs a second time.
  expect_equal(counter$n, 1L)
})

test_that(".cache_get says when it is serving a cached value", {
  local_isolated_build_cache()

  whep:::.cache_get("coverage_probe", 42)

  expect_message(
    whep:::.cache_get("coverage_probe", 42),
    "Using cached coverage_probe"
  )
})

test_that(".cache_get caches a NULL result instead of recomputing it", {
  local_isolated_build_cache()

  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  build <- function() {
    counter$n <- counter$n + 1L
    NULL
  }

  expect_null(whep:::.cache_get("coverage_probe", build()))
  expect_message(
    expect_null(whep:::.cache_get("coverage_probe", build())),
    "Using cached coverage_probe"
  )
  # A NULL payload is a real cache hit, not an empty slot (whep#172): the
  # expensive build must not run a second time.
  expect_equal(counter$n, 1L)
})

test_that("whep_clear_cache empties the cache and returns NULL invisibly", {
  cache <- local_isolated_build_cache()

  whep:::.cache_get("coverage_probe", 42)
  expect_equal(ls(cache), "coverage_probe")

  expect_message(cleared <- whep::whep_clear_cache(), "Build cache cleared")

  expect_equal(ls(cache), character(0))
  expect_null(cleared)
  # A rebuild is now a miss again.
  expect_equal(whep:::.cache_get("coverage_probe", 7), 7)
})

test_that("whep_clear_cache is a no-op on an already empty cache", {
  local_isolated_build_cache()

  expect_message(whep::whep_clear_cache(), "Build cache cleared")
  expect_equal(ls(whep:::.build_cache), character(0))
})

test_that(".cache_key gives each CBS build method its own slot", {
  none <- whep:::.cbs_cache_method("none")
  recovered <- whep:::.cbs_cache_method("net_import")

  # The default method adds no suffix, so a default build keeps the slots it
  # has always used and nothing that pre-dates method selection moves.
  expect_null(none)
  expect_equal(
    whep:::.cache_key("cbs_built", 2010, none),
    whep:::.cache_key("cbs_built", 2010)
  )
  # Any other method needs its own slot: serving one method's CBS to a caller
  # that asked for the other is silent and unrecoverable (whep#762).
  expect_false(
    whep:::.cache_key("cbs_built", 2010, recovered) ==
      whep:::.cache_key("cbs_built", 2010)
  )
  expect_equal(
    whep:::.cache_key("cbs_built", NULL, recovered),
    "cbs_built__net_import"
  )
  # The window still qualifies the slot on top of the method (whep#243).
  expect_equal(
    whep:::.cache_key("cbs_built", c(2001, 1999), recovered),
    "cbs_built__net_import__1999__2001"
  )
})

test_that(".cached_cbs_built keeps the two trade_recovery builds apart", {
  local_isolated_build_cache()

  seen <- character()
  local_mocked_bindings(
    .cached_primary_prod = function(years) tibble::tibble(year = 2010),
    build_commodity_balances = function(
      primary_all,
      options = cbs_options()
    ) {
      seen <<- c(seen, options$trade_recovery)
      tibble::tibble(year = 2010L, trade_recovery = options$trade_recovery)
    },
    .package = "whep"
  )

  first <- suppressMessages(whep:::.cached_cbs_built(2010, "none"))
  second <- suppressMessages(whep:::.cached_cbs_built(2010, "net_import"))
  again <- suppressMessages(whep:::.cached_cbs_built(2010, "none"))

  # Two builds ran, not one served twice; the third is the cached default.
  expect_equal(seen, c("none", "net_import"))
  expect_equal(first$trade_recovery, "none")
  expect_equal(second$trade_recovery, "net_import")
  expect_equal(again$trade_recovery, "none")
})

# Issue 833: two fills inside `.fix_cbs()` carry one observation across the
# whole year axis and decide whether a processing output exists at all, so a
# CBS built over a window loses what the full-range build carries in from
# outside it (and invents what the full-range build does not). The stand-in
# below is that mechanism and nothing else: the only anchor sits at 1961, and
# `fill_linear()` carries it to every year the frame covers.
.fake_anchored_cbs <- function(start_year = 1850, end_year = 2023) {
  tibble::tibble(
    year = start_year:end_year,
    area_code = 106L,
    item_cbs_code = 2581L,
    value = dplyr::if_else(year == 1961L, 4339.65, NA_real_)
  ) |>
    whep::fill_linear(value, time_col = year) |>
    dplyr::filter(!is.na(value))
}

local_fake_cbs_chain <- function(envir = parent.frame()) {
  seen <- new.env(parent = emptyenv())
  seen$windows <- list()
  testthat::local_mocked_bindings(
    .cached_primary_prod = function(years) tibble::tibble(year = 2010L),
    build_commodity_balances = function(
      primary_all,
      start_year = 1850,
      end_year = 2023,
      options = cbs_options()
    ) {
      seen$windows <- c(seen$windows, list(c(start_year, end_year)))
      .fake_anchored_cbs(start_year, end_year)
    },
    .package = "whep",
    .env = envir
  )
  seen
}

test_that("the stand-in CBS really is window-dependent (whep#833)", {
  # Guards the fixture: if the stand-in stopped depending on its window, the
  # test below would pass on the old wiring too and prove nothing.
  full <- .fake_anchored_cbs() |> dplyr::filter(year == 2010L)
  scoped <- .fake_anchored_cbs(2005, 2015) |> dplyr::filter(year == 2010L)

  expect_equal(nrow(full), 1L)
  expect_equal(nrow(scoped), 0L)
})

test_that("a scoped CBS is the full-range CBS filtered (whep#833)", {
  local_isolated_build_cache()
  seen <- local_fake_cbs_chain()

  full <- suppressMessages(whep:::.cached_cbs_built(NULL))
  scoped <- suppressMessages(whep:::.cached_cbs_built(2010L))
  wider <- suppressMessages(whep:::.cached_cbs_built(2005:2015))

  # The identity the year window promises, exactly: the scoped build keeps
  # the key the full-range build carries in from its 1961 anchor.
  expect_equal(scoped, dplyr::filter(full, year == 2010L))
  expect_equal(wider, dplyr::filter(full, year %in% 2005:2015))
  expect_s3_class(scoped, "tbl_df")
  expect_equal(dplyr::pull(scoped, value), 4339.65)
  # Each window is cut from the one full-range build, never a build of its
  # own, so a narrow window can never see a narrower axis than the full one.
  expect_equal(seen$windows, list(c(1850, 2023)))
})

test_that("a scoped CBS reads the full-range primary production", {
  local_isolated_build_cache()
  asked <- list()
  testthat::local_mocked_bindings(
    .cached_primary_prod = function(years) {
      asked <<- c(asked, list(years))
      tibble::tibble(year = 2010L)
    },
    build_commodity_balances = function(primary_all, ...) {
      .fake_anchored_cbs()
    },
    .package = "whep"
  )

  suppressMessages(whep:::.cached_cbs_built(2010L))

  # The CBS reads production across every year it fills over, so a scoped
  # request must hand it the full-range production, not the window's.
  expect_equal(asked, list(NULL))
})

test_that("a scoped primary_prod request reuses a cached full-range build", {
  local_isolated_build_cache()
  calls <- list()
  testthat::local_mocked_bindings(
    .build_primary_prod_years = function(years) {
      calls <<- c(calls, list(years))
      tibble::tibble(year = c(2010L, 2014L, 2015L), value = c(1, 2, 3))
    },
    .package = "whep"
  )

  full <- suppressMessages(whep:::.cached_primary_prod(NULL))
  scoped <- suppressMessages(whep::get_primary_production(years = 2014:2015))

  # Full build ran once; the scoped request reused it without rebuilding.
  expect_equal(calls, list(NULL))
  expect_equal(nrow(full), 3L)
  expect_equal(scoped$year, c(2014L, 2015L))

  # An out-of-range request must not silently truncate against the cached span.
  out_of_range <- suppressMessages(
    whep::get_primary_production(years = 2024:2025)
  )
  expect_equal(length(calls), 2L)
  expect_equal(calls[[2L]], 2024:2025)
  expect_equal(nrow(out_of_range), 0L)
})

test_that(".cbs_cache_method preserves default slots and separates non-default cbs_options", {
  # Default options keep exact legacy slot names.
  expect_identical(
    whep:::.cbs_cache_method("byproduct_residual", whep::cbs_options()),
    whep:::.cbs_cache_method("byproduct_residual")
  )
  expect_null(
    whep:::.cbs_cache_method(
      "none",
      whep::cbs_options(trade_recovery = "none")
    )
  )

  # Any non-default methodology option gets its own deterministic cache slot.
  sb_key <- whep:::.cache_key(
    "cbs_built",
    NULL,
    whep:::.cbs_cache_method(
      "byproduct_residual",
      whep::cbs_options(method_balance = "stone_byron_discrepancy")
    )
  )
  def_key <- whep:::.cache_key(
    "cbs_built",
    NULL,
    whep:::.cbs_cache_method("byproduct_residual")
  )
  exact_key <- whep:::.cache_key(
    "cbs_built",
    NULL,
    whep:::.cbs_cache_method(
      "byproduct_residual",
      whep::cbs_options(method_balance = "stone_byron_exact")
    )
  )
  ssm_key <- whep:::.cache_key(
    "cbs_built",
    NULL,
    whep:::.cbs_cache_method(
      "byproduct_residual",
      whep::cbs_options(
        backcast_method = "ssm_proxy",
        combine_mode = "precision",
        reconcile_mirror = TRUE,
        include_uncertainty = TRUE
      )
    )
  )
  expect_false(identical(sb_key, def_key))
  expect_false(identical(sb_key, exact_key))
  expect_false(identical(sb_key, ssm_key))
})

test_that(".cached_cbs_built isolates non-default cbs_options into separate cache slots", {
  local_isolated_build_cache()

  seen <- character()
  local_mocked_bindings(
    .cached_primary_prod = function(years) tibble::tibble(year = 2010L),
    build_commodity_balances = function(primary_all, options = cbs_options()) {
      seen <<- c(seen, options$method_balance)
      tibble::tibble(year = 2010L, method_balance = options$method_balance)
    },
    .package = "whep"
  )

  leg <- suppressMessages(whep:::.cached_cbs_built(2010L))
  sb <- suppressMessages(whep:::.cached_cbs_built(
    2010L,
    options = whep::cbs_options(method_balance = "stone_byron_discrepancy")
  ))
  leg_again <- suppressMessages(whep:::.cached_cbs_built(
    2010L,
    options = whep::cbs_options()
  ))

  # Default with explicit cbs_options() hits the same slot as NULL options.
  expect_equal(seen, c("legacy", "stone_byron_discrepancy"))
  expect_equal(leg$method_balance, "legacy")
  expect_equal(sb$method_balance, "stone_byron_discrepancy")
  expect_equal(leg_again$method_balance, "legacy")
})

test_that(".evict_covered_primary_prod drops covered scoped slots only", {
  local_isolated_build_cache()

  assign(
    "primary_prod__2005__2015",
    tibble::tibble(year = 2005:2015),
    envir = whep:::.build_cache
  )
  assign(
    "primary_prod__2024__2025",
    tibble::tibble(year = 2024:2025),
    envir = whep:::.build_cache
  )
  assign(
    "cbs_built__byproduct_residual",
    tibble::tibble(year = 2005:2015),
    envir = whep:::.build_cache
  )

  full_pp <- tibble::tibble(year = 1850:2023)
  evicted <- whep:::.evict_covered_primary_prod(full_pp)

  expect_identical(evicted, "primary_prod__2005__2015")
  expect_false(exists("primary_prod__2005__2015", envir = whep:::.build_cache))
  expect_true(exists("primary_prod__2024__2025", envir = whep:::.build_cache))
  expect_true(
    exists("cbs_built__byproduct_residual", envir = whep:::.build_cache)
  )
})

test_that(".take_cached_cbs_primary_prod strips cached .cb_extracts before CBS build", {
  local_isolated_build_cache()

  pp_full <- tibble::tibble(year = 2010L, value = 1)
  attr(pp_full, ".cb_extracts") <- list(fbs_new = tibble::tibble(x = 1))
  assign("primary_prod", pp_full, envir = whep:::.build_cache)

  seen_extracts_inside_cbs <- NULL
  cache_extracts_during_cbs <- "not_checked"
  local_mocked_bindings(
    build_commodity_balances = function(primary_all, options = cbs_options()) {
      seen_extracts_inside_cbs <<- attr(primary_all, ".cb_extracts")
      cached_now <- get0(
        "primary_prod",
        envir = whep:::.build_cache,
        inherits = FALSE
      )
      cache_extracts_during_cbs <<- attr(cached_now, ".cb_extracts")
      tibble::tibble(year = 2010L, value = 1)
    },
    .package = "whep"
  )

  suppressMessages(whep:::.cached_cbs_built(2010L))

  expect_identical(seen_extracts_inside_cbs, attr(pp_full, ".cb_extracts"))
  expect_null(cache_extracts_during_cbs)
})

test_that("get_primary_production strips private .cb_extracts and scoped builds skip extracts", {
  local_isolated_build_cache()

  seen_extracts_opt <- logical()
  local_mocked_bindings(
    build_primary_production = function(
      start_year = 1850,
      end_year = 2023,
      ...
    ) {
      seen_extracts_opt <<- c(
        seen_extracts_opt,
        isTRUE(whep:::.prod_build_opts$extracts)
      )
      out <- tibble::tibble(year = seq.int(start_year, end_year), value = 1)
      if (isTRUE(whep:::.prod_build_opts$extracts)) {
        attr(out, ".cb_extracts") <- list(dummy = 1L)
      }
      out
    },
    .package = "whep"
  )

  scoped <- suppressMessages(whep::get_primary_production(years = 2010:2012))
  expect_false(seen_extracts_opt[[1L]])
  expect_null(attr(scoped, ".cb_extracts"))

  full <- suppressMessages(whep::get_primary_production())
  expect_true(seen_extracts_opt[[2L]])
  expect_null(attr(full, ".cb_extracts"))
  # Full cache slot keeps `.cb_extracts` until CBS consumes it, and covered
  # scoped slot was evicted when the full slot landed.
  cached_full <- get0(
    "primary_prod",
    envir = whep:::.build_cache,
    inherits = FALSE
  )
  expect_identical(attr(cached_full, ".cb_extracts"), list(dummy = 1L))
  expect_false(exists("primary_prod__2010__2012", envir = whep:::.build_cache))
})

test_that(".clear_cbs_cache removes CBS slots while preserving primary_prod", {
  local_isolated_build_cache()

  built_key <- whep:::.cache_key("cbs_built", NULL, "byproduct_residual")
  wide_key <- whep:::.cache_key("cbs_wide", 2010L, "byproduct_residual")
  assign(
    "primary_prod",
    tibble::tibble(year = 2010L),
    envir = whep:::.build_cache
  )
  assign(built_key, tibble::tibble(year = 2010L), envir = whep:::.build_cache)
  assign(wide_key, tibble::tibble(year = 2010L), envir = whep:::.build_cache)

  removed <- whep:::.clear_cbs_cache()

  expect_setequal(removed, c(built_key, wide_key))
  expect_true(exists("primary_prod", envir = whep:::.build_cache))
  expect_false(exists(built_key, envir = whep:::.build_cache))
  expect_false(exists(wide_key, envir = whep:::.build_cache))
})

test_that(".build_years and .cache_key guard year-scoping isolation (#367, #243)", {
  # NULL is a strict no-op, keeping bare full-range cache slot names unchanged.
  expect_null(whep:::.build_years(NULL))
  expect_identical(whep:::.cache_key("primary_prod", NULL), "primary_prod")

  # Contiguous span expansion from unsorted, gapped, or NA-bearing requests.
  expect_identical(whep:::.build_years(2010L), 2010L)
  expect_identical(whep:::.build_years(c(2012L, 2008L)), 2008L:2012L)
  expect_identical(
    whep:::.build_years(c(2005L, NA_integer_, 2007L)),
    2005L:2007L
  )

  # Windowed keys never collide with bare full-range keys or different windows.
  k_full <- whep:::.cache_key("primary_prod", NULL)
  k_2010 <- whep:::.cache_key("primary_prod", 2010L)
  k_span <- whep:::.cache_key("primary_prod", c(2015L, 2005L))
  expect_identical(k_2010, "primary_prod__2010__2010")
  expect_identical(k_span, "primary_prod__2005__2015")
  expect_false(identical(k_full, k_2010))
  expect_false(identical(k_2010, k_span))
})

test_that("full production + CBS lifecycle leaves zero .cb_extracts and evicts covered slots (#777)", {
  local_isolated_build_cache()

  local_mocked_bindings(
    build_primary_production = function(
      start_year = 1850,
      end_year = 2023,
      ...
    ) {
      out <- tibble::tibble(year = seq.int(start_year, end_year), value = 1)
      if (isTRUE(whep:::.prod_build_opts$extracts)) {
        attr(out, ".cb_extracts") <- list(heavy = seq_len(100L))
      }
      out
    },
    build_commodity_balances = function(primary_all, options = cbs_options()) {
      testthat::expect_false(is.null(attr(primary_all, ".cb_extracts")))
      tibble::tibble(year = 2005L:2015L, value = 2)
    },
    .package = "whep"
  )

  # Step 1: Scoped build skips .cb_extracts and caches under its own slot.
  pp_in <- suppressMessages(whep::get_primary_production(years = 2005L:2015L))
  pp_out <- suppressMessages(whep::get_primary_production(years = 2024L:2025L))
  expect_null(attr(pp_in, ".cb_extracts"))
  expect_null(attr(pp_out, ".cb_extracts"))
  expect_true(exists("primary_prod__2005__2015", envir = whep:::.build_cache))
  expect_true(exists("primary_prod__2024__2025", envir = whep:::.build_cache))

  # Step 2: CBS build triggers full primary_prod, evicts covered scoped slot,
  # and strips .cb_extracts from cached primary_prod before returning.
  cbs_sub <- suppressMessages(whep:::.cached_cbs_built(2010L))
  expect_identical(cbs_sub$year, 2010L)
  expect_false(exists("primary_prod__2005__2015", envir = whep:::.build_cache))
  expect_true(exists("primary_prod__2024__2025", envir = whep:::.build_cache))
  expect_true(exists("primary_prod", envir = whep:::.build_cache))

  # Zero slots anywhere in .build_cache retain .cb_extracts.
  for (nm in ls(whep:::.build_cache)) {
    obj <- get0(nm, envir = whep:::.build_cache, inherits = FALSE)
    expect_null(attr(obj, ".cb_extracts"), info = nm)
  }
})
