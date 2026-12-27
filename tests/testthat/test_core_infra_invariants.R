# Offline contract, algebraic, and edge-case invariant tests for WHEP's core
# infrastructure modules: build cache, provenance records, FAOSTAT QC flagging
# and smoothing, footprint scope metadata, RAS/IO matrix balancing, and
# supply-use balance verification.

# Local helpers and offline fixtures -------------------------------------------

.ci_isolated_cache <- function(envir = parent.frame()) {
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

.ci_fixed_time <- function() {
  as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
}

.ci_inputs_tbl <- function() {
  tibble::tribble(
    ~alias,  ~board_url, ~version,
    "alpha", "url-a",    "v1",
    "beta",  "url-b",    "v2",
    "gamma", "url-c",    "v3"
  )
}

.ci_cross_ratio <- function(m, i1, i2, j1, j2) {
  (m[i1, j1] * m[i2, j2]) / (m[i1, j2] * m[i2, j1])
}

.ci_cbs_tbl <- function(
  production = 100,
  import = 20,
  stock_withdrawal = 5,
  export = 15,
  food = 60,
  feed = 20,
  seed = 5,
  processing = 10,
  other_uses = 10,
  stock_addition = 5,
  unit = "tonnes"
) {
  n <- max(
    length(production),
    length(import),
    length(stock_withdrawal),
    length(export),
    length(food),
    length(feed),
    length(seed),
    length(processing),
    length(other_uses),
    length(stock_addition),
    length(unit)
  )
  tibble::tibble(
    year = rep(2015L, n),
    polity_code = rep("ESP-1800-2025", n),
    item_cbs_code = seq_len(n) + 2500L,
    unit = rep_len(unit, n),
    production = rep_len(production, n),
    import = rep_len(import, n),
    stock_withdrawal = rep_len(stock_withdrawal, n),
    export = rep_len(export, n),
    food = rep_len(food, n),
    feed = rep_len(feed, n),
    seed = rep_len(seed, n),
    processing = rep_len(processing, n),
    other_uses = rep_len(other_uses, n),
    stock_addition = rep_len(stock_addition, n)
  )
}

# 1. R/build_cache.R invariants ------------------------------------------------

testthat::test_that(".build_cache uses emptyenv and clear is idempotent", {
  cache <- .ci_isolated_cache()

  testthat::expect_identical(parent.env(cache), emptyenv())

  whep:::.cache_get("k_tbl", tibble::tibble(x = 1L))
  whep:::.cache_get("k_null", NULL)
  whep:::.cache_get("k_zero", tibble::tibble(x = integer()))
  testthat::expect_setequal(ls(cache), c("k_tbl", "k_null", "k_zero"))

  res1 <- suppressMessages(testthat::expect_invisible(whep::whep_clear_cache()))
  testthat::expect_null(res1)
  testthat::expect_identical(ls(cache), character(0))

  res2 <- suppressMessages(testthat::expect_invisible(whep::whep_clear_cache()))
  testthat::expect_null(res2)
  testthat::expect_identical(ls(cache), character(0))
})

testthat::test_that(".cache_get is lazy on hits and never poisons on error", {
  cache <- .ci_isolated_cache()

  # Hit must never force `expr`, even if `expr` would abort.
  whep:::.cache_get("k_lazy", tibble::tibble(val = 99))
  hit <- suppressMessages(
    whep:::.cache_get("k_lazy", cli::cli_abort("must not evaluate on hit"))
  )
  testthat::expect_identical(hit, tibble::tibble(val = 99))

  # Aborting miss must leave no binding behind so a retry runs cleanly.
  testthat::expect_error(
    whep:::.cache_get("k_fail", cli::cli_abort("transient failure")),
    "transient failure"
  )
  testthat::expect_false(exists("k_fail", envir = cache, inherits = FALSE))
  recovered <- whep:::.cache_get("k_fail", 123L)
  testthat::expect_identical(recovered, 123L)
  testthat::expect_true(exists("k_fail", envir = cache, inherits = FALSE))

  # Falsy / empty values are valid cached hits and are never recomputed.
  falsy_vals <- list(
    f_false = FALSE,
    f_zero = 0L,
    f_na = NA_real_,
    f_empty_chr = character(0),
    f_empty_tbl = tibble::tibble(a = numeric())
  )
  purrr::iwalk(falsy_vals, function(val, nm) {
    stored <- whep:::.cache_get(nm, val)
    testthat::expect_identical(stored, val)
    reloaded <- suppressMessages(
      whep:::.cache_get(nm, cli::cli_abort("falsy value recomputed"))
    )
    testthat::expect_identical(reloaded, val)
  })
})

testthat::test_that(".cache_get isolates keys and preserves attributes", {
  .ci_isolated_cache()

  prov <- whep::record_provenance(
    aliases = "alpha",
    inputs = .ci_inputs_tbl(),
    recorded_at = .ci_fixed_time()
  )
  sc <- whep::footprint_scope("cropland", "ha", "FABIO-MRIO")
  payload <- tibble::tibble(year = 2020L, value = 42) |>
    whep::attach_provenance(prov) |>
    whep::attach_scope(sc)

  whep:::.cache_get("slot_a", payload)
  whep:::.cache_get("slot_b", tibble::tibble(year = 2020L, value = 0))

  got_a <- suppressMessages(whep:::.cache_get("slot_a", NULL))
  got_b <- suppressMessages(whep:::.cache_get("slot_b", NULL))

  testthat::expect_identical(got_a, payload)
  testthat::expect_identical(whep::get_provenance(got_a), prov)
  testthat::expect_identical(whep::get_scope(got_a), sc)
  testthat::expect_identical(got_b$value, 0)
})

testthat::test_that(".cache_key is year-order invariant and injective", {
  k1 <- whep:::.cache_key("primary_prod", c(2020L, 2000L, 2010L))
  k2 <- whep:::.cache_key("primary_prod", c(2000L, 2020L))
  k3 <- whep:::.cache_key("primary_prod", 2000:2020)
  k4 <- whep:::.cache_key("primary_prod", c(2000L, NA_integer_, 2020L, 2000L))

  testthat::expect_identical(k1, "primary_prod__2000__2020")
  testthat::expect_identical(k2, k1)
  testthat::expect_identical(k3, k1)
  testthat::expect_identical(k4, k1)

  # Single-year and negative-year boundaries.
  testthat::expect_identical(
    whep:::.cache_key("primary_prod", 2015L),
    "primary_prod__2015__2015"
  )
  testthat::expect_identical(
    whep:::.cache_key("primary_prod", -5L),
    "primary_prod__-5__-5"
  )

  # Multi-element method vector joins cleanly with "__".
  multi <- c("net_import", "method_balance=stone_byron_exact")
  testthat::expect_identical(
    whep:::.cache_key("cbs_built", NULL, multi),
    "cbs_built__net_import__method_balance=stone_byron_exact"
  )
  testthat::expect_identical(
    whep:::.cache_key("cbs_built", c(2005L, 2010L), multi),
    "cbs_built__net_import__method_balance=stone_byron_exact__2005__2010"
  )

  # Pairwise injectivity across distinct (key, years, method) tuples.
  keys <- c(
    whep:::.cache_key("cbs_built", NULL, NULL),
    whep:::.cache_key("cbs_built", NULL, "net_import"),
    whep:::.cache_key("cbs_built", NULL, "pass_through"),
    whep:::.cache_key("cbs_built", NULL, "byproduct_residual"),
    whep:::.cache_key("cbs_built", 2010L, NULL),
    whep:::.cache_key("cbs_built", 2010:2011, NULL),
    whep:::.cache_key("cbs_built", 2010L, "net_import"),
    whep:::.cache_key("cbs_wide", NULL, NULL)
  )
  testthat::expect_identical(length(unique(keys)), length(keys))
})

testthat::test_that(".cbs_options_cache_tag invalidates every option", {
  # Changing only trade_recovery keeps the options tag NULL.
  tr_modes <- c("none", "net_import", "pass_through", "byproduct_residual")
  tr_keys <- vapply(
    tr_modes,
    function(m) {
      opts <- whep::cbs_options(trade_recovery = m)
      testthat::expect_null(whep:::.cbs_options_cache_tag(opts))
      whep:::.cache_key("cbs_built", NULL, whep:::.cbs_cache_method(m, opts))
    },
    character(1L)
  )
  testthat::expect_identical(length(unique(tr_keys)), length(tr_modes))

  # Every non-trade_recovery option flipped individually produces a unique tag.
  non_defaults <- list(
    trade_zero = "keep",
    share_overflow = "clamp",
    negative_supply = "report",
    hist_trade_scale = "report",
    export_share_overflow = "drop",
    export_share_basis = "processed",
    seed_backcast = "production_share",
    aggregate_proxy = "none",
    unmatched_processing = "processing",
    silk_basis = "raw_silk",
    silk_duplicate_use = "equal_only",
    tobacco_leaf_use = "one_to_one",
    fbs_trade_basis = "as_published",
    residue_backcast = "area_rate",
    method_cbs_account = "balance_residual",
    method_balance = "stone_byron_exact",
    backcast_method = "ssm_proxy",
    combine_mode = "precision",
    reconcile_mirror = TRUE,
    include_uncertainty = TRUE
  )
  default_names <- setdiff(names(whep::cbs_options()), "trade_recovery")
  testthat::expect_setequal(names(non_defaults), default_names)

  default_key <- whep:::.cache_key(
    "cbs_built",
    NULL,
    whep:::.cbs_cache_method("byproduct_residual", whep::cbs_options())
  )
  flipped_keys <- vapply(
    names(non_defaults),
    function(nm) {
      opts <- do.call(
        whep::cbs_options,
        stats::setNames(list(non_defaults[[nm]]), nm)
      )
      tag <- whep:::.cbs_options_cache_tag(opts)
      testthat::expect_identical(
        tag,
        paste0(nm, "=", as.character(non_defaults[[nm]]))
      )
      whep:::.cache_key(
        "cbs_built",
        NULL,
        whep:::.cbs_cache_method("byproduct_residual", opts)
      )
    },
    character(1L)
  )
  testthat::expect_false(any(flipped_keys == default_key))
  testthat::expect_identical(length(unique(flipped_keys)), length(non_defaults))

  # Argument-order invariance for multi-option overrides.
  opts_ab <- whep::cbs_options(
    reconcile_mirror = TRUE,
    backcast_method = "ssm_proxy"
  )
  opts_ba <- whep::cbs_options(
    backcast_method = "ssm_proxy",
    reconcile_mirror = TRUE
  )
  testthat::expect_identical(
    whep:::.cbs_options_cache_tag(opts_ab),
    "backcast_method=ssm_proxy__reconcile_mirror=TRUE"
  )
  testthat::expect_identical(
    whep:::.cbs_options_cache_tag(opts_ab),
    whep:::.cbs_options_cache_tag(opts_ba)
  )

  # "none" + non-default option returns only the option tag (no "none" prefix).
  none_tag <- whep:::.cbs_cache_method("none", opts_ab)
  testthat::expect_identical(
    none_tag,
    "backcast_method=ssm_proxy__reconcile_mirror=TRUE"
  )
  testthat::expect_false(identical(
    whep:::.cache_key("cbs_built", NULL, none_tag),
    whep:::.cache_key("cbs_built", NULL, NULL)
  ))
})

testthat::test_that("cache option helpers reject invalid cbs_options", {
  cache <- .ci_isolated_cache()

  testthat::expect_error(
    whep:::.cbs_options_cache_tag(list(trade_recovery = "none")),
    class = "whep_cbs_invalid_options"
  )
  testthat::expect_error(
    whep:::.cbs_options_cache_tag("legacy"),
    class = "whep_cbs_invalid_options"
  )
  testthat::expect_error(
    whep:::.cached_cbs_built(2010L, options = list(method_balance = "legacy")),
    class = "whep_cbs_invalid_options"
  )
  testthat::expect_identical(ls(cache), character(0))
})

testthat::test_that(".build_years expands spans and handles NULL/NA", {
  testthat::expect_null(whep:::.build_years(NULL))
  testthat::expect_identical(whep:::.build_years(2010), 2010L)
  testthat::expect_identical(
    whep:::.build_years(c(2005, 2000, 2002, 2005)),
    2000:2005
  )
  testthat::expect_identical(
    whep:::.build_years(c(1853, NA, 1850)),
    1850:1853
  )
  span <- whep:::.build_years(c(1995, 2001, 1998))
  testthat::expect_type(span, "integer")
  testthat::expect_identical(min(span), 1995L)
  testthat::expect_identical(max(span), 2001L)
  testthat::expect_identical(length(span), 2001L - 1995L + 1L)
})

testthat::test_that("build wrappers forward bounds and reset extracts flag", {
  seen_prod <- list()
  seen_proc <- list()
  testthat::local_mocked_bindings(
    build_primary_production = function(start_year = 1850, end_year = 2023) {
      seen_prod <<- c(
        seen_prod,
        list(list(
          start = start_year,
          end = end_year,
          extracts = whep:::.prod_build_opts$extracts
        ))
      )
      tibble::tibble(year = seq.int(start_year, end_year))
    },
    build_processing_coefs = function(
      cbs_built,
      start_year = 1850,
      end_year = 2023
    ) {
      seen_proc <<- c(seen_proc, list(c(start_year, end_year)))
      tibble::tibble(year = seq.int(start_year, end_year))
    },
    .package = "whep"
  )

  whep:::.build_primary_prod_years(NULL)
  whep:::.build_primary_prod_years(c(2014L, NA_integer_, 2010L))
  testthat::expect_identical(seen_prod[[1L]]$start, 1850)
  testthat::expect_identical(seen_prod[[1L]]$end, 2023)
  testthat::expect_true(seen_prod[[1L]]$extracts)
  testthat::expect_identical(seen_prod[[2L]]$start, 2010L)
  testthat::expect_identical(seen_prod[[2L]]$end, 2014L)
  testthat::expect_false(seen_prod[[2L]]$extracts)

  whep:::.build_proc_coefs_years(tibble::tibble(year = 2010L), NULL)
  whep:::.build_proc_coefs_years(tibble::tibble(year = 2010L), c(2012L, 2008L))
  testthat::expect_identical(seen_proc[[1L]], c(1850, 2023))
  testthat::expect_identical(seen_proc[[2L]], c(2008L, 2012L))

  # Even if build_primary_production aborts, .prod_build_opts$extracts resets.
  before_flag <- whep:::.prod_build_opts$extracts
  testthat::local_mocked_bindings(
    build_primary_production = function(...) cli::cli_abort("prod exploded"),
    .package = "whep"
  )
  testthat::expect_error(
    whep:::.build_primary_prod_years(2010:2012),
    "prod exploded"
  )
  testthat::expect_identical(whep:::.prod_build_opts$extracts, before_flag)
})

testthat::test_that(".evict_covered_primary_prod checks bounds and guards", {
  cache <- .ci_isolated_cache()

  # Non-df, 0-row df, and year-less df return invisible character(0) safely.
  assign("primary_prod__2000__2010", 1L, envir = cache)
  testthat::expect_identical(
    testthat::expect_invisible(whep:::.evict_covered_primary_prod(NULL)),
    character(0)
  )
  testthat::expect_identical(
    whep:::.evict_covered_primary_prod(1:5),
    character(0)
  )
  testthat::expect_identical(
    whep:::.evict_covered_primary_prod(tibble::tibble(year = integer())),
    character(0)
  )
  testthat::expect_identical(
    whep:::.evict_covered_primary_prod(tibble::tibble(value = 1)),
    character(0)
  )
  testthat::expect_true(exists("primary_prod__2000__2010", envir = cache))

  # Boundary coverage matrix against full span -10..2023.
  slots <- c(
    "primary_prod__-10__2023",
    "primary_prod__-10__-10",
    "primary_prod__2023__2023",
    "primary_prod__-11__2000",
    "primary_prod__2000__2024",
    "primary_prod",
    "primary_prod__bad__key",
    "other__2000__2010"
  )
  purrr::walk(slots, function(s) assign(s, 1L, envir = cache))

  evicted <- whep:::.evict_covered_primary_prod(tibble::tibble(year = -10:2023))
  testthat::expect_setequal(
    evicted,
    c(
      "primary_prod__2000__2010",
      "primary_prod__-10__2023",
      "primary_prod__-10__-10",
      "primary_prod__2023__2023"
    )
  )
  testthat::expect_setequal(
    ls(cache),
    c(
      "primary_prod__-11__2000",
      "primary_prod__2000__2024",
      "primary_prod",
      "primary_prod__bad__key",
      "other__2000__2010"
    )
  )
})

testthat::test_that(".clear_cbs_cache and extract stripping handle edges", {
  cache <- .ci_isolated_cache()

  # Empty cache no-ops cleanly.
  testthat::expect_identical(
    testthat::expect_invisible(whep:::.clear_cbs_cache()),
    character(0)
  )
  testthat::expect_null(
    testthat::expect_invisible(whep:::.strip_cached_primary_extracts())
  )

  # Non-data.frame primary_prod is left untouched by strip helper.
  assign("primary_prod", list(not_a_df = TRUE), envir = cache)
  testthat::expect_null(whep:::.strip_cached_primary_extracts())
  testthat::expect_identical(
    get0("primary_prod", envir = cache),
    list(not_a_df = TRUE)
  )

  # Strip removes ONLY .cb_extracts while preserving other attributes & data.
  sc <- whep::footprint_scope("cropland", "ha", "FABIO-MRIO")
  pp <- whep::attach_scope(tibble::tibble(year = 2010L, value = 5), sc)
  attr(pp, ".cb_extracts") <- list(blob = 1:3)
  assign("primary_prod", pp, envir = cache)

  whep:::.strip_cached_primary_extracts()
  after <- get0("primary_prod", envir = cache)
  testthat::expect_null(attr(after, ".cb_extracts", exact = TRUE))
  testthat::expect_identical(whep::get_scope(after), sc)
  testthat::expect_identical(after$value, 5)

  # .clear_cbs_cache removes all ^cbs_ slots and preserves non-CBS slots.
  keep_slots <- c("primary_prod", "proc_coefs", "supply_use", "bilateral_trade")
  drop_slots <- c(
    "cbs_built__byproduct_residual",
    "cbs_wide__2010__2010",
    "cbs_wide_io__2010__2010",
    "cbs_prices__2010__2010"
  )
  purrr::walk(c(keep_slots, drop_slots), function(s) {
    if (!exists(s, envir = cache, inherits = FALSE)) {
      assign(s, 1L, envir = cache)
    }
  })
  removed <- whep:::.clear_cbs_cache()
  testthat::expect_setequal(removed, drop_slots)
  testthat::expect_setequal(ls(cache), keep_slots)
})

testthat::test_that(".cached_primary_prod survives corrupt slots and bounds", {
  cache <- .ci_isolated_cache()
  calls <- list()
  testthat::local_mocked_bindings(
    .build_primary_prod_years = function(years) {
      calls <<- c(calls, list(years))
      yrs <- if (is.null(years)) 2000:2010 else years
      tibble::tibble(year = as.integer(yrs), value = seq_along(yrs))
    },
    .package = "whep"
  )

  # Corrupt full slots (NULL, list, 0-row df, df without year) never poison
  # scoped requests.
  corrupt_payloads <- list(
    NULL,
    list(bad = TRUE),
    tibble::tibble(year = integer()),
    tibble::tibble(value = 1)
  )
  purrr::imap(corrupt_payloads, function(bad, idx) {
    rm(list = ls(cache, all.names = TRUE), envir = cache)
    assign("primary_prod", bad, envir = cache)
    yrs <- c(2010L + idx, 2011L + idx)
    res <- suppressMessages(whep:::.cached_primary_prod(yrs))
    testthat::expect_identical(res$year, yrs)
  })
  testthat::expect_identical(length(calls), length(corrupt_payloads))

  # Valid full slot [2000..2010] reuses exact endpoints, misses outside bounds.
  rm(list = ls(cache, all.names = TRUE), envir = cache)
  calls <- list()
  full <- suppressMessages(whep:::.cached_cbs_primary_prod())
  testthat::expect_identical(full$year, 2000:2010)
  testthat::expect_identical(length(calls), 1L)

  suppressMessages(whep:::.cached_primary_prod(2000L))
  suppressMessages(whep:::.cached_primary_prod(2010L))
  suppressMessages(whep:::.cached_primary_prod(c(2000L, 2010L)))
  testthat::expect_identical(length(calls), 1L)

  suppressMessages(whep:::.cached_primary_prod(1999:2010))
  suppressMessages(whep:::.cached_primary_prod(2000:2011))
  testthat::expect_identical(length(calls), 3L)
})

testthat::test_that(".cached_cbs_built handles empty window and options", {
  .ci_isolated_cache()
  built_methods <- character()
  testthat::local_mocked_bindings(
    .cached_primary_prod = function(years) tibble::tibble(year = 2000:2005),
    build_commodity_balances = function(primary_all, options = cbs_options()) {
      built_methods <<- c(built_methods, options$trade_recovery)
      tibble::tibble(
        year = 2000:2002,
        item_cbs_code = c(2511L, 2511L, 2511L),
        value = c(10, 20, 30),
        method = rep(options$trade_recovery, 3L)
      )
    },
    .package = "whep"
  )

  # Out-of-range year filter yields typed 0-row tibble while caching full build.
  empty_win <- suppressMessages(whep:::.cached_cbs_built(1700:1705))
  testthat::expect_s3_class(empty_win, "tbl_df")
  testthat::expect_identical(nrow(empty_win), 0L)
  testthat::expect_identical(
    names(empty_win),
    c("year", "item_cbs_code", "value", "method")
  )
  testthat::expect_type(empty_win$year, "integer")
  testthat::expect_type(empty_win$value, "double")

  # Follow-up in-range window hits cache without rebuilding.
  hit_win <- suppressMessages(whep:::.cached_cbs_built(2001L))
  testthat::expect_identical(nrow(hit_win), 1L)
  testthat::expect_identical(hit_win$value, 20)
  testthat::expect_identical(length(built_methods), 1L)

  # Explicit options$trade_recovery overrides trade_recovery parameter cleanly.
  net_opts <- whep::cbs_options(trade_recovery = "net_import")
  net_res <- suppressMessages(
    whep:::.cached_cbs_built(
      2002L,
      trade_recovery = "byproduct_residual",
      options = net_opts
    )
  )
  testthat::expect_identical(net_res$method, "net_import")
  testthat::expect_identical(
    built_methods,
    c("byproduct_residual", "net_import")
  )
})

testthat::test_that(".take_cached_cbs_primary_prod cold-builds and strips", {
  cache <- .ci_isolated_cache()
  testthat::expect_identical(whep:::.whep_first_year, 1850L)

  # Pre-populate one covered and one uncovered scoped slot.
  assign("primary_prod__2000__2010", tibble::tibble(year = 2000:2010), cache)
  assign("primary_prod__2024__2025", tibble::tibble(year = 2024:2025), cache)

  testthat::local_mocked_bindings(
    .build_primary_prod_years = function(years) {
      out <- tibble::tibble(year = 1850:2023, value = 1)
      attr(out, ".cb_extracts") <- list(fbs = tibble::tibble(x = 1L))
      out
    },
    .package = "whep"
  )

  # Caller gets .cb_extracts intact; cache slot has it stripped and covered
  # scoped slot is evicted while uncovered scoped slot remains.
  pp <- suppressMessages(whep:::.take_cached_cbs_primary_prod())
  testthat::expect_identical(
    attr(pp, ".cb_extracts", exact = TRUE),
    list(fbs = tibble::tibble(x = 1L))
  )
  cached_pp <- get0("primary_prod", envir = cache, inherits = FALSE)
  testthat::expect_null(attr(cached_pp, ".cb_extracts", exact = TRUE))
  testthat::expect_false(exists("primary_prod__2000__2010", envir = cache))
  testthat::expect_true(exists("primary_prod__2024__2025", envir = cache))
})

# 2. R/provenance.R invariants -------------------------------------------------

testthat::test_that("record_provenance default contract is non-null", {
  testthat::skip_if_not_installed("pointblank")

  prov <- whep::record_provenance(recorded_at = .ci_fixed_time())

  testthat::expect_s3_class(prov, "tbl_df")
  testthat::expect_identical(nrow(prov), nrow(whep::whep_inputs))
  testthat::expect_identical(
    names(prov),
    c(
      "recorded_at",
      "whep_version",
      "r_version",
      "input_alias",
      "input_version"
    )
  )
  testthat::expect_s3_class(prov$recorded_at, "POSIXct")
  testthat::expect_identical(
    unique(prov$whep_version),
    as.character(utils::packageVersion("whep"))
  )
  testthat::expect_identical(
    unique(prov$r_version),
    as.character(getRversion())
  )
  testthat::expect_identical(anyDuplicated(prov$input_alias), 0L)

  prov |>
    pointblank::expect_col_vals_not_null(
      columns = c(
        "recorded_at",
        "whep_version",
        "r_version",
        "input_alias",
        "input_version"
      )
    )
})

testthat::test_that("record_provenance keeps order, 0-row, and df/dt", {
  # Requested alias order (and first-occurrence dedup order) is preserved.
  prov_ord <- whep::record_provenance(
    aliases = c("gamma", "alpha", "gamma", "beta"),
    inputs = .ci_inputs_tbl(),
    recorded_at = .ci_fixed_time()
  )
  testthat::expect_identical(prov_ord$input_alias, c("gamma", "alpha", "beta"))
  testthat::expect_identical(prov_ord$input_version, c("v3", "v1", "v2"))

  # Zero-row inputs table returns a typed 0-row provenance tibble.
  zero_in <- tibble::tibble(alias = character(), version = character())
  prov_zero <- whep::record_provenance(
    inputs = zero_in,
    recorded_at = .ci_fixed_time()
  )
  testthat::expect_s3_class(prov_zero, "tbl_df")
  testthat::expect_identical(nrow(prov_zero), 0L)
  testthat::expect_s3_class(prov_zero$recorded_at, "POSIXct")
  testthat::expect_type(prov_zero$whep_version, "character")
  testthat::expect_type(prov_zero$r_version, "character")
  testthat::expect_type(prov_zero$input_alias, "character")
  testthat::expect_type(prov_zero$input_version, "character")

  # Plain data.frame and restricted data.table inputs work cleanly.
  df_in <- as.data.frame(.ci_inputs_tbl())
  prov_df <- whep::record_provenance(
    aliases = "beta",
    inputs = df_in,
    recorded_at = .ci_fixed_time()
  )
  testthat::expect_identical(prov_df$input_version, "v2")

  r_src <- whep::whep_carry_access(
    tibble::tibble(data_access = "restricted")
  )
  dt_in <- whep::whep_carry_access(
    data.table::as.data.table(.ci_inputs_tbl()),
    r_src
  )
  prov_dt <- whep::record_provenance(
    aliases = "alpha",
    inputs = dt_in,
    recorded_at = .ci_fixed_time()
  )
  testthat::expect_s3_class(prov_dt, "tbl_df")
  testthat::expect_null(attr(prov_dt, ".internal.selfref", exact = TRUE))
  testthat::expect_identical(whep::whep_data_access(prov_dt), "restricted")
})

testthat::test_that("provenance helpers reject malformed inputs", {
  # Missing required columns on inputs.
  testthat::expect_error(
    whep::record_provenance(inputs = tibble::tibble(version = "v1")),
    "alias"
  )
  testthat::expect_error(
    whep::record_provenance(inputs = tibble::tibble(alias = "alpha")),
    "version"
  )
  testthat::expect_error(
    whep::record_provenance(inputs = tibble::tibble(other = 1L)),
    "alias"
  )

  # NA in aliases against a clean inputs table hits .select_provenance_inputs.
  testthat::expect_error(
    whep::record_provenance(
      aliases = c("alpha", NA_character_),
      inputs = .ci_inputs_tbl(),
      recorded_at = .ci_fixed_time()
    ),
    class = "whep_provenance_input_error"
  )

  # Zero-length recorded_at aborts with typed condition.
  testthat::expect_error(
    whep::record_provenance(
      aliases = "alpha",
      inputs = .ci_inputs_tbl(),
      recorded_at = as.POSIXct(character(0), tz = "UTC")
    ),
    class = "whep_provenance_input_error"
  )

  # Multiple unknown aliases are all reported.
  testthat::expect_error(
    whep::record_provenance(
      aliases = c("alpha", "ghost_a", "ghost_b"),
      inputs = .ci_inputs_tbl(),
      recorded_at = .ci_fixed_time()
    ),
    "ghost_a.*ghost_b"
  )

  # Invalid provenance objects rejected by attach_provenance().
  tbl <- tibble::tibble(value = 1)
  purrr::walk(list(123, list(a = 1), matrix(1, 1, 1)), function(bad) {
    testthat::expect_error(
      whep::attach_provenance(tbl, bad),
      class = "whep_provenance_input_error"
    )
  })
})

testthat::test_that("attach_provenance is schema-safe, idempotent, RDS-safe", {
  prov1 <- whep::record_provenance(
    aliases = "alpha",
    inputs = .ci_inputs_tbl(),
    recorded_at = .ci_fixed_time()
  )
  prov2 <- whep::record_provenance(
    aliases = c("beta", "gamma"),
    inputs = .ci_inputs_tbl(),
    recorded_at = .ci_fixed_time()
  )

  base_tbl <- tibble::tibble(
    year = c(2019L, 2020L),
    polity_code = c("ESP-1800-2025", "FRA-1871-2025"),
    value = c(12.5, 34.0)
  )
  attr(base_tbl, "custom_tag") <- "keep_me"

  once <- whep::attach_provenance(base_tbl, prov1)
  twice <- whep::attach_provenance(once, prov1)

  # Schema, values, custom attributes, and idempotence preserved.
  testthat::expect_identical(twice, once)
  testthat::expect_identical(names(once), names(base_tbl))
  testthat::expect_identical(nrow(once), nrow(base_tbl))
  testthat::expect_identical(once$value, base_tbl$value)
  testthat::expect_identical(attr(once, "custom_tag", exact = TRUE), "keep_me")
  testthat::expect_identical(whep::get_provenance(once), prov1)

  # Overwrite and explicit NULL clearing work cleanly.
  replaced <- whep::attach_provenance(once, prov2)
  testthat::expect_identical(whep::get_provenance(replaced), prov2)
  cleared <- whep::attach_provenance(replaced, NULL)
  testthat::expect_null(whep::get_provenance(cleared))
  testthat::expect_identical(cleared$value, base_tbl$value)
  testthat::expect_null(whep::get_provenance(NULL))

  # Non-tibble objects (0-row tibble, matrix, list) also round-trip cleanly.
  mat <- matrix(1:4, nrow = 2, dimnames = list(c("r1", "r2"), c("c1", "c2")))
  mat_p <- whep::attach_provenance(mat, prov1)
  testthat::expect_identical(dimnames(mat_p), dimnames(mat))
  testthat::expect_identical(whep::get_provenance(mat_p), prov1)

  lst_p <- whep::attach_provenance(list(a = 1L, b = "x"), prov1)
  testthat::expect_identical(lst_p$b, "x")
  testthat::expect_identical(whep::get_provenance(lst_p), prov1)

  zero_p <- whep::attach_provenance(base_tbl[0L, ], prov1)
  testthat::expect_identical(nrow(zero_p), 0L)
  testthat::expect_identical(whep::get_provenance(zero_p), prov1)

  # Access monotonicity: attaching public provenance never downgrades access.
  r_src <- whep::whep_carry_access(tibble::tibble(data_access = "restricted"))
  r_tbl <- whep::whep_carry_access(base_tbl, r_src)
  r_after <- whep::attach_provenance(r_tbl, prov1)
  testthat::expect_identical(whep::whep_data_access(r_after), "restricted")
  testthat::expect_identical(whep::whep_data_access(once), "unknown")

  # Serialization round-trip inside an isolated tempdir.
  tmp_dir <- withr::local_tempdir()
  rds_path <- file.path(tmp_dir, "provenance_obj.rds")
  saveRDS(once, rds_path)
  reloaded <- readRDS(rds_path)
  testthat::expect_identical(reloaded, once)
  testthat::expect_identical(whep::get_provenance(reloaded), prov1)
})

# 3. R/clean_faostat.R invariants ----------------------------------------------

testthat::test_that(".flag_cf_and_spikes is permutation/group invariant", {
  by <- c("area", "item_prod")
  df <- tibble::tribble(
    ~area, ~item_prod, ~year, ~value,
    "A",   "const",    2000L,    80,
    "A",   "const",    2001L,    80,
    "A",   "const",    2002L,    80,
    "A",   "tail_na",  2000L,    50,
    "A",   "tail_na",  2001L,    50,
    "A",   "tail_na",  2002L,    50,
    "A",   "tail_na",  2003L, NA_real_,
    "A",   "rejoin2",  2000L,    50,
    "A",   "rejoin2",  2001L,    50,
    "A",   "rejoin2",  2002L,    99,
    "A",   "rejoin2",  2003L,    50,
    "A",   "rejoin2",  2004L,    50,
    "A",   "rejoin3",  2000L,    50,
    "A",   "rejoin3",  2001L,    50,
    "A",   "rejoin3",  2002L,    99,
    "A",   "rejoin3",  2003L,    50,
    "A",   "rejoin3",  2004L,    50,
    "A",   "rejoin3",  2005L,    50,
    "B",   "sp_up",    2000L,  2000,
    "B",   "sp_up",    2001L, 30000,
    "B",   "sp_down",  2000L, 30000,
    "B",   "sp_down",  2001L,  2000,
    "B",   "single",   2000L,  5000
  )

  ref <- suppressMessages(whep:::.flag_cf_and_spikes(df, by = by)) |>
    tibble::as_tibble()

  # Permutation invariance across 3 distinct row orderings.
  n <- nrow(df)
  perms <- list(
    rev(seq_len(n)),
    c(seq(1L, n, by = 2L), seq(2L, n, by = 2L)),
    c(seq(n, 1L, by = -3L), setdiff(seq_len(n), seq(n, 1L, by = -3L)))
  )
  purrr::walk(perms, function(idx) {
    got <- suppressMessages(whep:::.flag_cf_and_spikes(df[idx, ], by = by)) |>
      tibble::as_tibble()
    testthat::expect_identical(got, ref)
  })

  # Group independence: running combined equals running each group alone.
  groups <- split(df, interaction(df$area, df$item_prod, drop = TRUE))
  separate <- purrr::map(groups, function(g) {
    suppressMessages(whep:::.flag_cf_and_spikes(g, by = by)) |>
      tibble::as_tibble()
  }) |>
    dplyr::bind_rows() |>
    dplyr::arrange(.data$area, .data$item_prod, .data$year)
  testthat::expect_identical(ref, separate)

  # Specific edge assertions: trailing NA and non-contiguous rejoin tails.
  cf_of <- function(nm) {
    dplyr::filter(ref, .data$item_prod == nm)$qc_carry_forward
  }
  testthat::expect_identical(cf_of("const"), c(TRUE, TRUE, TRUE))
  testthat::expect_identical(cf_of("tail_na"), c(FALSE, FALSE, FALSE, FALSE))
  testthat::expect_identical(
    cf_of("rejoin2"),
    c(FALSE, FALSE, FALSE, FALSE, FALSE)
  )
  testthat::expect_identical(
    cf_of("rejoin3"),
    c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)
  )
})

testthat::test_that(".flag_cf_and_spikes obeys symmetry, scale, and guards", {
  by <- "grp"

  # Upward vs downward spike symmetry for values strictly above spike_min.
  pair_up <- tibble::tibble(grp = "g", year = 2000:2001, value = c(2500, 30000))
  pair_dn <- tibble::tibble(grp = "g", year = 2000:2001, value = c(30000, 2500))
  out_up <- suppressMessages(whep:::.flag_cf_and_spikes(pair_up, by = by))
  out_dn <- suppressMessages(whep:::.flag_cf_and_spikes(pair_dn, by = by))
  testthat::expect_identical(out_up$qc_spike, c(FALSE, TRUE))
  testthat::expect_identical(out_dn$qc_spike, c(FALSE, TRUE))

  # Positive scaling (k > 1) preserves carry-forward and flagged spikes.
  scaled <- dplyr::mutate(pair_up, value = .data$value * 5)
  out_sc <- suppressMessages(whep:::.flag_cf_and_spikes(scaled, by = by))
  testthat::expect_identical(out_sc$qc_spike, out_up$qc_spike)

  # Negative values and Inf ratios never spike; tiny fp diff breaks CF.
  edge_df <- tibble::tribble(
    ~grp,       ~year, ~value,
    "neg_jump", 2000L, -50000,
    "neg_jump", 2001L,  50000,
    "both_neg", 2000L,  -2000,
    "both_neg", 2001L, -50000,
    "inf_val",  2000L,   2000,
    "inf_val",  2001L,    Inf,
    "fp_near",  2000L, 50,
    "fp_near",  2001L, 50 + 1e-7,
    "fp_near",  2002L, 50
  )
  out_e <- suppressMessages(whep:::.flag_cf_and_spikes(edge_df, by = by)) |>
    tibble::as_tibble()
  testthat::expect_false(any(out_e$qc_spike))
  testthat::expect_false(any(
    dplyr::filter(out_e, .data$grp == "fp_near")$qc_carry_forward
  ))

  # Missing grouping or time column aborts cleanly.
  testthat::expect_error(
    suppressMessages(whep:::.flag_cf_and_spikes(
      tibble::tibble(year = 2000L, value = 10),
      by = "missing_grp"
    ))
  )
  testthat::expect_error(
    suppressMessages(whep:::.flag_cf_and_spikes(
      tibble::tibble(grp = "g", value = 10),
      by = "grp"
    ))
  )
})

testthat::test_that(".flag_fodder_break preserves order and matches strictly", {
  df <- tibble::tribble(
    ~row_id, ~item_prod,          ~year, ~value, ~note,
    10L,     "Forage products",   1984L, 100,    "match",
    20L,     "forage products",   1984L, 100,    "lowercase",
    30L,     "Forage products ",  1985L, 100,    "trailing_ws",
    40L,     " Forage products",  1985L, 100,    "leading_ws",
    50L,     "Forage products",   1850L, 100,    "early_yr",
    60L,     "Forage products",   2023L, 100,    "late_yr"
  )
  out <- suppressMessages(whep:::.flag_fodder_break(df)) |>
    tibble::as_tibble()

  testthat::expect_identical(out$row_id, df$row_id)
  testthat::expect_identical(out$note, df$note)
  testthat::expect_identical(
    out$qc_fodder_break,
    c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE)
  )
})

testthat::test_that(".collapse_qc_flags keeps canonical tag order", {
  df_fwd <- tibble::tibble(
    id = 1:4,
    qc_custom = c("keep1", "keep2", "keep3", "keep4"),
    qc_carry_forward = c(FALSE, TRUE, TRUE, TRUE),
    qc_spike = c(FALSE, FALSE, TRUE, TRUE),
    qc_fodder_break = c(FALSE, TRUE, FALSE, TRUE)
  )
  df_rev <- df_fwd[, c(
    "id",
    "qc_custom",
    "qc_fodder_break",
    "qc_spike",
    "qc_carry_forward"
  )]

  out_fwd <- suppressMessages(whep:::.collapse_qc_flags(data.table::copy(
    df_fwd
  )))
  out_rev <- suppressMessages(whep:::.collapse_qc_flags(data.table::copy(
    df_rev
  )))

  expected <- c(
    NA_character_,
    "carry_forward;fodder_break",
    "carry_forward;spike",
    "carry_forward;spike;fodder_break"
  )
  testthat::expect_identical(out_fwd$qc_flag, expected)
  testthat::expect_identical(out_rev$qc_flag, expected)
  # Unrelated qc_* column is preserved; unflagged entries are NA, never "".
  testthat::expect_true("qc_custom" %in% names(out_fwd))
  testthat::expect_false(any(out_fwd$qc_flag == "", na.rm = TRUE))

  # Singleton flag columns all map to exact canonical names.
  cf_only <- suppressMessages(whep:::.collapse_qc_flags(
    tibble::tibble(qc_carry_forward = c(FALSE, TRUE))
  ))
  fb_only <- suppressMessages(whep:::.collapse_qc_flags(
    tibble::tibble(qc_fodder_break = c(FALSE, TRUE))
  ))
  testthat::expect_identical(cf_only$qc_flag, c(NA_character_, "carry_forward"))
  testthat::expect_identical(fb_only$qc_flag, c(NA_character_, "fodder_break"))
})

testthat::test_that(".smooth_carry_forward recovers lines and stays >= 0", {
  # Exact affine recovery on positive-slope linear series.
  yrs <- 2000:2010
  true_y <- 15 + 7.5 * (yrs - 2000)
  affine_df <- tibble::tibble(
    grp = "affine",
    year = yrs,
    value = c(true_y[1:6], rep(true_y[6], 5L)),
    qc_carry_forward = c(rep(FALSE, 6L), rep(TRUE, 5L))
  )
  out_aff <- whep:::.smooth_carry_forward(affine_df, by = "grp") |>
    tibble::as_tibble()
  testthat::expect_equal(out_aff$value, true_y, tolerance = 1e-10)

  # No-CF identity: untouched when no rows are flagged.
  clean_df <- tibble::tibble(
    grp = "clean",
    year = 2000:2004,
    value = c(-5, 10, 0, 42, 100),
    qc_carry_forward = rep(FALSE, 5L)
  )
  out_clean <- whep:::.smooth_carry_forward(clean_df, by = "grp") |>
    tibble::as_tibble()
  testthat::expect_identical(out_clean$value, clean_df$value)

  # Steeply declining trend clamps smoothed tail to >= 0 while preserving
  # non-flagged anchors; duplicate anchor timestamps and Inf anchors behave.
  mixed <- tibble::tribble(
    ~grp,      ~year, ~value, ~qc_carry_forward,
    "steep",   2000L,  1000,  FALSE,
    "steep",   2001L,   500,  FALSE,
    "steep",   2002L,   100,  FALSE,
    "steep",   2003L,   100,  TRUE,
    "steep",   2004L,   100,  TRUE,
    "dup_yr",  2000L,    20,  FALSE,
    "dup_yr",  2000L,    40,  FALSE,
    "dup_yr",  2001L,    99,  TRUE,
    "dup_yr",  2002L,    99,  TRUE,
    "inf_anc", 2000L,   Inf,  FALSE,
    "inf_anc", 2001L,    10,  FALSE,
    "inf_anc", 2002L,    20,  FALSE,
    "inf_anc", 2003L,    20,  TRUE
  )

  combined <- whep:::.smooth_carry_forward(mixed, by = "grp") |>
    tibble::as_tibble()
  # No temporary dot-columns leak.
  testthat::expect_false(any(startsWith(names(combined), ".")))

  # Group independence: combined equals per-group smoothing.
  separate <- split(mixed, mixed$grp) |>
    purrr::map(function(g) {
      whep:::.smooth_carry_forward(g, by = "grp") |>
        tibble::as_tibble()
    }) |>
    dplyr::bind_rows() |>
    dplyr::arrange(.data$grp, .data$year)
  testthat::expect_equal(combined, separate)

  steep_cf <- dplyr::filter(
    combined,
    .data$grp == "steep",
    .data$qc_carry_forward
  )
  testthat::expect_true(all(steep_cf$value >= 0))

  dup_cf <- dplyr::filter(
    combined,
    .data$grp == "dup_yr",
    .data$qc_carry_forward
  )
  testthat::expect_equal(dup_cf$value, c(30, 30))

  inf_cf <- dplyr::filter(
    combined,
    .data$grp == "inf_anc",
    .data$qc_carry_forward
  )
  testthat::expect_equal(inf_cf$value, 30)
})

testthat::test_that(".smooth_carry_forward handles anchor_years=1 and 1-row", {
  df <- tibble::tibble(
    grp = "g1",
    year = 2000:2004,
    value = c(10, 25, 40, 40, 40),
    qc_carry_forward = c(FALSE, FALSE, TRUE, TRUE, TRUE)
  )
  out_a1 <- whep:::.smooth_carry_forward(df, by = "grp", anchor_years = 1L) |>
    tibble::as_tibble()
  # Single last anchor (2001, value = 25) holds flat across flagged tail.
  testthat::expect_equal(out_a1$value, c(10, 25, 25, 25, 25))

  one_keep <- tibble::tibble(
    grp = "g1",
    year = 2000L,
    value = 42,
    qc_carry_forward = FALSE
  )
  one_cf <- tibble::tibble(
    grp = "g1",
    year = 2000L,
    value = 42,
    qc_carry_forward = TRUE
  )
  testthat::expect_equal(
    whep:::.smooth_carry_forward(one_keep, by = "grp")$value,
    42
  )
  testthat::expect_equal(
    whep:::.smooth_carry_forward(one_cf, by = "grp")$value,
    42
  )
})

testthat::test_that(".qc_summary reports exact shares and tag order", {
  dt_in <- data.table::data.table(
    qc_flag = c(
      "spike",
      "carry_forward;spike",
      "carry_forward;spike;fodder_break"
    )
  )
  msgs <- testthat::capture_messages(
    res <- testthat::expect_invisible(
      whep:::.qc_summary(dt_in, label = "AllFlagged")
    )
  )
  testthat::expect_null(res)
  testthat::expect_true(any(grepl("Flagged:\\s+3 \\(100%\\)", msgs)))

  idx_spike <- grep("spike: 3", msgs)
  idx_cf <- grep("carry_forward: 2", msgs)
  idx_fb <- grep("fodder_break: 1", msgs)
  testthat::expect_length(idx_spike, 1L)
  testthat::expect_length(idx_cf, 1L)
  testthat::expect_length(idx_fb, 1L)
  testthat::expect_lt(idx_spike, idx_cf)
  testthat::expect_lt(idx_cf, idx_fb)

  # Fractional percentage rounds to 2 decimals (1/3 = 33.33%).
  msgs_third <- testthat::capture_messages(
    whep:::.qc_summary(
      tibble::tibble(qc_flag = c(NA_character_, NA_character_, "spike")),
      label = "OneThird"
    )
  )
  testthat::expect_true(any(grepl("Flagged:\\s+1 \\(33\\.33%\\)", msgs_third)))
})

# 4. R/scope.R invariants ------------------------------------------------------

testthat::test_that("footprint_scope keeps schema, types, and unnames", {
  s_def <- whep::footprint_scope("cropland", "ha", "FABIO-MRIO")
  s_empty <- whep::footprint_scope(
    "cropland",
    "ha",
    "FABIO-MRIO",
    details = list()
  )
  testthat::expect_identical(s_def, s_empty)
  testthat::expect_identical(
    names(s_def),
    c(
      "stressor",
      "units",
      "method",
      "boundary",
      "allocation",
      "vintage",
      "limitations"
    )
  )
  testthat::expect_identical(s_def$boundary, "cradle-to-farm-gate")
  testthat::expect_identical(s_def$allocation, "mass")
  testthat::expect_identical(s_def$vintage, NA_character_)
  testthat::expect_identical(s_def$limitations, NA_character_)

  # Overriding all 4 details in reverse order preserves column order & unnames.
  s_all <- whep::footprint_scope(
    stressor = c(a = "nitrogen"),
    units = c(b = "t N"),
    method = c(c = "tier2"),
    details = list(
      limitations = c(l = "no leaching"),
      vintage = c(v = "1850-2023"),
      allocation = c(al = "economic"),
      boundary = c(bd = "cradle-to-gate")
    )
  )
  testthat::expect_identical(names(s_all), names(s_def))
  testthat::expect_identical(nrow(s_all), 1L)
  testthat::expect_true(all(
    vapply(s_all, typeof, character(1L)) == "character"
  ))
  testthat::expect_true(all(vapply(
    s_all,
    function(col) is.null(names(col)),
    logical(1L)
  )))
  testthat::expect_identical(s_all$boundary, "cradle-to-gate")
  testthat::expect_identical(s_all$limitations, "no leaching")

  # NA_character_, logical NA, and NULL all normalize cleanly to NA_character_.
  s_na <- whep::footprint_scope(
    "water",
    "m3",
    "LPJmL",
    details = list(
      boundary = NA_character_,
      allocation = NA,
      vintage = NULL,
      limitations = ""
    )
  )
  testthat::expect_identical(nrow(s_na), 1L)
  testthat::expect_true(all(vapply(s_na, typeof, character(1L)) == "character"))
  testthat::expect_identical(s_na$boundary, NA_character_)
  testthat::expect_identical(s_na$allocation, NA_character_)
  testthat::expect_identical(s_na$vintage, NA_character_)
  testthat::expect_identical(s_na$limitations, "")
})

testthat::test_that("footprint_scope rejects invalid args and details", {
  bad_scalars <- list(
    NULL,
    NA,
    NA_character_,
    "",
    "   ",
    "\t\n",
    character(0),
    c("a", "b"),
    1L,
    TRUE
  )
  purrr::walk(bad_scalars, function(bad) {
    testthat::expect_error(
      whep::footprint_scope(bad, "ha", "FABIO-MRIO"),
      "non-empty string"
    )
    testthat::expect_error(
      whep::footprint_scope("cropland", bad, "FABIO-MRIO"),
      "non-empty string"
    )
    testthat::expect_error(
      whep::footprint_scope("cropland", "ha", bad),
      "non-empty string"
    )
  })

  # Non-list / NULL details and bad detail names / typed NAs.
  testthat::expect_error(
    whep::footprint_scope("cropland", "ha", "m", details = NULL),
    "named list"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = stats::setNames(list("2020"), NA_character_)
    ),
    "named list"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = stats::setNames(list("2020"), "")
    ),
    "named list"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = list(vintage = NA_real_)
    ),
    "single string"
  )
  testthat::expect_error(
    whep::footprint_scope(
      "cropland",
      "ha",
      "m",
      details = list(vintage = NA_integer_)
    ),
    "single string"
  )
})

testthat::test_that("attach_scope is idempotent and commutes with prov", {
  sc1 <- whep::footprint_scope("cropland", "ha", "FABIO-MRIO")
  sc2 <- whep::footprint_scope("ghg", "t CO2e", "IPCC-Tier2")
  prov <- whep::record_provenance(
    aliases = "alpha",
    inputs = .ci_inputs_tbl(),
    recorded_at = .ci_fixed_time()
  )
  tbl <- tibble::tibble(year = 2020L, value = 7.5)

  # Idempotence and overwrite.
  once <- whep::attach_scope(tbl, sc1)
  twice <- whep::attach_scope(once, sc1)
  testthat::expect_identical(twice, once)
  replaced <- whep::attach_scope(once, sc2)
  testthat::expect_identical(whep::get_scope(replaced), sc2)
  testthat::expect_identical(replaced$value, tbl$value)

  # Commutativity with attach_provenance().
  sp <- tbl |>
    whep::attach_scope(sc1) |>
    whep::attach_provenance(prov)
  ps <- tbl |>
    whep::attach_provenance(prov) |>
    whep::attach_scope(sc1)
  testthat::expect_identical(whep::get_scope(sp), sc1)
  testthat::expect_identical(whep::get_scope(ps), sc1)
  testthat::expect_identical(whep::get_provenance(sp), prov)
  testthat::expect_identical(whep::get_provenance(ps), prov)
  testthat::expect_identical(sp$value, ps$value)

  # Non-tibble targets (0-row tibble, matrix, list, data.frame) and get(NULL).
  testthat::expect_null(whep::get_scope(NULL))
  m <- matrix(1:4, nrow = 2, dimnames = list(c("a", "b"), c("x", "y")))
  m_sc <- whep::attach_scope(m, sc1)
  testthat::expect_identical(dimnames(m_sc), dimnames(m))
  testthat::expect_identical(whep::get_scope(m_sc), sc1)
  testthat::expect_identical(
    whep::get_scope(whep::attach_scope(list(k = 1), sc1)),
    sc1
  )
  testthat::expect_identical(
    nrow(whep::attach_scope(tbl[0L, ], sc1)),
    0L
  )

  # Malformed scope record rejections (NULL, bad types, bad units/method).
  testthat::expect_error(whep::attach_scope(tbl, NULL), "scope")
  testthat::expect_error(
    whep::attach_scope(tbl, dplyr::mutate(sc1, vintage = 2020L)),
    "character"
  )
  testthat::expect_error(
    whep::attach_scope(tbl, dplyr::mutate(sc1, limitations = FALSE)),
    "character"
  )
  testthat::expect_error(
    whep::attach_scope(tbl, dplyr::mutate(sc1, units = "  ")),
    "non-empty string"
  )
  testthat::expect_error(
    whep::attach_scope(tbl, dplyr::mutate(sc1, method = NA_character_)),
    "non-empty string"
  )

  # Valid 1-row plain data.frame with extra metadata column is accepted.
  df_sc <- as.data.frame(sc1)
  df_sc$extra_note <- "allowed"
  attached_df_sc <- whep::attach_scope(tbl, df_sc)
  testthat::expect_identical(whep::get_scope(attached_df_sc), df_sc)

  # RDS round-trip inside tempdir preserves both scope and provenance.
  tmp_dir <- withr::local_tempdir()
  path <- file.path(tmp_dir, "scoped_prov.rds")
  saveRDS(sp, path)
  reloaded <- readRDS(path)
  testthat::expect_identical(whep::get_scope(reloaded), sc1)
  testthat::expect_identical(whep::get_provenance(reloaded), prov)
})

# 5. R/balance.R (RAS & IO matrix balancing) invariants ------------------------

testthat::test_that("balance_ras keeps cross-ratios, scale, idempotence", {
  m <- matrix(
    c(1, 3, 2, 4, 2, 5, 1, 6, 3, 2, 4, 1),
    nrow = 3,
    ncol = 4,
    dimnames = list(paste0("r", 1:3), paste0("c", 1:4))
  )
  r_tgt <- c(30, 50, 40)
  c_tgt <- c(25, 35, 20, 40)

  b <- whep::balance_ras(m, r_tgt, c_tgt, tol = 1e-12)

  # Exact margins, total conservation, positivity, and dense dimnames.
  testthat::expect_true(is.matrix(b))
  testthat::expect_identical(dimnames(b), dimnames(m))
  testthat::expect_equal(unname(rowSums(b)), r_tgt, tolerance = 1e-10)
  testthat::expect_equal(unname(colSums(b)), c_tgt, tolerance = 1e-10)
  testthat::expect_equal(sum(b), sum(r_tgt), tolerance = 1e-10)
  testthat::expect_true(all(b > 0))

  # Fundamental RAS theorem: cross-ratios of every 2x2 submatrix are invariant.
  for (i2 in 2:3) {
    for (j2 in 2:4) {
      testthat::expect_equal(
        .ci_cross_ratio(b, 1L, i2, 1L, j2),
        .ci_cross_ratio(m, 1L, i2, 1L, j2),
        tolerance = 1e-9
      )
    }
  }

  # Scale homogeneity in seed matrix (c * m produces identical result).
  testthat::expect_equal(
    whep::balance_ras(m * 1e-4, r_tgt, c_tgt, tol = 1e-12),
    b,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    whep::balance_ras(m * 1e5, r_tgt, c_tgt, tol = 1e-12),
    b,
    tolerance = 1e-9
  )

  # Target scaling linearity: scaling both margins by k scales output by k.
  k <- 7.5
  testthat::expect_equal(
    whep::balance_ras(m, k * r_tgt, k * c_tgt, tol = 1e-12),
    k * b,
    tolerance = 1e-8
  )

  # Idempotence: already-balanced matrix converges on iteration 1 without warn.
  testthat::expect_no_warning(
    b2 <- whep::balance_ras(b, r_tgt, c_tgt, max_iter = 1L, tol = 1e-10)
  )
  testthat::expect_equal(b2, b, tolerance = 1e-10)
})

testthat::test_that("balance_ras is permutation and transpose equivariant", {
  m <- matrix(c(2, 1, 5, 3, 4, 2, 1, 6, 3, 2, 7, 1), nrow = 3, ncol = 4)
  r_tgt <- c(20, 45, 35)
  c_tgt <- c(15, 30, 25, 30)
  b <- whep::balance_ras(m, r_tgt, c_tgt, tol = 1e-12)

  # Transpose duality: t(RAS(t(m), c, r)) == RAS(m, r, c).
  bt <- t(whep::balance_ras(t(m), c_tgt, r_tgt, tol = 1e-12))
  testthat::expect_equal(bt, b, tolerance = 1e-9)

  # Row & column permutation equivariance.
  pr <- c(3L, 1L, 2L)
  pc <- c(4L, 2L, 1L, 3L)
  bp <- whep::balance_ras(m[pr, pc], r_tgt[pr], c_tgt[pc], tol = 1e-12)
  testthat::expect_equal(bp, b[pr, pc], tolerance = 1e-9)

  # 1xN and Nx1 edge matrices balance in 1 step.
  m14 <- matrix(c(1, 2, 3, 4), nrow = 1L, ncol = 4L)
  b14 <- whep::balance_ras(m14, 100, c(10, 20, 30, 40), max_iter = 2L)
  testthat::expect_equal(as.numeric(b14), c(10, 20, 30, 40), tolerance = 1e-10)

  m41 <- matrix(c(1, 2, 3, 4), nrow = 4L, ncol = 1L)
  b41 <- whep::balance_ras(m41, c(10, 20, 30, 40), 100, max_iter = 2L)
  testthat::expect_equal(as.numeric(b41), c(10, 20, 30, 40), tolerance = 1e-10)
})

testthat::test_that("balance_ras handles zeros, empty dims, sparse parity", {
  # Connected matrix with structural zeros: dense and sparse match identically.
  dn <- list(c("a", "b", "c"), c("x", "y", "z"))
  m_dense <- matrix(
    c(2, 1, 0, 0, 3, 2, 1, 0, 4),
    nrow = 3L,
    ncol = 3L,
    dimnames = dn
  )
  m_sparse <- Matrix::Matrix(m_dense, sparse = TRUE)
  r_tgt <- c(10, 20, 30)
  c_tgt <- c(15, 25, 20)

  b_dense <- whep::balance_ras(m_dense, r_tgt, c_tgt, tol = 1e-12)
  b_sparse <- whep::balance_ras(m_sparse, r_tgt, c_tgt, tol = 1e-12)

  testthat::expect_true(is.matrix(b_dense))
  testthat::expect_true(methods::is(b_sparse, "sparseMatrix"))
  testthat::expect_identical(dimnames(b_sparse), dn)
  testthat::expect_equal(as.matrix(b_sparse), b_dense, tolerance = 1e-10)
  testthat::expect_true(all((b_dense == 0) == (m_dense == 0)))

  # Zero target on one row and one column zeroes them cleanly without NaN/Inf.
  m_full <- matrix(c(1, 2, 3, 4, 5, 6, 7, 8, 9), nrow = 3L)
  b_z <- whep::balance_ras(m_full, c(0, 12, 18), c(10, 0, 20), tol = 1e-10)
  testthat::expect_true(all(is.finite(b_z)))
  testthat::expect_equal(b_z[1L, ], c(0, 0, 0))
  testthat::expect_equal(b_z[, 2L], c(0, 0, 0))
  testthat::expect_equal(rowSums(b_z), c(0, 12, 18), tolerance = 1e-8)
  testthat::expect_equal(colSums(b_z), c(10, 0, 20), tolerance = 1e-8)

  # All-zero targets on positive seed -> exact zero matrix, no warning.
  testthat::expect_no_warning(
    b_all0 <- whep::balance_ras(m_full, c(0, 0, 0), c(0, 0, 0))
  )
  testthat::expect_true(all(b_all0 == 0))

  # All-zero seed with zero targets converges; with positive targets warns.
  z22 <- matrix(0, nrow = 2L, ncol = 2L)
  testthat::expect_no_warning(
    z_ok <- whep::balance_ras(z22, c(0, 0), c(0, 0))
  )
  testthat::expect_true(all(z_ok == 0))

  testthat::expect_warning(
    z_fail <- whep::balance_ras(z22, c(5, 5), c(5, 5), max_iter = 10L),
    "did not converge"
  )
  testthat::expect_true(all(is.finite(z_fail)))
  testthat::expect_true(all(z_fail == 0))

  # Integer matrix input and 2x0 empty-col matrix work; 0x2 mismatch aborts.
  m_int <- matrix(1:6, nrow = 2L, ncol = 3L)
  b_int <- whep::balance_ras(m_int, c(15, 25), c(10, 12, 18))
  testthat::expect_equal(rowSums(b_int), c(15, 25), tolerance = 1e-8)

  m20 <- matrix(numeric(0), nrow = 2L, ncol = 0L)
  testthat::expect_no_warning(
    b20 <- whep::balance_ras(m20, c(0, 0), numeric(0))
  )
  testthat::expect_identical(dim(b20), c(2L, 0L))

  m02 <- matrix(numeric(0), nrow = 0L, ncol = 2L)
  testthat::expect_error(
    whep::balance_ras(m02, numeric(0), c(5, 0)),
    "must equal"
  )
})

testthat::test_that(".ras_iterate separates relative vs absolute scale", {
  m <- matrix(c(1, 2, 3, 4), nrow = 2L)
  r_big <- c(1e8, 2e8)
  c_big <- c(1.2e8, 1.8e8)

  # At tol = 1e-2, 1 iteration with relative = TRUE passes (scale = 3e8,
  # threshold = 3e6) while absolute mode needs tighter matching.
  res_rel <- whep:::.ras_iterate(
    m,
    r_big,
    c_big,
    max_iter = 1L,
    tol = 0.2,
    relative = TRUE
  )
  res_abs <- whep:::.ras_iterate(
    m,
    r_big,
    c_big,
    max_iter = 1L,
    tol = 0.2,
    relative = FALSE
  )
  testthat::expect_true(res_rel$converged)
  testthat::expect_false(res_abs$converged)
  testthat::expect_true(all(is.finite(res_abs$m)))
})

testthat::test_that("balance_io_flows preserves shares and clips negatives", {
  # Negative entries clipped before RAS on dense, sparse, and unit diagonal.
  z_neg <- matrix(c(-2, 4, 2, 3), nrow = 2L)
  x_vec <- c(10, 12)
  y_mat <- matrix(c(1, 2, 2, 3), nrow = 2L) # row sums = c(3, 5), u = c(7, 7)

  zb_dense <- whep::balance_io_flows(z_neg, x_vec, y_mat, tol = 1e-10)
  zb_sparse <- whep::balance_io_flows(
    Matrix::Matrix(z_neg, sparse = TRUE),
    x_vec,
    Matrix::Matrix(y_mat, sparse = TRUE),
    tol = 1e-10
  )

  testthat::expect_true(all(zb_dense >= 0))
  testthat::expect_equal(zb_dense[1L, 1L], 0)
  testthat::expect_equal(rowSums(zb_dense), c(7, 7), tolerance = 1e-8)
  # Column target shares match clipped z0 column sums proportionally.
  z0 <- pmax(z_neg, 0)
  expected_cols <- colSums(z0) * (sum(c(7, 7)) / sum(z0))
  testthat::expect_equal(colSums(zb_dense), expected_cols, tolerance = 1e-8)
  testthat::expect_true(methods::is(zb_sparse, "sparseMatrix"))
  testthat::expect_equal(as.matrix(zb_sparse), zb_dense, tolerance = 1e-9)

  # Unit-diagonal Matrix (diag = "U", no x slot) works cleanly.
  z_u <- Matrix::Diagonal(2L)
  testthat::expect_false(whep:::.matrix_has_nonfinite(z_u))
  zb_u <- whep::balance_io_flows(z_u, c(10, 10), c(4, 4))
  testthat::expect_equal(Matrix::rowSums(zb_u), c(6, 6), tolerance = 1e-6)

  # Final demand exceeding output clamps intermediate target to 0 cleanly.
  z_pos <- matrix(c(1, 2, 3, 4), nrow = 2L)
  zb_clamp <- whep::balance_io_flows(z_pos, c(5, 10), c(8, 4))
  testthat::expect_equal(rowSums(zb_clamp), c(0, 6), tolerance = 1e-6)
  testthat::expect_equal(sum(zb_clamp), 6, tolerance = 1e-6)

  # Zero intermediate demand (y == x) returns exact zero matrix without warning.
  testthat::expect_no_warning(
    zb_zero <- whep::balance_io_flows(z_pos, c(5, 10), c(5, 10))
  )
  testthat::expect_true(all(zb_zero == 0))

  # All-zero z_mat with positive intermediate demand aborts on target mismatch.
  testthat::expect_error(
    whep::balance_io_flows(matrix(0, 2L, 2L), c(10, 10), c(3, 3)),
    "must equal"
  )

  # Direct internal helpers: .ras_ratio avoids 0/0 and .clip_negative_flows
  # keeps sparse Matrix class intact.
  testthat::expect_identical(
    whep:::.ras_ratio(c(10, 5, 0), c(2, 0, 0)),
    c(5, 1, 1)
  )
  sp_neg <- Matrix::Matrix(c(-3, 0, 2, -1), nrow = 2L, sparse = TRUE)
  sp_clipped <- whep:::.clip_negative_flows(sp_neg)
  testthat::expect_true(methods::is(sp_clipped, "sparseMatrix"))
  testthat::expect_equal(
    as.matrix(sp_clipped),
    matrix(c(0, 0, 2, 0), nrow = 2L)
  )
})

testthat::test_that("balance helpers reject invalid shapes, signs, types", {
  m <- matrix(c(1, 2, 3, 4), nrow = 2L)

  # Non-matrix x, negative targets, non-numeric targets, bad tol & max_iter.
  testthat::expect_error(
    whep::balance_ras(data.frame(a = 1:2, b = 3:4), c(1, 1), c(1, 1)),
    "must be a matrix"
  )
  testthat::expect_error(
    whep::balance_ras(1:4, c(1, 1), c(1, 1)),
    "must be a matrix"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(-1, 6), c(2, 3)),
    "non-negative"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(2, 3), c(6, -1)),
    "non-negative"
  )
  testthat::expect_error(
    whep::balance_ras(m, c("1", "2"), c(1, 2)),
    "numeric"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(1, 2), c("1", "2")),
    "numeric"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), tol = c(1e-6, 1e-6)),
    "tol"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), tol = Inf),
    "tol"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), max_iter = -5L),
    "max_iter"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), max_iter = Inf),
    "max_iter"
  )
  testthat::expect_error(
    whep::balance_ras(m, c(5, 5), c(5, 5), max_iter = c(10L, 20L)),
    "max_iter"
  )

  # balance_io_flows dimension and type validation.
  testthat::expect_error(
    whep::balance_io_flows(matrix(1:6, 2L, 3L), c(10, 10), c(3, 3)),
    "square matching"
  )
  testthat::expect_error(
    whep::balance_io_flows(m, c(10, 10, 10), c(3, 3, 3)),
    "square matching"
  )
  testthat::expect_error(
    whep::balance_io_flows(m, matrix(10, 2L, 1L), c(3, 3)),
    "numeric vector"
  )
  testthat::expect_error(
    whep::balance_io_flows(m, c("10", "10"), c(3, 3)),
    "numeric vector"
  )
  testthat::expect_error(
    whep::balance_io_flows(m, c(10, 10), c("3", "3")),
    "numeric"
  )
  testthat::expect_error(
    whep::balance_io_flows(m, c(10, 10), c(3, 3, 3)),
    "2 rows"
  )
  testthat::expect_error(
    whep::balance_io_flows(m, c(10, 10), matrix(1, 3L, 2L)),
    "2 rows"
  )
  testthat::expect_error(
    whep::balance_io_flows(m, c(10, 10), matrix(c(1, NA, 2, 3), 2L)),
    "missing values"
  )
  testthat::expect_error(
    whep::balance_io_flows(
      Matrix::Matrix(TRUE, 2L, 2L, sparse = TRUE),
      c(10, 10),
      c(3, 3)
    ),
    "numeric matrix"
  )
})

# 6. check_supply_use_balance() invariants (R/conservation.R) ------------------

testthat::test_that("check_supply_use_balance checks residuals and scaling", {
  cbs <- .ci_cbs_tbl(
    production = c(100, 137, 63),
    import = c(20, 20, 20),
    stock_withdrawal = c(5, 5, 5),
    export = c(15, 15, 15),
    food = c(60, 60, 60),
    feed = c(20, 20, 20),
    seed = c(5, 5, 5),
    processing = c(10, 10, 10),
    other_uses = c(10, 10, 10),
    stock_addition = c(5, 5, 5)
  )
  res <- whep::check_supply_use_balance(cbs, tol = 1e-9)

  by_item <- function(code) dplyr::filter(res, .data$item_cbs_code == code)

  # Exact balance passes.
  exact <- by_item(2501L)
  testthat::expect_equal(exact$supply, 125)
  testthat::expect_equal(exact$use, 125)
  testthat::expect_equal(exact$abs_diff, 0)
  testthat::expect_equal(exact$rel_diff, 0)
  testthat::expect_true(exact$balanced)
  testthat::expect_equal(exact$accounting_diff, 0)
  testthat::expect_true(exact$accounting_balanced)

  # Known surplus (+37) and deficit (-37) both give abs_diff == 37, signed
  # accounting_diff preserves exact direction.
  surplus <- by_item(2502L)
  deficit <- by_item(2503L)
  testthat::expect_equal(surplus$abs_diff, 37)
  testthat::expect_equal(surplus$accounting_diff, 37)
  testthat::expect_false(surplus$balanced)
  testthat::expect_false(surplus$accounting_balanced)

  testthat::expect_equal(deficit$abs_diff, 37)
  testthat::expect_equal(deficit$accounting_diff, -37)
  testthat::expect_false(deficit$balanced)
  testthat::expect_false(deficit$accounting_balanced)

  # Scale homogeneity: multiplying all flows by k scales diffs by k and keeps
  # rel_diff strictly invariant.
  k <- 12.5
  num_cols <- c(
    "production",
    "import",
    "stock_withdrawal",
    "export",
    "food",
    "feed",
    "seed",
    "processing",
    "other_uses",
    "stock_addition"
  )
  cbs_scaled <- dplyr::mutate(
    cbs,
    dplyr::across(dplyr::all_of(num_cols), ~ .x * k)
  )
  res_scaled <- whep::check_supply_use_balance(cbs_scaled, tol = 1e-9) |>
    dplyr::arrange(.data$item_cbs_code)
  res_ord <- dplyr::arrange(res, .data$item_cbs_code)

  testthat::expect_equal(
    res_scaled$supply,
    res_ord$supply * k,
    tolerance = 1e-10
  )
  testthat::expect_equal(res_scaled$use, res_ord$use * k, tolerance = 1e-10)
  testthat::expect_equal(
    res_scaled$abs_diff,
    res_ord$abs_diff * k,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    res_scaled$accounting_diff,
    res_ord$accounting_diff * k,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    res_scaled$rel_diff,
    res_ord$rel_diff,
    tolerance = 1e-12
  )
})

testthat::test_that("check_supply_use_balance checks zeros, units, cols", {
  cbs_edges <- .ci_cbs_tbl(
    production = c(0, 42, 0),
    import = c(0, 0, 0),
    stock_withdrawal = c(0, 0, 0),
    export = c(0, 0, 0),
    food = c(42, 0, 0),
    feed = c(0, 0, 0),
    seed = c(0, 0, 0),
    processing = c(0, 0, 0),
    other_uses = c(0, 0, 0),
    stock_addition = c(0, 0, 0),
    unit = c("tonnes", "heads", "tonnes")
  )
  res <- whep::check_supply_use_balance(cbs_edges, tol = 1e-6) |>
    dplyr::arrange(.data$item_cbs_code)

  # Zero supply, positive use: finite abs_diff, NA rel_diff (never Inf).
  testthat::expect_equal(res$supply[[1L]], 0)
  testthat::expect_equal(res$use[[1L]], 42)
  testthat::expect_equal(res$abs_diff[[1L]], 42)
  testthat::expect_true(is.na(res$rel_diff[[1L]]))
  testthat::expect_false(res$balanced[[1L]])
  testthat::expect_equal(res$accounting_diff[[1L]], -42)

  # Positive supply, zero use: rel_diff == 1, unit preserved verbatim.
  testthat::expect_equal(res$supply[[2L]], 42)
  testthat::expect_equal(res$use[[2L]], 0)
  testthat::expect_equal(res$abs_diff[[2L]], 42)
  testthat::expect_equal(res$rel_diff[[2L]], 1)
  testthat::expect_false(res$balanced[[2L]])
  testthat::expect_identical(res$unit, c("tonnes", "heads", "tonnes"))

  # Zero supply, zero use: balanced with NA rel_diff.
  testthat::expect_equal(res$abs_diff[[3L]], 0)
  testthat::expect_true(is.na(res$rel_diff[[3L]]))
  testthat::expect_true(res$balanced[[3L]])
  testthat::expect_true(res$accounting_balanced[[3L]])

  # Dropping any single required column aborts naming it.
  req_cols <- c(
    "production",
    "import",
    "stock_withdrawal",
    "export",
    "food",
    "feed",
    "seed",
    "processing",
    "other_uses",
    "stock_addition"
  )
  base_row <- .ci_cbs_tbl()
  purrr::walk(req_cols, function(col) {
    testthat::expect_error(
      whep::check_supply_use_balance(dplyr::select(
        base_row,
        -dplyr::all_of(col)
      )),
      col
    )
  })

  # Invalid tolerances abort cleanly.
  purrr::walk(list(-1, NA_real_, Inf, "1e-6", c(0, 1)), function(bad_tol) {
    testthat::expect_error(
      whep::check_supply_use_balance(base_row, tol = bad_tol),
      "non-negative"
    )
  })

  # .qc_supply_use_balance stays quiet on balanced rows and warns on large gap.
  testthat::expect_no_warning(
    qc_ok <- testthat::expect_invisible(
      whep:::.qc_supply_use_balance(base_row, threshold = 0.5)
    )
  )
  testthat::expect_null(qc_ok)

  bad_cbs <- .ci_cbs_tbl(production = 200, food = 20)
  testthat::expect_warning(
    qc_bad <- testthat::expect_invisible(
      whep:::.qc_supply_use_balance(bad_cbs, threshold = 0.25)
    ),
    "supply-use imbalance"
  )
  testthat::expect_identical(nrow(qc_bad), 1L)
  testthat::expect_identical(qc_bad$item_cbs_code, 2501L)
})
